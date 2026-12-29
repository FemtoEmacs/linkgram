
#include "native-sentence-data.h"
/*************************************************************************/
/* Copyright (c) 2004                                                    */
/* Daniel Sleator, David Temperley, and John Lafferty                    */
/* Copyright (c) 2010, 2014 Linas Vepstas                                */
/* All rights reserved                                                   */
/*                                                                       */
/* Use of the link grammar parsing system is subject to the terms of the */
/* license set forth in the LICENSE file included with this software.    */
/* This license allows free redistribution and use in source and binary  */
/* forms, with or without modification, subject to certain conditions.   */
/*                                                                       */
/*************************************************************************/

#include <limits.h>                     // INT_MAX
#ifdef __APPLE__
#include <malloc/malloc.h>
#else
#include <malloc.h>                     // malloc_trim
#endif
#include <math.h>                       // log2

#include "connectors.h"
#include "count.h"
#include "disjunct-utils.h"             // Disjunct
#include "extract-links.h"
#include "fast-match.h"
#include "memory-pool.h"
#include "utilities.h"                  // Windows rand_r()
#include "linkage/linkage.h"
#include "tokenize/word-structures.h"   // Word_Struct

#define D_EXTRACT 5 /* General debug level for this file. */

//#define RECOUNT
#ifdef DEBUG
#define DEBUG_X_TABLE
#endif

typedef struct Parse_choice_struct Parse_choice;

/* Parse_choice records a parse of the word range set[0]->lw to
 * set[1]->rw, when the middle disjunct md is of word set[0]->rw
 * (which is always equal to set[1]->lw).
 * See make_choice() below.
 * The number of linkages in this parse is the product of the
 * counts of the two Parse_set elements. */
typedef struct Parse_set_struct Parse_set;
struct Parse_choice_struct
{
	Parse_choice * next;
	Parse_set * set[2];
	Disjunct    *md;           /* the chosen disjunct for the middle word */
	int32_t     l_id, r_id;    /* the tracon IDs used in this disjunct */
#ifdef PC_DISPLAY
	bool done;
	bool dolr;
#endif
};

/* Parse_set serves as a header of Parse_choice chained elements, that
 * describe the possible parses with the specified null_count, using
 * tracons l_id and r_id on words lw and rw, correspondingly. */
struct Parse_set_struct
{
	Connector      *le, *re;
	Parse_choice   *first;
	unsigned int   num_pc;     /* number of Parse_choice elements */
	uint8_t        lw, rw;     /* left and right word index */
	uint8_t        null_count; /* number of island words */

	count_t count;             /* The number of ways to parse. */
#ifdef RECOUNT
	count_t recount;  /* Exactly the same as above, but counted at a later stage. */
	count_t cut_count;  /* Count only low-cost parses, i.e. below the cost cutoff */
	//float cost_cutoff;
#undef RECOUNT
#define RECOUNT(X) X
#else
#define RECOUNT(X)  /* Make it disappear... */
#endif
};

typedef struct Pset_bucket_struct Pset_bucket;
struct Pset_bucket_struct
{
	Parse_set set;
	Pset_bucket *next;
};

struct extractor_s
{
	Sentence sent;
	bool failed;
	bool native_storage;
	unsigned int native_table_size;
	unsigned int   x_table_size;
	unsigned int   log2_x_table_size; /* Not used */
	Pset_bucket ** x_table;           /* Hash table */
	Parse_set *    parse_set;
	Word           *words;
	Pool_desc *    Pset_bucket_pool;
	Pool_desc *    Parse_choice_pool;
	bool           islands_ok;

	/* thread-safe random number state */
	unsigned int rand_state;
};

/* L-2.11: Lisp builds the forest and extracts links; C owns its storage. */
typedef int (*lg_ex_build_fn)(extractor_t *,Sentence,fast_matcher_t *,count_context_t *,unsigned int,Parse_Options);
typedef int (*lg_ex_links_fn)(extractor_t *,Linkage);
typedef int (*lg_ex_mark_fn)(extractor_t *,bool *);
typedef void (*lg_ex_release_fn)(extractor_t *);
static lg_ex_build_fn lisp_ex_build;
static lg_ex_links_fn lisp_ex_links;
static lg_ex_mark_fn lisp_ex_mark;
static lg_ex_release_fn lisp_ex_release;
static bool native_forest_enabled;
typedef int (*lg_ex_export_fn)(extractor_t *);
static lg_ex_export_fn storage_forest_export;
static TLS bool ex_verify;
static TLS uint64_t ex_stats[13]; /* C/Lisp build, links, verified forests/links, failures, random/indexed links, marked. */
static void ex_failed(extractor_t *p) {p->failed=true;p->sent->lisp_extraction_error=true;}
/**
 * The first thing we do is we build a data structure to represent the
 * result of the entire parse search.  There will be a set of nodes
 * built for each call to the do_count() function that returned a non-zero
 * value, AND which is part of a valid linkage.  Each of these nodes
 * represents a valid continuation, and contains pointers to two other
 * sets (one for the left continuation and one for the right
 * continuation).
 */

static Parse_choice *
make_choice(Parse_set *lset, Connector * lrc,
            Parse_set *rset, Connector * rlc,
            Disjunct *md, extractor_t* pex)
{
	Parse_choice *pc = pool_alloc(pex->Parse_choice_pool);
	pc->next = NULL;
	pc->set[0] = lset;
	pc->set[1] = rset;
	pc->l_id = (lrc == NULL) ? -1 : lrc->tracon_id;
	pc->r_id = (rlc == NULL) ? -1 : rlc->tracon_id;
	pc->md = md;
#ifdef PC_DISPLAY
	pc->done = false;
	pc->dolr = false;
#endif
	return pc;
}

static void record_choice(
    Parse_set *lset, Connector * lrc,
    Parse_set *rset, Connector * rlc,
    Disjunct *md, Parse_set *s, extractor_t* pex)
{
	Parse_choice *pc = make_choice(lset, lrc, rset, rlc, md, pex);

	// Chain it into the parse set.
	pc->next = s->first;
	s->first = pc;
	s->num_pc++;
}

/**
 * Return an estimate of the required hash table size. The estimate is
 * based on actual measurements, presented at
 * https://github.com/opencog/link-grammar/discussions/1402#discussioncomment-4872249
 * That estimate is 0.5 * (num dj / sqrt(num words))**1.5
 * I have no intuition as to why it would be that. It's just what the
 * data shows. Note, BTW, this is an upper bound, two or three times
 * larger than what is needed. Thus, hash table load factor will be
 * small, usually around 0.25 or even less.
 */
static int estimate_log2_table_size(Sentence sent)
{
	/* Size estimate based on measurements (see #1402) */
	double lscale = log2((double)sent->num_disjuncts + 1.0) -
		             0.5 * log2((double)sent->length);
	double lo_est = lscale + 4.0;
	double hi_est = 1.5 * lscale;
	double dj_est = fmax(lo_est, hi_est);

	/* For MST disjuncts, the number of elements issued for
	 * pex->Pset_bucket_pool is almost exactly equal to the num elts
	 * issued for sent->Table_tracon_pool.  This provides a better
	 * estimate when parsing with MST, when the above is too low.  */
	double ntracon = fmax(1.0,(double)pool_num_elements_issued(sent->Table_tracon_pool));
	double ltra = log2(ntracon) + 1.0;  // + 1.0 because floor()

	int log2_table_size = (int)floor(fmax(dj_est, ltra));

	// Enforce min and max sizes.
	if (log2_table_size < 4) log2_table_size = 4;
	if (24 < log2_table_size) log2_table_size = 24;

#if LATER
	// TODO: Maybe the above size estimate is OK, for generation?
	// perhaps it should not be clamped at 24 ??
	if (IS_GENERATION(sent->dict))
		log2_table_size = 28;
#endif

	return log2_table_size;
}

/// Provide an upper-bound estimate for the number of Parse_choice
/// elements that will be allocated. This bound is reasonable for
/// the English-language dictionary, almost never exceeding 100K
/// on normal text. However, for MST dictionaries, it can easily
/// get above 100M entries, and thus is clamped to a more reasonable
/// size. This is the block size; if more is needed, more blocks will
/// be allocated.
static size_t estimate_parse_choice_allocations(Sentence sent)
{
	size_t expsz = pool_num_elements_issued(sent->Exp_pool);
	size_t pcsze = (expsz * expsz) / 100000;
	if (pcsze < 1020) pcsze = 1020;

	// At this time, sizeof(Parse_choice) is 48 bytes.
	// Putting an upper limit of 16*1024*1024 elements corresponds to
	// a limit of 800 MBytes RAM. No conventional hand-built dict ever
	// comes close to this limit, but sizes well above this are seen
	// with MST dictionaries. Presumably, this is an "MST thing", and
	// goes away with more sophisticated dicts.
#define MAX_PC_ELTS (16*1024*1024 - 10)

	if (MAX_PC_ELTS < pcsze) pcsze = MAX_PC_ELTS;

	return pcsze;
}

/**
 * Allocate the parse info struct
 */
static extractor_t *extractor_new_storage(Sentence sent,bool native)
{
	extractor_t * pex = (extractor_t *) xalloc(sizeof(extractor_t));
	memset(pex, 0, sizeof(extractor_t));
	pex->sent=sent;
	pex->rand_state = sent->rand_state;

	/* Alloc the x_table */
	int log2_table_size = estimate_log2_table_size(sent);
	pex->log2_x_table_size = log2_table_size;
	pex->native_storage=native;pex->native_table_size=(1 << log2_table_size);
	pex->x_table_size = native?0:pex->native_table_size;

	if(!native){pex->x_table = (Pset_bucket**) xalloc(pex->x_table_size * sizeof(Pset_bucket*));
	memset(pex->x_table, 0, pex->x_table_size * sizeof(Pset_bucket*));}

	// What's good for the goose is good for the gander.
	// The pex->x_table_size is a good upper-bound estimate for how
	// many buckets we will be allocating. Divide by four, based on
	// the observed fill ratio.
	size_t pbsze = pex->native_table_size / 4;
	pex->Pset_bucket_pool =
		pool_new(__func__, "Pset_bucket",
		         /*num_elements*/pbsze, sizeof(Pset_bucket),
		         /*zero_out*/false, /*align*/false, /*exact*/false);

	size_t pcsze = estimate_parse_choice_allocations(sent);
	pex->Parse_choice_pool =
		pool_new(__func__, "Parse_choice",
		         /*num_elements*/pcsze, sizeof(Parse_choice),
		         /*zero_out*/false, /*align*/false, /*exact*/false);

	return pex;
}

extractor_t *extractor_new(Sentence sent) {
 return extractor_new_storage(sent,native_forest_enabled && lisp_ex_build && lisp_ex_links && lisp_ex_mark);
}

/**
 * Free the x_table memory by freeing the hash table pointers and the
 * memory pools of the Pset_bucket and Parse_choice elements.
 */
void free_extractor(extractor_t * pex)
{
	if (!pex) return;
	if(lisp_ex_release)lisp_ex_release(pex);

#ifdef DEBUG_X_TABLE
	if (verbosity_level(D_EXTRACT))
	{
		unsigned int num_entries = 0;

		for (unsigned int i = 0; i < pex->x_table_size; i++)
		{
			if (pex->x_table[i] == NULL) continue;
			num_entries++;
		}
		printf("x_table: used=%u/%u (%.2f%%) pset_bucket=%zu (avg chain %.2f) "
				 "parse_choice=%zu\n",
				 num_entries, pex->x_table_size,
				 100.0f*num_entries / pex->x_table_size,
				 pool_num_elements_issued(pex->Pset_bucket_pool),
				 1.0f*pool_num_elements_issued(pex->Pset_bucket_pool) / pex->x_table_size,
				 pool_size(pex->Parse_choice_pool));
	}
#endif /* DEBUG_X_TABLE */

	pex->parse_set = NULL;

	xfree((void *) pex->x_table, pex->x_table_size * sizeof(Pset_bucket*));
	pex->x_table_size = 0;
	pex->x_table = NULL;

#if HAVE_MALLOC_TRIM
	// MST parsing can result in pathological cases, with almost a
	// billion elts in the Parse_choice_pool. This blows up the
	// resident-set size (RSS) over time. Avoid this issue by trimming.
	// (English & Russian stay below one million).
	// Do this here, and not elsewhere, simply because there's no
	// access to the pool_size at any later point in time.
	bool trim = false;
	if (3012012 < pool_size(pex->Parse_choice_pool)) trim = true;
#endif

	pool_delete(pex->Pset_bucket_pool);
	pool_delete(pex->Parse_choice_pool);

	xfree((void *) pex, sizeof(extractor_t));

#if HAVE_MALLOC_TRIM
	// malloc_trim() is a gnu extension.  An alternative would be
	// to call madvise(MADV_DONTNEED) but this is more complicated.
	if (trim) malloc_trim(0);
#endif
}

/**
 * Return a dummy connector that represents a null tracon for word \p w.
 * Its purpose is to greatly simplify the condition in x_table_pointer().
 * \p w may be in the range [-1,sentence length].
 * We assume here is that an integer check and assignment is thread-safe.
 */
static Connector *dummy_null_tracon(int w)
{
	/* +1 for w+1 (see below).
	 * +1 for invocations with w equal to MAX_SENTENCE. */
	static Connector dnt[MAX_SENTENCE+1+1];

	/* w+1 supports invocations with w==-1. */
	if (dnt[w+1].tracon_id != w) dnt[w+1].tracon_id = w;
	return &dnt[w+1];
}

/**
 * Returns the pointer to this info, NULL if not there.
 * Note that there is no need to use (lw, rw) as keys because tracon_id
 * values are not shared between words.
 */
static Pset_bucket *x_table_pointer(int lw, int rw,
                                    Connector *le, Connector *re,
                                    unsigned int null_count, extractor_t * pex)
{
	int l_id = (NULL != le) ? le->tracon_id : lw;
	int r_id = (NULL != re) ? re->tracon_id : rw;
	unsigned int hash = pair_hash(lw, rw, l_id, r_id, null_count);
	Pset_bucket *t = pex->x_table[hash & (pex->x_table_size-1)];

	for (; t != NULL; t = t->next)
	{
		if ((t->set.le->tracon_id == l_id) && (t->set.re->tracon_id == r_id) &&
		    (t->set.null_count == null_count)) return t;
	}
	return NULL;
}

/**
 * Stores the value in the x_table.  Assumes it's not already there.
 */
static Pset_bucket * x_table_store(int lw, int rw,
                                  Connector *le, Connector *re,
                                  unsigned int null_count, extractor_t * pex)
{
	int32_t l_id = (NULL != le) ? le->tracon_id : lw;
	int32_t r_id = (NULL != re) ? re->tracon_id : rw;
	unsigned int h = pair_hash(lw, rw, l_id, r_id, null_count);
	Pset_bucket **t = &pex->x_table[h & (pex->x_table_size -1)];
	Pset_bucket *n = pool_alloc(pex->Pset_bucket_pool);

	n->set.lw = lw;
	n->set.rw = rw;
	n->set.null_count = null_count;
	n->set.le = (NULL != le) ? le : dummy_null_tracon(lw);
	n->set.re = (NULL != re) ? re : dummy_null_tracon(rw);
	n->set.count = 0;
	n->set.first = NULL;
	n->set.num_pc = 0;

	n->next = *t;
	*t = n;
	return n;
}

/** Create a bogus parse set that only holds lw, rw. */
static Parse_set* dummy_set(int lw, int rw,
                            unsigned int null_count, extractor_t * pex)
{
	Pset_bucket *dummy;
	dummy = x_table_pointer(lw, rw, NULL, NULL, null_count, pex);
	if (dummy) return &dummy->set;

	dummy = x_table_store(lw, rw, NULL, NULL, null_count, pex);
	dummy->set.count = 1;
	return &dummy->set;
}

static count_t table_count(count_context_t * ctxt,
                           int lw, int rw, Connector *le, Connector *re,
                           unsigned int null_count)
{
	/* This check is not necessary for correctness, but it saves CPU time.
	 * If a cross link would result, immediately return 0. Note that there is
	 * no need to check here if the nearest_word fields are in the range
	 * [lw, rw] due to the way start_word/end_word are computed, and due to
	 * nearest_word checks in form_match_list(). */
	if ((le != NULL) && (re != NULL) && (le->nearest_word > re->nearest_word))
		return 0;

	Count_bin *count = table_lookup(ctxt, lw, rw, le, re, null_count, NULL);

	/* If there's no counter, then there's no way to parse. */
	if (NULL == count) return 0;

	/* hist_total() from histogram.h is used here, but note that anyway
	 * defining PERFORM_COUNT_HISTOGRAMMING=1 will break the code in this
	 * file due to incompatibilities caused when count_t and w_count_t got
	 * introduced. One way to fix it is to define Count_bin to use
	 * count_t instead of w_count_t. There is no point to fix it for now. */
	return hist_total(count);
}

static bool fetch_counts(count_context_t *ctxt, count_t count[4],
                         int ew, int w, Connector *e, Connector *c,
                         unsigned int null_count)
{
	count[0] = table_count(ctxt, ew, w, e->next, c->next, null_count);

	if (e->multi)
		count[1] = table_count(ctxt, ew, w, e, c->next, null_count);

	if (c->multi)
		count[2] = table_count(ctxt, ew, w, e->next, c, null_count);

	if (e->multi && c->multi)
		count[3] = table_count(ctxt, ew, w, e, c, null_count);

	return (count[0] > 0) || (count[1] > 0) || (count[2] > 0) || (count[3] > 0);
}

static
Parse_set *mk_parse_set(fast_matcher_t *mchxt,
                        count_context_t *ctxt, count_t count,
                        int lw, int rw,
                        Connector *le, Connector *re, unsigned int null_count,
                        extractor_t *pex);
static
bool smk_parse_set(fast_matcher_t *mchxt,
                   count_context_t *ctxt, count_t count[4],
                   int lw, int rw,
                   Connector *le, Connector *re, unsigned int null_count,
                   extractor_t *pex, Parse_set *s[4])
{
	s[0] = mk_parse_set(mchxt, ctxt, count[0], lw, rw, le->next, re->next,
	                    null_count, pex);

	if (le->multi)
		s[1] = mk_parse_set(mchxt, ctxt, count[1], lw, rw, le, re->next,
		                    null_count, pex);

	if (re->multi)
		s[2] = mk_parse_set(mchxt, ctxt, count[2], lw, rw, le->next, re,
		                    null_count, pex);

	if (le->multi && re->multi)
		s[3] = mk_parse_set(mchxt, ctxt, count[3], lw, rw, le, re,
		                    null_count, pex);

	return ((s[0] != NULL) || (s[1] != NULL) || (s[2] != NULL) || (s[3] != NULL));
}

/**
 * returns NULL if there are no ways to parse, or returns a pointer
 * to a set structure representing all the ways to parse.
 *
 * This code is similar to do_count() in count.c -- for a good reason:
 * the do_count() function did a full parse, but didn't actually
 * allocate a memory structures to hold the parse.  This also does
 * a full parse, but it also allocates and fills out the various
 * parse structures.
 */
static
Parse_set * mk_parse_set(fast_matcher_t *mchxt,
                 count_context_t * ctxt, count_t count,
                 int lw, int rw,
                 Connector *le, Connector *re, unsigned int null_count,
                 extractor_t * pex)
{
	if (mchxt->failed) return NULL;
	if (!valid_nearest_words(le, re, lw, rw)) return NULL;

	assert(null_count < 0x7fff, "Called with null_count < 0.");

	if (count < 0)
		count = table_count(ctxt, lw, rw, le, re, null_count);
	if (count == 0) return NULL;

	Pset_bucket *xtp = x_table_pointer(lw, rw, le, re, null_count, pex);

	/* Perhaps we've already computed it; if so, return it. */
	if (xtp != NULL) return &xtp->set;

	/* Start it out with the empty set of parse choices. */
	/* This entry must be updated before we return. */
	xtp = x_table_store(lw, rw, le, re, null_count, pex);

	/* The count we previously computed; it's non-zero. */
	xtp->set.count = count;

	//#define NUM_PARSES 4
	// xtp->set.cost_cutoff = hist_cost_cutoff(count, NUM_PARSES);
	// xtp->set.cut_count = hist_cut_total(count, NUM_PARSES);

	RECOUNT({xtp->set.recount = 1;})

	/* If the two words are next to each other, the count == 1 */
	if (lw + 1 == rw) return &xtp->set;

	/* The left and right connectors are null, but the two words are
	 * NOT next to each-other.  */
	if ((le == NULL) && (re == NULL))
	{
		Parse_set* pset;
		Parse_set* dummy;
		Disjunct* dis;

		if (!pex->islands_ok && (lw != -1) && (pex->words[lw].d != NULL))
			return &xtp->set;
		if (null_count == 0) return &xtp->set;

		RECOUNT({xtp->set.recount = 0;})

		int w = lw + 1;
		for (int opt = 0; opt <= (int)pex->words[w].optional; opt++)
		{
			null_count += opt;
			for (dis = pex->words[w].d; dis != NULL; dis = dis->next)
			{
				if (dis->left == NULL)
				{
					pset = mk_parse_set(mchxt, ctxt, -1,
					                    w, rw, dis->right, NULL,
					                    null_count-1, pex);
					if (pset == NULL) continue;
					dummy = dummy_set(lw, w, null_count-1, pex);
					record_choice(dummy, NULL,
					              pset, dis->right,
					              dis, &xtp->set, pex);
					RECOUNT({xtp->set.recount += pset->recount;})
				}
			}
			pset = mk_parse_set(mchxt, ctxt, -1,
			                    w, rw, NULL, NULL,
			                    null_count-1, pex);
			if (pset != NULL)
			{
				dummy = dummy_set(lw, w, null_count-1, pex);
				record_choice(dummy, NULL,
				              pset, NULL,
				              NULL, &xtp->set, pex);
				RECOUNT({xtp->set.recount += pset->recount;})
			}
		}
		return &xtp->set;
	}

	int start_word;
	if (le == NULL)
	{
		start_word = MAX(lw+1, re->farthest_word);
	}
	else
	{
		start_word = le->nearest_word;
	}

	int end_word;
	if (re == NULL)
	{
		end_word = MIN(rw, le->farthest_word+1);
	}
	else
	{
		if ((le != NULL) && (re->nearest_word > le->farthest_word))
			end_word = le->farthest_word + 1;
		else
			end_word = re->nearest_word + 1;
	}

	/* This condition can never be true here. It is included so GCC
	 * will be able to optimize the loop over "null_count".  Without
	 * this check, GCC thinks this loop may be an infinite loop and
	 * it may omit some optimizations. */
	if (UINT_MAX == null_count) return NULL;

	RECOUNT({xtp->set.recount = 0;})
	for (int w = start_word; w < end_word; w++)
	{
		/* Start of nonzero leftcount/rightcount range cache check. */
		Connector *fml_re = re;       /* For form_match_list() only */

		if (le != NULL)
		{
			if (no_count(ctxt, 0, le, w - le->nearest_word, null_count)) continue;
			if ((re != NULL) && (re->farthest_word <= w))
			{
				if (no_count(ctxt, 1, re, w - re->farthest_word, null_count))
					fml_re = NULL;
			}
		}
		else
		{
			/* Here re != NULL. */
			if (no_count(ctxt, 1, re, w - re->farthest_word, null_count)) continue;
		}
		/* End of nonzero leftcount/rightcount range cache check. */

		match_list_cache *mlcl = NULL, *mlcr = NULL;

		if (le != NULL)
			mlcl = get_cached_match_list(ctxt, 0, w, le);
		if (fml_re != NULL && ((le == NULL) || (re->farthest_word <= w)))
			mlcr = get_cached_match_list(ctxt, 1, w, re);

		size_t mlb = form_match_list(mchxt, w, le, lw, fml_re, rw, mlcl, mlcr);
		if(mchxt->failed) return NULL;

		for (size_t mle = mlb; get_match_list_element(mchxt, mle) != NULL; mle++)
		{
			Disjunct *d = get_match_list_element(mchxt, mle);

			for (unsigned int lnull_count = 0; lnull_count <= null_count; lnull_count++)
			{
				bool Lmatch = d->match_left;
				bool Rmatch = d->match_right;
				/* Here, lnull_count and rnull_count are the null_counts
				 * we're assigning to those parts respectively. */
				unsigned int rnull_count = null_count - lnull_count;

				/* Now, we determine if (based on table only) we can see that
				   the current range is not parsable. */

				count_t lcount[4] = { 0 }, rcount[4] = { 0 };
				if (Lmatch)
					Lmatch = fetch_counts(ctxt, lcount, lw, w, le, d->left, lnull_count);
				if (Rmatch && (Lmatch || (le == NULL)))
					Rmatch = fetch_counts(ctxt, rcount, w, rw, d->right, re, rnull_count);

				count_t l_bnr = 0, r_bnl = 0;
				if (Lmatch)
					l_bnr = table_count(ctxt, w, rw, d->right, re, rnull_count);
				else
				{
					if (!Rmatch) continue; /* Left and right counts are 0. */
					if (le == NULL)
						r_bnl = table_count(ctxt, lw, w, le, d->left, lnull_count);
				}

				Parse_set *ls[4] = { NULL };
				bool ls_exists = false;
				if (Lmatch && (Rmatch || (l_bnr > 0)))
				{
					ls_exists = smk_parse_set(mchxt, ctxt, lcount,
					                          lw, w, le, d->left,
					                          lnull_count, pex, ls);


					if (ls_exists)
					{
						/* Evaluate using the left match, but not the right */
						Parse_set* rset = mk_parse_set(mchxt, ctxt, l_bnr,
						                               w, rw, d->right, re,
						                               rnull_count, pex);
						if (rset != NULL)
						{
							for (int i = 0; i < 4; i++)
							{
								if (ls[i] == NULL) continue;
								/* this ordering is probably not consistent with
								 * that needed to use list_links */
								record_choice(ls[i], d->left,
								              rset, NULL /* d->right */,
								              d, &xtp->set, pex);
								RECOUNT({xtp->set.recount += (w_count_t)ls[i]->recount * rset->recount;})
							}
						}
					}
				}

				if (Rmatch && (ls_exists || (r_bnl > 0)))
				{
					Parse_set *rs[4] = { NULL };
					bool rs_exists = smk_parse_set(mchxt, ctxt, rcount,
					                               w, rw, d->right, re,
					                               rnull_count, pex, rs);

					if (rs_exists)
					{
						if (le == NULL)
						{
							/* Evaluate using the right match, but not the left */
							Parse_set* lset = mk_parse_set(mchxt, ctxt, r_bnl,
							                               lw, w, le, d->left,
							                               lnull_count, pex);

							if (lset != NULL)
							{
								for (int j = 0; j < 4; j++)
								{
									if (rs[j] == NULL) continue;
									/* this ordering is probably not consistent with
									 * that needed to use list_links */
									record_choice(lset,
									              d->left,  /* NULL indicates no link */
									              rs[j], d->right,
									              d, &xtp->set, pex);
									RECOUNT({xtp->set.recount += lset->recount * rs[j]->recount;})
								}
							}
						}
						else
						{
							for (int i = 0; i < 4; i++)
							{
								if (ls[i] == NULL) continue;
								/* This ordering is probably not consistent with that
								 * needed to use list_links. (??) */
								for (int j = 0; j < 4; j++)
								{
									if (rs[j] == NULL) continue;
									record_choice(ls[i], d->left,
									              rs[j], d->right,
									              d, &xtp->set, pex);
									RECOUNT({xtp->set.recount += ls[i]->recount * rs[j]->recount;})
								}
							}
						}
					}
				}
			}
		}
		pop_match_list(mchxt, mlb);
	}
	return &xtp->set;
}

/**
 * Return TRUE if and only if an overflow in the number of parses
 * occurred. Use a 64-bit int for counting.
 */
static bool set_node_overflowed(Parse_set *set)
{
	Parse_choice *pc;
	w_count_t n = 0;
	if (set == NULL || set->first == NULL) return false;

	for (pc = set->first; pc != NULL; pc = pc->next)
	{
		n += (w_count_t)pc->set[0]->count * pc->set[1]->count;
		if (PARSE_NUM_OVERFLOW < n) return true;
	}
	return false;
}

static bool set_overflowed(extractor_t * pex)
{
	unsigned int i;

	assert(pex->x_table != NULL, "called set_overflowed with x_table==NULL");
	for (i=0; i<pex->x_table_size; i++)
	{
		Pset_bucket *t;
		for (t = pex->x_table[i]; t != NULL; t = t->next)
		{
			if (set_node_overflowed(&t->set)) return true;
		}
	}
	return false;
}

/**
 * This is the top level call that computes the whole parse-set.
 * It creates the necessary hash table (x_table) which will be freed at
 * the same time the parse-set related memory is freed.
 *
 * This assumes that do_parse() has been run, and that the count_context
 * is filled with the values thus computed.  This function is structured
 * much like do_parse(), which wraps the main workhorse do_count().
 *
 * If the number of linkages gets huge, then the counts can overflow.
 * We check if this has happened when verifying the parse-set.
 * This routine returns TRUE iff an overflow occurred.
 */

static bool build_parse_set_c(extractor_t* pex, Sentence sent,
                    fast_matcher_t *mchxt,
                    count_context_t *ctxt,
                    unsigned int null_count, Parse_Options opts)
{
	pex->words = sent->word;
	pex->islands_ok = opts->islands_ok;

	pex->parse_set =
		mk_parse_set(mchxt, ctxt, -1,
		             -1, sent->length, NULL, NULL, null_count+1, pex);

	return set_overflowed(pex);
}

static Connector *get_tracon_by_id(const Disjunct *d, int32_t tracon_id,
                                   int dir)
{
	if (tracon_id < 0) return NULL; /* See make_choice() */
	for (Connector *c = dir ? d->right : d->left; c != NULL; c = c->next)
		if (tracon_id == c->tracon_id) return c;

	assert(0, "tracon_id %d not found on disjunct %p in direction %d\n",
	       tracon_id, d, dir);
}

static bool is_zero_tracon(Connector *c)
{
	return (c == NULL) || (c->tracon_id < NULL_TRACON_BLOCK);
}

/**
 * Assemble the link array and the chosen_disjuncts of a linkage.
 */
static void issue_link(Linkage lkg, int lr, Parse_choice *pc,
                       const Parse_set *set)
{
	Connector *lc = lr ? get_tracon_by_id(pc->md, pc->r_id, 1) : set->le;
	if (is_zero_tracon(lc)) return; /* No choice to record. */

	lkg->chosen_disjuncts[lr ? pc->set[1]->lw : pc->set[0]->rw] = pc->md;

	Connector *rc = lr ? set->re : get_tracon_by_id(pc->md, pc->l_id, 0);
	if (is_zero_tracon(rc)) return; /* No choice to record. */

	assert(lkg->num_links < lkg->lasz, "Linkage array too small!");
	Link *link = &lkg->link_array[lkg->num_links];
	link->lw = pc->set[lr]->lw;
	link->rw = pc->set[lr]->rw;
	link->lc = lc;
	link->rc = rc;
	lkg->num_links++;
}

static void issue_links_for_choice(Linkage lkg, Parse_choice *pc,
                                   const Parse_set *set)
{
	issue_link(lkg, /*lr*/0, pc, set);
	issue_link(lkg, /*lr*/1, pc, set);
}

/**
 * Recursively find the \p index'th path in the parse-set tree provided by
 * \p Parse_set and construct the corresponding linkage into the result
 * parameter \p lkg.
 *
 * In order to generate all the possible linkages, the top-level function
 * is repetitively invoked, when \p index is changing from 0 to
 * \c num_linkages_found-1 (by extract_links(), see process_linkages()).
 *
 * How it works:
 *
 * Each linkage has the abstract form of a binary tree, with left and
 * right subtrees.  The Parse_set is an encoding for all possible
 * trees. Selecting a linkage is then a matter of selecting  tree from
 * out of the parse-set.
 *
 * Each "level" in the parse-set S consists of a linked list of
 * Parse_choice elements, denoted by Cₘ in the diagram below (running
 * from C₀ thru Cₖ).  Each Parse_choice contains pointers to two
 * Parse_set elements, denoted below as S0ₘ and S1ₘ. The structure is
 * recursive, so that S0ₘ and S1ₘ in turn point to link lists of
 * Parse_choice. This is shown in ASCII-art below.
 *
 *         S
 *         |
 *         C₀-------------C₁----------C₂--------C₃- ... --Cₖ
 *        / \            / \         / \       / \
 *       /   \          /   \       /   \
 *     S0₀    S1₀     S0₁    S1₁  S0₂    S1₂
 *      |     |
 *      |     C----C-----C
 *      |
 *      C---C----C----C
 *
 * A single linkage is (conceptually) a tree of Parse_choice, selected
 * from the Parse_set as follows. Starting from the top S, pick one Cₘ.
 * This becomes the linkage root. Under it are  S0ₘ and S1ₘ. Pick some
 * C (any C) from the list of C's given by S0ₘ. Likewise, pick some C
 * from the S1ₘ list. These two become the left and right sides under
 * the linkage root. Continue recursively, until leaves are reached.
 *
 * The algo is based on our knowledge of the exact number of paths in each
 * Parse_set element. Note that the count of the root Parse_set (used at
 * the top-level invocation) is equal to num_linkages_found.
 *
 * Each list_links() invocation is done with an \p index parameter
 * within the range of 0 to \c set->count-1 in order to extract all the
 * paths from this set. All the \p index values in that range are used.
 *
 * First a selection of the Parse_choice element within the given
 * Parse_set (with cardinality k) is done.
 * We know that:
 *             k-1
 * set->count = ∑ S0ₘ * S1ₘ
 *             m=0
 * when S0ₘ and S1ₘ are the number of elements in S0  and S1
 * (correspondingly) of the m'th Parse_choice element in the chain.
 *
 * The linkage paths of of a Parse_set element are distributed between its
 * Parse_choice elements, each has its share ((S0ₘ * S1ₘ) for the m'th
 * element). We scan these Parse_choice elements until we find the element
 * that corresponds to \p index. A new index (called Nindex below) is
 * computed, which has the property of ranging between 0 and
 * (S0ₘ * S1ₘ)-1. It is used to further select a path in the selected
 * Parse_choice element m. To that end we need to use its S0 and S1
 * components in all possible combinations (when the total number of
 * combinations is (S0ₘ * S1ₘ)):
 *
 * For S0: (Nindex % pc->set[0]->count) ranges from 0 to (S0ₘ-1).
 * For S1: (Nindex / pc->set[0]->count) ranges from 0 to (S1ₘ-1).
 */
static void list_links(Linkage lkg, Parse_set * set, int index)
{
	Parse_choice *pc;
	count_t n; /* No overflow - see extract_links() and process_linkages() */

	assert(set != NULL, "Unexpected NULL Parse_set");
	if (set->first == NULL) return;
	for (pc = set->first; pc != NULL; pc = pc->next) {
		n = pc->set[0]->count * pc->set[1]->count;
		if (index < n) break;
		index -= n;
	}
	assert(pc != NULL, "walked off the end in list_links");
	issue_links_for_choice(lkg, pc, set);

	list_links(lkg, pc->set[0], index % pc->set[0]->count);
	list_links(lkg, pc->set[1], index / pc->set[0]->count);
}

static void list_random_links(Linkage lkg, unsigned int *rand_state,
                              Parse_set * set)
{
	assert(set != NULL, "Unexpected NULL Parse_set");
	if (set->first == NULL) return;

	/* Avoid calling rand_r() for the common case of a single element. */
	unsigned int new_index = (set->num_pc == 1) ? 0 :
		rand_r(rand_state) % set->num_pc;

	Parse_choice *pc;
	for (pc = set->first; new_index > 0; pc = pc->next)
		new_index--;

	issue_links_for_choice(lkg, pc, set);
	list_random_links(lkg, rand_state, pc->set[0]);
	list_random_links(lkg, rand_state, pc->set[1]);
}

/**
 * Generate the list of all links of the index'th parsing of the
 * sentence.  For this to work, you must have already called parse, and
 * already built the whole_set.
 */
static void extract_links_c(extractor_t * pex, Linkage lkg)
{
	int index = lkg->lifo.index;
	if (index < 0)
	{
		bool repeatable = false;
		if (0 == pex->rand_state) repeatable = true;
		if (repeatable) pex->rand_state = index;
		list_random_links(lkg, &pex->rand_state, pex->parse_set);
		if (repeatable)
			pex->rand_state = 0;
		else
			lkg->sent->rand_state = pex->rand_state;
	}
	else {
		list_links(lkg, pex->parse_set, index);
	}
}

static void mark_used_disjunct(Parse_set *set, bool *disjunct_used)
{
	if (set == NULL || set->first == NULL) return;

	for (Parse_choice *pc = set->first; pc != NULL; pc = pc->next)
	{
		if (pc->md->ordinal != -1)
			disjunct_used[pc->md->ordinal] = true;
	}
}

static void mark_used_disjuncts_c(extractor_t *pex, bool *disjunct_used)
{
	assert(pex->x_table != NULL, "x_table==NULL");

	for (unsigned int i = 0; i < pex->x_table_size; i++)
	{
		for (Pset_bucket *t = pex->x_table[i]; t != NULL; t = t->next)
			mark_used_disjunct(&t->set, disjunct_used);
	}
}

// ==================================================
#ifdef PC_DISPLAY
#include "pc-display.c"
#endif

static bool ex_same_key(const Parse_set *a,const Parse_set *b) {
 if(!a || !b)return a==b;
 return a->le==b->le && a->re==b->re && a->lw==b->lw && a->rw==b->rw && a->null_count==b->null_count;
}
static bool ex_same_forest(extractor_t *a,extractor_t *b) {
 if(a->x_table_size!=b->x_table_size || !ex_same_key(a->parse_set,b->parse_set))return false;
 for(unsigned int i=0;i<a->x_table_size;i++) {
  Pset_bucket *x=a->x_table[i],*y=b->x_table[i];
  for(;x && y;x=x->next,y=y->next) {
   Parse_set *s=&x->set,*t=&y->set;
   if(!ex_same_key(s,t) || s->count!=t->count || s->num_pc!=t->num_pc)return false;
   Parse_choice *p=s->first,*q=t->first;
   for(;p && q;p=p->next,q=q->next)
    if(p->md!=q->md || p->l_id!=q->l_id || p->r_id!=q->r_id ||
       !ex_same_key(p->set[0],q->set[0]) || !ex_same_key(p->set[1],q->set[1]))return false;
   if(p || q)return false;
  }
  if(x || y)return false;
 }
 return true;
}
static bool ex_ensure_native_mirror(extractor_t *p) {
 if(!p->native_storage || p->parse_set)return true;
 if(!p->x_table_size){p->x_table_size=p->native_table_size;p->x_table=calloc(p->x_table_size,sizeof(*p->x_table));}
 if(!storage_forest_export || storage_forest_export(p)<0){ex_failed(p);return false;}
 return true;
}
bool build_parse_set(extractor_t *p,Sentence s,fast_matcher_t *m,count_context_t *c,unsigned int nc,Parse_Options o) {
 p->words=s->word;p->islands_ok=o->islands_ok;
 p->native_storage=native_forest_enabled && lisp_ex_build && lisp_ex_links && lisp_ex_mark;
 if(p->x_table_size)p->native_table_size=p->x_table_size;
 if(p->native_storage && !ex_verify){xfree(p->x_table,p->x_table_size*sizeof(*p->x_table));p->x_table=NULL;p->x_table_size=0;}
 if(!p->native_storage && !p->x_table_size){p->x_table_size=p->native_table_size;p->x_table=calloc(p->x_table_size,sizeof(*p->x_table));}
 extractor_t *oracle=NULL;bool expected=false;
 if(ex_verify && lisp_ex_build) {
  oracle=extractor_new_storage(s,false);expected=build_parse_set_c(oracle,s,m,c,nc,o);
  if(s->lisp_fast_match_error) {free_extractor(oracle);return false;}
 }
 int result;
 if(lisp_ex_build) {ex_stats[1]++;result=lisp_ex_build(p,s,m,c,nc,o);if(result<0)ex_failed(p);}
 else {ex_stats[0]++;result=build_parse_set_c(p,s,m,c,nc,o);}
 if(oracle) {
  if(p->native_storage && !p->failed)ex_ensure_native_mirror(p);
  if(!p->failed && !s->lisp_fast_match_error) {
   if(result!=(int)expected || !ex_same_forest(p,oracle)) {
    ex_stats[6]++;ex_failed(p);prt_error("Lisp extraction forest differs from C\n");
   } else {
    ex_stats[4]++;if(result)ex_stats[12]++;
    for(unsigned int h=0;h<p->x_table_size;h++)for(Pset_bucket *b=p->x_table[h];b;b=b->next) {
     ex_stats[10]++;ex_stats[11]+=b->set.num_pc;
    }
   }
  }
  free_extractor(oracle);
 }
 return result>0;
}
void extract_links(extractor_t *p,Linkage lkg) {
 if(p->failed)return;
 if(p->native_storage && (ex_verify || !lisp_ex_links) && !ex_ensure_native_mirror(p))return;
 if(!lisp_ex_links) {ex_stats[2]++;extract_links_c(p,lkg);return;}
 unsigned int initial_p=p->rand_state,initial_s=lkg->sent->rand_state,expected_p=0,expected_s=0;
 struct Linkage_s oracle={0};
 if(ex_verify) {
  oracle=*lkg;oracle.link_array=calloc(lkg->lasz,sizeof(Link));
  memcpy(oracle.link_array,lkg->link_array,lkg->num_links*sizeof(Link));
  oracle.chosen_disjuncts=malloc(lkg->cdsz*sizeof(*oracle.chosen_disjuncts));
  memcpy(oracle.chosen_disjuncts,lkg->chosen_disjuncts,lkg->cdsz*sizeof(*oracle.chosen_disjuncts));
  bool old_shadow=lg_so_rand_shadow(true);extract_links_c(p,&oracle);lg_so_rand_shadow(old_shadow);expected_p=p->rand_state;expected_s=lkg->sent->rand_state;
  p->rand_state=initial_p;lkg->sent->rand_state=initial_s;
 }
 ex_stats[3]++;ex_stats[lkg->lifo.index<0?7:8]++;
 if(lisp_ex_links(p,lkg)<0)ex_failed(p);
 if(ex_verify) {
  if(!p->failed) {
   bool same=lkg->num_links==oracle.num_links && p->rand_state==expected_p && lkg->sent->rand_state==expected_s;
   if(same)same=memcmp(lkg->chosen_disjuncts,oracle.chosen_disjuncts,lkg->cdsz*sizeof(*oracle.chosen_disjuncts))==0;
   for(uint32_t i=0;i<lkg->num_links && same;i++) {
    Link *a=&lkg->link_array[i],*b=&oracle.link_array[i];
    same=a->lw==b->lw && a->rw==b->rw && a->lc==b->lc && a->rc==b->rc;
   }
   if(same)ex_stats[5]++;
   else {ex_stats[6]++;ex_failed(p);prt_error("Lisp extracted links or random state differ from C\n");}
  }
  free(oracle.link_array);free(oracle.chosen_disjuncts);
 }
 if(p->failed) {p->rand_state=initial_p;lkg->sent->rand_state=initial_s;}
}
void mark_used_disjuncts(extractor_t *p,bool *used) {
 if(p->failed)return;
 if(p->native_storage && !lisp_ex_mark && !ex_ensure_native_mirror(p))return;
 if(lisp_ex_mark) {if(lisp_ex_mark(p,used)<0)ex_failed(p);else ex_stats[9]++;}
 else mark_used_disjuncts_c(p,used);
}
#define EX_API(ret,name,args) link_public_api(ret) name args;ret name args
EX_API(void,lg_set_extraction,(lg_ex_build_fn b,lg_ex_links_fn l,lg_ex_mark_fn m,lg_ex_release_fn r)) {lisp_ex_build=b;lisp_ex_links=l;lisp_ex_mark=m;lisp_ex_release=r;}
EX_API(Sentence,lg_ex_sentence,(extractor_t *p)) {return p->sent;}
EX_API(int,lg_ex_failed,(extractor_t *p)) {return p->failed || p->sent->lisp_fast_match_error;}
/* L-2.15h: where lg_ex_failed() reads, for Lisp to read it without a call. */
EX_API(int,lg_ex_offset,(int k)) {switch(k){case 0:return (int)offsetof(extractor_t,failed);case 1:return (int)offsetof(extractor_t,sent);case 2:return (int)sizeof(bool);default:abort();}}
EX_API(Parse_set *,lg_ex_lookup,(extractor_t *p,int lw,int rw,Connector *le,Connector *re,unsigned int nc)) {Pset_bucket *b=x_table_pointer(lw,rw,le,re,nc,p);return b?&b->set:NULL;}
EX_API(Parse_set *,lg_ex_store,(extractor_t *p,int lw,int rw,Connector *le,Connector *re,unsigned int nc)) {return &x_table_store(lw,rw,le,re,nc,p)->set;}
EX_API(void,lg_ex_count,(Parse_set *s,int n)) {s->count=n;}
EX_API(void,lg_ex_record,(extractor_t *p,Parse_set *s,Parse_set *l,Connector *lc,Parse_set *r,Connector *rc,Disjunct *d)) {record_choice(l,lc,r,rc,d,s,p);}
EX_API(void,lg_ex_root_set,(extractor_t *p,Parse_set *s)) {p->parse_set=s;}
EX_API(Parse_set *,lg_ex_root,(extractor_t *p)) {return p->parse_set;}
EX_API(int,lg_ex_set_int,(Parse_set *s,int f)) {
 switch(f){case 0:return s->count;case 1:return s->lw;case 2:return s->rw;case 3:return s->null_count;case 4:return s->num_pc;default:abort();}
}
EX_API(void *,lg_ex_set_ptr,(Parse_set *s,int f)) {switch(f){case 0:return s->le;case 1:return s->re;case 2:return s->first;default:abort();}}
EX_API(void *,lg_ex_choice_ptr,(Parse_choice *p,int f)) {switch(f){case 0:return p->next;case 1:return p->set[0];case 2:return p->set[1];case 3:return p->md;default:abort();}}
EX_API(int,lg_ex_choice_id,(Parse_choice *p,int dir)) {return dir?p->r_id:p->l_id;}
EX_API(int,lg_ex_connector_id,(Connector *c)) {return c->tracon_id;}
EX_API(unsigned int,lg_ex_table_size,(extractor_t *p)) {return p->x_table_size;}
EX_API(Parse_set *,lg_ex_head,(extractor_t *p,unsigned int i)) {Pset_bucket *b=p->x_table[i];return b?&b->set:NULL;}
EX_API(Parse_set *,lg_ex_next,(Parse_set *s)) {Pset_bucket *b=(Pset_bucket *)s;return b->next?&b->next->set:NULL;}
EX_API(int,lg_ex_index,(Linkage l)) {return l->lifo.index;}
EX_API(unsigned int,lg_ex_rand,(extractor_t *p)) {return p->rand_state;}
EX_API(void,lg_ex_rand_set,(extractor_t *p,unsigned int n)) {p->rand_state=n;}
EX_API(void,lg_ex_sent_rand_set,(Linkage l,unsigned int n)) {l->sent->rand_state=n;}
EX_API(int,lg_ex_chosen,(Linkage l,int w,Disjunct *d)) {if(w<0 || (size_t)w>=l->cdsz)return -1;l->chosen_disjuncts[w]=d;return 0;}
EX_API(int,lg_ex_link,(Linkage l,int lw,int rw,Connector *lc,Connector *rc)) {if(l->num_links>=l->lasz)return -1;Link *a=&l->link_array[l->num_links++];a->lw=lw;a->rw=rw;a->lc=lc;a->rc=rc;return 0;}
EX_API(int,lg_ex_ordinal,(Disjunct *d)) {return d->ordinal;}
EX_API(int,lg_ex_used,(extractor_t *p,bool *a,int i)) {if(i<0 || (unsigned int)i>=p->sent->wildcard_word_num_disjuncts)return -1;a[i]=true;return 0;}
EX_API(void,lg_ex_verify,(int on)) {ex_verify=!!on;}
/* L-2.14s: the native parse (src/native-parse.lisp) runs only when C does
 * not build its own forest to compare. */
EX_API(int,lg_ex_verifying,(void)) {return ex_verify;}
EX_API(void,lg_ex_reset_stats,(void)) {memset(ex_stats,0,sizeof(ex_stats));}
EX_API(uint64_t,lg_ex_stat,(int i)) {return ex_stats[i];}
EX_API(uint64_t,lg_ex_rand_oracle,(unsigned int seed)) {unsigned int n=seed;unsigned int r=lg_so_rand_c(&n);return ((uint64_t)n<<32)|r;}
EX_API(Parse_set *,lg_ex_entry,(extractor_t *p,Parse_set *previous)) {
 unsigned int i=0;
 if(previous) {
  Pset_bucket *b=(Pset_bucket *)previous;if(b->next)return &b->next->set;
  int lw=previous->lw==255?-1:previous->lw;
  i=(pair_hash(lw,previous->rw,previous->le->tracon_id,previous->re->tracon_id,previous->null_count)&(p->x_table_size-1))+1;
 }
 for(;i<p->x_table_size;i++)if(p->x_table[i])return &p->x_table[i]->set;
 return NULL;
}
EX_API(void,lg_ex_test_seed,(Sentence s,unsigned int n)) {s->rand_state=n;lg_so_sentence_changed(s,7);}
EX_API(unsigned int,lg_ex_test_seed_get,(Sentence s)) {return s->rand_state;}
EX_API(int,lg_ex_test_mutate_link,(Linkage l)) {if(!l->num_links)return 0;l->link_array[0].rw=(l->link_array[0].rw+1)%l->sent->length;return 1;}
/* Tiny forests exercise indexed selection, overflow and RNG without large
 * ambiguous sentences. Storage is native; all extraction still uses the
 * ordinary public dispatcher and its C-oracle comparison. */
typedef struct {extractor_t *p;struct Sentence_s sent;struct Linkage_s link;Disjunct d[2];Connector con[4];} ex_fixture;
EX_API(ex_fixture *,lg_ex_fixture,(int left_count,int right_count)) {
 ex_fixture *f=calloc(1,sizeof(*f));f->sent.length=3;f->sent.wildcard_word_num_disjuncts=2;
 f->sent.word=calloc(3,sizeof(Word));f->p=calloc(1,sizeof(*f->p));extractor_t *p=f->p;
 p->sent=&f->sent;p->words=f->sent.word;p->x_table_size=16;p->x_table=calloc(16,sizeof(*p->x_table));
 p->Pset_bucket_pool=pool_new(__func__,"fixture sets",16,sizeof(Pset_bucket),false,false,false);
 p->Parse_choice_pool=pool_new(__func__,"fixture choices",16,sizeof(Parse_choice),false,false,false);
 for(int i=0;i<4;i++)f->con[i].tracon_id=300+i;
 for(int i=0;i<2;i++) {f->d[i].left=&f->con[1];f->d[i].right=&f->con[2];f->d[i].ordinal=i;}
 Parse_set *l=&x_table_store(0,1,&f->con[0],&f->con[1],0,p)->set;l->count=left_count;
 Parse_set *r=&x_table_store(1,2,&f->con[2],&f->con[3],0,p)->set;r->count=right_count;
 Parse_set *root=&x_table_store(0,2,&f->con[0],&f->con[3],0,p)->set;
 int64_t count=(int64_t)2*left_count*right_count;root->count=count>INT_MAX?INT_MAX:count;
 record_choice(l,&f->con[1],r,&f->con[2],&f->d[0],root,p);
 record_choice(l,&f->con[1],r,&f->con[2],&f->d[1],root,p);p->parse_set=root;
 f->link.sent=&f->sent;f->link.num_words=3;f->link.cdsz=3;f->link.lasz=8;
 f->link.chosen_disjuncts=calloc(3,sizeof(Disjunct *));f->link.link_array=calloc(8,sizeof(Link));return f;
}
EX_API(extractor_t *,lg_ex_fixture_pex,(ex_fixture *f)) {return f->p;}
EX_API(int,lg_ex_fixture_overflow,(ex_fixture *f)) {return set_overflowed(f->p);}
EX_API(int,lg_ex_fixture_run,(ex_fixture *f,int index,unsigned int seed)) {
 f->p->failed=false;f->sent.lisp_extraction_error=false;f->p->rand_state=f->sent.rand_state=seed;
 f->link.num_links=0;f->link.lifo.index=index;memset(f->link.chosen_disjuncts,0,3*sizeof(Disjunct *));
 extract_links(f->p,&f->link);return f->p->failed?-1:(int)f->link.num_links;
}
EX_API(int,lg_ex_fixture_choice,(ex_fixture *f)) {
 Disjunct *d=f->link.chosen_disjuncts[1];return d?(int)(d-f->d):-1;
}
EX_API(int,lg_ex_fixture_mark,(ex_fixture *f)) {
 bool expected[2]={false},actual[2]={false};mark_used_disjuncts_c(f->p,expected);mark_used_disjuncts(f->p,actual);
 return !f->p->failed && !memcmp(expected,actual,sizeof(expected)) && actual[0] && actual[1];
}
EX_API(void,lg_ex_fixture_free,(ex_fixture *f)) {
 free_extractor(f->p);free(f->link.chosen_disjuncts);free(f->link.link_array);free(f->sent.word);free(f);
}
#undef EX_API
#undef EX_API

link_public_api(void) lg_set_extraction_storage(int on,lg_ex_export_fn fn);
void lg_set_extraction_storage(int on,lg_ex_export_fn fn) {native_forest_enabled=!!on;storage_forest_export=fn;}
link_public_api(int) lg_ex_native_storage(extractor_t *p);
int lg_ex_native_storage(extractor_t *p) {return p->native_storage;}
link_public_api(unsigned int) lg_ex_storage_records(extractor_t *p,int choice);
unsigned int lg_ex_storage_records(extractor_t *p,int choice) {return pool_num_elements_issued(choice?p->Parse_choice_pool:p->Pset_bucket_pool);}
