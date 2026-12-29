/*************************************************************************/
/* Copyright (c) 2004                                                    */
/* Daniel Sleator, David Temperley, and John Lafferty                    */
/* Copyright 2008, 2009, 2013, 2014 Linas Vepstas                        */
/* All rights reserved                                                   */
/*                                                                       */
/* Use of the link grammar parsing system is subject to the terms of the */
/* license set forth in the LICENSE file included with this software.    */
/* This license allows free redistribution and use in source and binary  */
/* forms, with or without modification, subject to certain conditions.   */
/*                                                                       */
/*************************************************************************/
#include <limits.h>

#include "api-structures.h"
#include "count.h"
#include "dict-common/dict-common.h"   // For Dictionary_s
#include "disjunct-utils.h"
#include "extract-links.h"
#include "fast-match.h"
#include "linkage/analyze-linkage.h"
#include "linkage/linkage.h"
#include "linkage/sane.h"
#include "parse.h"
#include "post-process/post-process.h"
#include "preparation.h"
#include "prune.h"
#include "native-disjunct-data.h"
#include "native-linkage-data.h"
#include "native-sentence-data.h"
#include "resources.h"
#include "tokenize/word-structures.h"  // For Word_struct

#define D_PARSE 5 /* Debug level for this file. */

static Linkage linkage_array_new(int num_to_alloc)
{
	Linkage lkgs = (Linkage) malloc(num_to_alloc * sizeof(struct Linkage_s));
	memset(lkgs, 0, num_to_alloc * sizeof(struct Linkage_s));
	return lkgs;
}

void linkage_array_free(Linkage lkgs)
{
	free(lkgs);
}

static void find_unused_disjuncts(Sentence sent, extractor_t *pex)
{
	if (!lg_kd_parse_views(sent)) return; /* L-2.15a */
	const size_t disjunct_used_sz =
		sizeof(bool) * sent->wildcard_word_num_disjuncts;
	sent->disjunct_used = malloc(disjunct_used_sz);

	memset(sent->disjunct_used, 0, disjunct_used_sz);

	if (pex != NULL)
		mark_used_disjuncts(pex, sent->disjunct_used);

	if (verbosity_level(+D_PARSE))
	{
		unsigned int num_unused = 0;
		for (unsigned int i = 0; i < sent->wildcard_word_num_disjuncts; i++)
			if (!sent->disjunct_used[i]) num_unused++;
		prt_error("Info: Unused disjuncts %u/%u\n", num_unused,
		          sent->wildcard_word_num_disjuncts);
	}
}

static void setup_linkages(Sentence sent, extractor_t* pex,
                          fast_matcher_t* mchxt,
                          count_context_t* ctxt,
                          Parse_Options opts)
{
	sent->overflowed = build_parse_set(pex, sent, mchxt, ctxt, sent->null_count, opts);
	if(sent->lisp_fast_match_error || sent->lisp_extraction_error) return;
	print_time(opts, "Built parse set");

	if (sent->overflowed && (1 < opts->verbosity) && !IS_GENERATION(sent->dict))
	{
		err_ctxt ec = { sent };
		err_msgc(&ec, lg_Warn, "Count overflow.\n"
			"Considering a random subset of %zu of an unknown and large number of linkages\n",
			opts->linkage_limit);
	}

	if (sent->num_linkages_found == 0)
	{
		sent->num_linkages_alloced = 0;
		sent->num_linkages_post_processed = 0;
		sent->num_valid_linkages = 0;
		sent->lnkages = NULL;
		return;
	}

	sent->num_linkages_alloced =
		MIN(sent->num_linkages_found, (int) opts->linkage_limit);

	/* Now actually malloc the array in which we will process linkages. */
	/* We may have been called before, e.g. this might be a panic parse,
	 * and the linkages array may still be there from last time.
	 * XXX free_linkages() zeros sent->num_linkages_found. */
	if (sent->lnkages) free_linkages(sent);
	sent->lnkages = linkage_array_new(sent->num_linkages_alloced);
}

/**
 *  Print the chosen_disjuncts words.
 *  This is used for debug, e.g. for tracking them in the Wordgraph display.
 */
static void print_chosen_disjuncts_words(const Linkage lkg, bool prt_optword)
{
	size_t i;
	dyn_str *djwbuf = dyn_str_new();

	err_msg(lg_Debug, "Linkage %p (%zu words): ", lkg, lkg->num_words);
	for (i = 0; i < lkg->num_words; i++)
	{
		Disjunct *cdj = lkg->chosen_disjuncts[i];
		const char *djw; /* disjunct word - the chosen word */

		if (NULL == cdj)
		{
			djw = (prt_optword && lkg->sent->word[i].optional) ? "{}" : "[]";
		}
		else if (0 == cdj->is_category)
		{
			if ('\0' == cdj->word_string[0])
				djw = "\\0"; /* null string - something is wrong */
			else
				djw = cdj->word_string;
		}
		else
		{
			if ((NULL == cdj->category))
			{
				djw = "\\0"; /* something is wrong */
			}
			else
			{
				char *cbuf = alloca(32); /* much more space than needed */
				snprintf(cbuf, 32, "Category[0]:%u", cdj->category[0].num);
				djw = cbuf;
			}
		}

		dyn_strcat(djwbuf, djw);
		dyn_strcat(djwbuf, " ");
	}
	err_msg(lg_Debug, "%s\n", djwbuf->str);
	dyn_str_delete(djwbuf);
}

/**
 * Return \c true iff \p sent has an optional word.
 */
static bool optional_word_exists(Sentence sent)
{
	for (WordIdx w = 0; w < sent->length; w++)
		if (sent->word[w].optional) return true;

	return false;
}

#define D_PL 7
/**
 * This fills the linkage array with morphologically-acceptable
 * linkages.
 */
static void process_linkages(Sentence sent, extractor_t* pex,
                             Parse_Options opts)
{
	if (0 == sent->num_linkages_found) return;
	if (0 == sent->num_linkages_alloced) return; /* Avoid a later crash. */

	/* Pick random linkages if we get more than what was asked for. */
	bool pick_randomly = sent->overflowed ||
	    (sent->num_linkages_found > (int) opts->linkage_limit);

	sent->num_valid_linkages = 0;
	size_t N_invalid_morphism = 0;

	int itry = 0;
	size_t in = 0;
	int maxtries;

	/* In the case of overflow, which will happen for some long
	 * sentences, but is particularly common for the amy/ady random
	 * splitters, we want to find as many morpho-acceptable linkages
	 * as possible, but keep the CPU usage down, as these might be
	 * very rare. This is due to a bug/feature in the interaction
	 * between the word-graph and the parser: valid morph linkages
	 * can be one-in-a-thousand.. or worse.  Search for them, but
	 * don't over-do it.
	 * Note: This problem has recently been alleviated by an
	 * alternatives-compatibility check in the fast matcher - see
	 * alt_connection_possible().
	 */
#define MAX_TRIES 250000

	if (pick_randomly)
	{
		/* Try picking many more linkages, but not more than possible. */
		maxtries = MIN((int) sent->num_linkages_alloced + MAX_TRIES,
		               sent->num_linkages_found);
	}
	else
	{
		maxtries = sent->num_linkages_alloced;
	}

	bool need_sane_morphism = !IS_GENERATION(sent->dict) ||
	                          optional_word_exists(sent);
	bool need_init = true;
	for (itry=0; itry<maxtries; itry++)
	{
		Linkage lkg = &sent->lnkages[in];
		Linkage_info * lifo = &lkg->lifo;

		/* Negative values tell extract-links to pick randomly; for
		 * reproducible-rand, the actual value is the rand seed. */
		lifo->index = pick_randomly ? -(itry+1) : itry;

		if (need_init)
		{
			partial_init_linkage(sent, lkg, sent->length);
			need_init = false;
		}
		/* L-2.14t (linkgram): Lisp makes the linkage from the native
		 * records when it can (src/native-linkage.lisp). */
		int native = lg_lk_process(sent, pex, lkg, opts);
		if (native < 0)
		{
			sent->lisp_extraction_error = true;
			free_linkage(lkg);sent->num_linkages_alloced=in;sent->num_valid_linkages=0;return;
		}
		if (native == 0)
		{
			N_invalid_morphism++;
			lkg->num_links = 0;
			lkg->num_words = sent->length;
			memset(lkg->chosen_disjuncts, 0, sent->length * sizeof(Disjunct *));
			continue;
		}
		if (native == 1)
		{
			need_init = true;
			in++;
			if (in >= sent->num_linkages_alloced) break;
			continue;
		}
		if (!lg_kd_parse_views(sent)) sent->lisp_extraction_error = true; /* L-2.15a */
		else extract_links(pex, lkg);
		if(sent->lisp_extraction_error) {
			free_linkage(lkg);sent->num_linkages_alloced=in;sent->num_valid_linkages=0;return;
		}

		compute_link_names(lkg, sent->string_set);

		if (verbosity_level(+D_PL))
		{
			err_msg(lg_Debug, "chosen_disjuncts before:\n\\");
			print_chosen_disjuncts_words(lkg, /*prt_opt*/true);
		}

		if (need_sane_morphism)
		{
			if (sane_linkage_morphism(sent, lkg, opts))
			{
				remove_empty_words(lkg);

				if (verbosity_level(+D_PL))
				{
					err_msg(lg_Debug, "chosen_disjuncts after:\n\\");
					print_chosen_disjuncts_words(lkg, /*prt_opt*/false);
				}
			}
			else
			{
				N_invalid_morphism++;
				lkg->num_links = 0;
				lkg->num_words = sent->length;
				// memset(lkg->link_array, 0, lkg->lasz * sizeof(Link));
				memset(lkg->chosen_disjuncts, 0, sent->length * sizeof(Disjunct *));

				continue;
			}
		}

		if (IS_GENERATION(sent->dict))
			compute_generated_words(sent, lkg);

		if(!lg_lk_adopt(lkg)){free_linkage(lkg);sent->num_linkages_alloced=in;sent->num_valid_linkages=0;return;}
		need_init = true;
		in++;
		if (in >= sent->num_linkages_alloced) break;
	}

	/* The last one was alloced, but never actually used. Free it. */
	if (!need_init) free_linkage(&sent->lnkages[in]);

	sent->num_valid_linkages = in;

	/* The remainder of the array is garbage; we never filled it in.
	 * So just pretend that it's shorter than it is */
	sent->num_linkages_alloced = sent->num_valid_linkages;

	if (verbosity >= D_USER_INFO)
	{
		lgdebug(0, "Info: sane_morphism(): %zu of %d linkages had "
		        "invalid morphology construction\n", N_invalid_morphism,
		        itry + (itry != maxtries));
	}
}

/**
 * Linkage-equivalent predicate. Return zero if they are equivalent,
 * else return +1 or -1. This does provide a stable sort; inequivalent
 * linkages are always sorted the same way.
 *
 * This assumes that the more basic inequivalence compares have already
 * been done. This only disambiguates the final little bit of
 * nearly-identical linkages.
 */
static int linkage_equiv_p(Linkage lpv, Linkage lnx)
{
	lg_lk_views(lpv); lg_lk_views(lnx); /* L-2.15e: C reads the linkages */
	// Compare link endpoints
	for (uint32_t li=0; li<lpv->num_links; li++)
	{
		Link * plk = &lpv->link_array[li];
		Link * nlk = &lnx->link_array[li];

		// Compare word-endpoints first. Most differences are likely
		// to be noticeable here. This is an inexpensive check.
		int lwd = plk->lw - nlk->lw;
		if (lwd) return lwd;

		int rwd = plk->rw - nlk->rw;
		if (rwd) return rwd;
	}

	// Compare link names. This is slightly more expensive than the
	// check above, so we defer this check.
	for (uint32_t li=0; li<lpv->num_links; li++)
	{
		Link * plk = &lpv->link_array[li];
		Link * nlk = &lnx->link_array[li];

		// Note (see intersect_strings()):
		// link_name is not always in the same string set, so inequality
		// test cannot be done here.
		if (plk->link_name == nlk->link_name) continue;
		int lncmp = strcmp(plk->link_name, nlk->link_name);
		if (lncmp) return lncmp;
	}

	// Compare words. The chosen_disjuncts->word_string is the
	// dictionary word. It can happen that two different dictionary
	// words can have the same disjunct, and thus result in the same
	// linkage. For backwards compat, we will report these as being
	// different, as printing will reveal the differences in words.
	for (uint32_t wi=0; wi<lpv->num_words; wi++)
	{
		Disjunct * pdj = lpv->chosen_disjuncts[wi];
		Disjunct * ndj = lnx->chosen_disjuncts[wi];

		// Parses with non-zero null count will have null words,
		// i.e. word without chosen_disjuncts. Avoid a null-pointer
		// deref in this case.
		if (NULL == pdj)
		{
			// If one is null, both should be null. (I think this
			// will always be true, but I'm not sure.)
			if (NULL == ndj) continue;
			return 1;
		}

		// Note (see build_word_expressions()):
		// word_string is not always in the same string set, so inequality
		// test cannot be done here.
		if (pdj->word_string == ndj->word_string) continue;
		int wscmp = strcmp(pdj->word_string, ndj->word_string);
		if (wscmp) return wscmp;
	}

	// Compare connector types at the link endpoints. If we are here,
	// then the link endpoints landed on the same words, and the link
	// names were the same. The connector types might still differ,
	// due to intersection. The multi-connector flag might differ.
	// However, neither of these are likely. It is plausible to skip
	// this check entirely, it's mostly a CPU-time-waster that will
	// never find any differences for the almost any situation.
	for (uint32_t li=0; li<lpv->num_links; li++)
	{
		Link * plk = &lpv->link_array[li];
		Link * nlk = &lnx->link_array[li];

		if (plk->lc != nlk->lc)
		{
			if (plk->lc->desc != nlk->lc->desc)
				return strcmp(connector_string(plk->lc), connector_string(nlk->lc));

			int md = plk->lc->multi - nlk->lc->multi;
			if (md) return md;
		}
		if (plk->rc != nlk->rc)
		{
			if (plk->rc->desc != nlk->rc->desc)
				return strcmp(connector_string(plk->rc), connector_string(nlk->rc));

			int md = plk->rc->multi - nlk->rc->multi;
			if (md) return md;
		}
	}

#if DOUBLE_CHECK
	// We also expect the chosen disjuncts to be identical. But after
	// the above checks, it should be impossible that they differ.
	for (uint32_t wi=0; wi<lpv->num_words; wi++)
	{
		if (lpv->chosen_disjuncts[wi] != lnx->chosen_disjuncts[wi])
			return strcmp(
				linkage_get_disjunct_str(lpv, wi),
				linkage_get_disjunct_str(lnx, wi));
	}
#endif

	// Since the above performed a stable compare, we can safely mark
	// the second linkage as a duplicate of the first.
	lnx->dupe = true;
	return 0;
}

/**
 * VDAL == Compare by Violations, Disjunct, Link length.
 */
int VDAL_compare_linkages_c(Linkage l1, Linkage l2)
{
	Linkage_info * p1 = &l1->lifo;
	Linkage_info * p2 = &l2->lifo;

	if (p1->N_violations != p2->N_violations)
		return (p1->N_violations - p2->N_violations);

	if (p1->unused_word_cost != p2->unused_word_cost)
		return (p1->unused_word_cost - p2->unused_word_cost);

	float diff = p1->disjunct_cost - p2->disjunct_cost;

#define COST_EPSILON 1.0e-6
	if (COST_EPSILON < diff) return 1;
	if (diff < -COST_EPSILON) return -1;

	if (p1->link_cost != p2->link_cost)
		return (p1->link_cost - p2->link_cost);

	if (l1->num_words != l2->num_words)
		return l1->num_words - l2->num_words;

	// Don't bother sorting bad linkages any further.
	if (0 < p1->N_violations) return 0;

	return linkage_equiv_p(l1, l2);
}

/**
 * Remove duplicate linkages in the link array. Duplicates can appear
 * if the number of parses overflowed, or if the number of parses is
 * larger than the linkage array. In this case, random linkages will
 * be selected, and, by random chance, duplicate linkages can be
 * selected. When the alloc array is slightly less than the number of
 * linkages found, then as many as half(!) of the linkages can be
 * duplicates.
 *
 * This assumes that the duplicates have already been detected and
 * marked by setting `linkage->dupe=true` during linkage sorting.
 */
static void deduplicate_linkages(Sentence sent, int linkage_limit)
{
	int linkage_dedup = -1;
	const char *test_linkage_dedup = test_enabled("linkage-dedup");
	/* Never dedup: linkage-dedup:0; Always dedup: linkage-dedup:1 . */

	if (test_linkage_dedup != NULL)
	{
		if ((test_linkage_dedup[0] != ':') || (test_linkage_dedup[1] == '\0'))
			linkage_dedup = 1; /* just linkage-dedup w/o value defaults to 1 */
		else
			linkage_dedup = atoi(test_linkage_dedup + 1);
	}

	/* No need for deduplication, if random selection wasn't done. */
	if ((linkage_dedup == 0) || ((linkage_dedup < 0) &&
	    !sent->overflowed && (sent->num_linkages_found <= linkage_limit)))
		return;

	// Deduplicate the valid linkages only; it's not worth wasting
	// CPU time on the rest.  Sorting guarantees that the valid
	// linkages come first.
	uint32_t nl = sent->num_valid_linkages;
	if (2 > nl) return;

	// Sweep away duplicates
	uint32_t tgt = 0;
	uint32_t blkstart = 0;
	uint32_t blklen = 1; // Initial block, already skipped
	uint32_t num_dupes = 0;
	for (uint32_t i=1; i<nl; i++)
	{
		Linkage lnx = &sent->lnkages[i];
		if (false == lnx->dupe) { blklen++; continue; }
		free_linkage(lnx);
		num_dupes ++;

		// If there's a block of good linkages to copy, then copy.
		if (0 < blklen)
		{
			// Skip initial block; it is already in place.
			if (0 < tgt)
			{
				Linkage ltgt = &sent->lnkages[tgt];
				Linkage lsrc = &sent->lnkages[blkstart];
				memmove(ltgt, lsrc, blklen * sizeof(struct Linkage_s));
			}
			tgt += blklen;
			blklen = 0;
		}

		// The next good linkage comes after this bad one.
		blkstart = i+1;
	}

	// Copy the final block. This will copy the rest of the valid
	// linkages, as well as the bad ones. (We need to copy the bad
	// ones, because users can still examine them with the UI.)
	if (0 < tgt)
	{
		Linkage ltgt = &sent->lnkages[tgt];
		Linkage lsrc = &sent->lnkages[blkstart];
		blklen += sent->num_linkages_alloced - sent->num_valid_linkages;
		memmove(ltgt, lsrc, blklen * sizeof(struct Linkage_s));
	}

	assert(num_dupes < sent->num_valid_linkages, "Too many duplicates found!");

	// Adjust the totals.
	sent->num_linkages_alloced -= num_dupes;
	sent->num_valid_linkages -= num_dupes;
	sent->num_linkages_post_processed -= num_dupes;
}

static void sort_linkages_c(Sentence sent, Parse_Options opts)
{
	if (0 == sent->num_linkages_found) return;

	/* It they're randomized, don't bother sorting */
	if (0 != sent->rand_state && sent->dict->shuffle_linkages) return;

	/* Initialize all linkages as unique */
	for (uint32_t i=0; i<sent->num_linkages_alloced; i++)
		sent->lnkages[i].dupe = false;

	/* Sorting will also mark some of them as being duplicates */
	lg_qsort((void *)sent->lnkages, sent->num_linkages_alloced,
	      sizeof(struct Linkage_s),
	      (int (*)(const void *, const void *))opts->cost_model.compare_fn);

	/* Remove the duplicates. */
	deduplicate_linkages(sent, opts->linkage_limit);
	print_time(opts, "Sorted all linkages");
}

/* Lisp supplies the ranking policy; qsort and block moves remain storage. */
typedef int (*lg_pp_compare_fn)(Linkage,Linkage);
typedef int (*lg_pp_sort_fn)(Sentence,Parse_Options);
static lg_pp_compare_fn lisp_pp_compare;
static lg_pp_sort_fn lisp_pp_sort;
int VDAL_compare_linkages(Linkage a,Linkage b) {
 if((!lisp_pp_compare || lg_pp_verifying()) && !(lg_lk_reader(a) && lg_lk_views(b)))return 0; /* L-2.15a, L-2.15e */
 if(!lisp_pp_compare)return VDAL_compare_linkages_c(a,b);
 if(a->sent->lisp_post_process_error)return 0;
 bool before=b->dupe,expected=before;int c=0;
 if(lg_pp_verifying()) {c=VDAL_compare_linkages_c(a,b);expected=b->dupe;b->dupe=before;}
 lg_pp_note(8);int r=lisp_pp_compare(a,b);
 if(lg_pp_verifying() && !a->sent->lisp_post_process_error) {
  if(((r>0)-(r<0))!=((c>0)-(c<0)) || b->dupe!=expected) {
   lg_pp_note(5);a->sent->lisp_post_process_error=true;prt_error("Lisp linkage comparison differs from C\n");
  } else lg_pp_note(9);
 }
 return r;
}
static void sort_linkages(Sentence s,Parse_Options o) {
 if(!lg_so_sentence_action(s,2))return;
 if(!lisp_pp_sort && !lg_lk_reader_all(s))return; /* L-2.15a, L-2.15e */
 if(!lisp_pp_sort) {lg_pp_note(18);sort_linkages_c(s,o);if(!lg_so_sentence_action(s,2))return;for(size_t i=0;i<s->num_linkages_alloced;i++)lg_lk_action(&s->lnkages[i],3);if(s->num_linkages_alloced)lg_lk_action(&s->lnkages[0],4);return;}
 lg_pp_note(10);if(lisp_pp_sort(s,o)<0)s->lisp_post_process_error=true;
}
link_public_api(void) lg_set_pp_rank(lg_pp_compare_fn,lg_pp_sort_fn);
void lg_set_pp_rank(lg_pp_compare_fn c,lg_pp_sort_fn s) {lisp_pp_compare=c;lisp_pp_sort=s;}
link_public_api(void) lg_pp_qsort(Sentence,Parse_Options);
void lg_pp_qsort(Sentence s,Parse_Options o) {
 if(lg_pp_verifying() && !lg_lk_reader_all(s))return; /* L-2.15a, L-2.15e */
 struct Linkage_s *expected=NULL;size_t n=s->num_linkages_alloced;
 if(lg_pp_verifying()) {expected=malloc(n*sizeof(*expected));memcpy(expected,s->lnkages,n*sizeof(*expected));
  lg_qsort(expected,n,sizeof(*expected),(int(*)(const void *,const void *))VDAL_compare_linkages_c);}
 lg_qsort(s->lnkages,n,sizeof(*s->lnkages),(int(*)(const void *,const void *))o->cost_model.compare_fn);
 if(expected) {
  bool same=!s->lisp_post_process_error;
  for(size_t i=0;i<n && same;i++) {Linkage a=&s->lnkages[i],b=&expected[i];
   same=a->link_array==b->link_array && a->chosen_disjuncts==b->chosen_disjuncts &&
        a->lifo.index==b->lifo.index && a->dupe==b->dupe && a->num_links==b->num_links && a->num_words==b->num_words;
  }
  if(same)lg_pp_note(11);else {lg_pp_note(5);s->lisp_post_process_error=true;prt_error("Lisp linkage ordering differs from C\n");}
  free(expected);
 }
}
link_public_api(int) lg_pp_dedup_mode(void);
int lg_pp_dedup_mode(void) {
 const char *p=test_enabled("linkage-dedup");if(!p)return -1;
 return p[0]!=':' || !p[1]?1:atoi(p+1);
}
static void notify_no_complete_linkages(unsigned int null_count,
                                        unsigned int max_null_count)
{
		if ((0 == null_count) && (0 < max_null_count) && verbosity > 0)
			prt_error("No complete linkages found.\n");
}

/**
 * classic_parse() -- parse the given sentence.
 * Perform parsing, using the original link-grammar parsing algorithm
 * given in the original link-grammar papers.
 *
 * Do the parse with the minimum number of null-links within the range
 * specified by opts->min_null_count and opts->max_null_count.
 *
 * To that end, call do_parse() with an increasing null_count, from
 * opts->min_null_count up to (including) opts->max_null_count, until a
 * parse is found.
 *
 * To increase the parsing speed, before invoking do_parse(), invoke
 * pp_and_power_prune() to remove connectors which have no possibility to
 * connect. Since power_prune() includes a significant optimization if it
 * assumes that the linkage has no more than a specific number of null
 * links (aka null_count), call it with the current number of null_count
 * for which do_count() is invoked.
 *
 * In order to be able to so repeat the pruning step, we need to keep
 * the original disjunct/connectors in order to prune them again.
 * This is done only when needed, i.e. when we are invoked with
 * min_null_count != max_null_count (a typical case is that they are
 * both 0).
 *
 * So in case this optimization has been done and a parse (e.g.
 * a parse when null_count==0) is not found, we are left with sentence
 * disjuncts which are not appropriate to continue do_parse() tries with
 * a greater null_count. To solve that, we need to restore the original
 * disjuncts of the sentence and call pp_and_power_prune() once again.
 */
void classic_parse(Sentence sent, Parse_Options opts)
{
	fast_matcher_t * mchxt = NULL;
	count_context_t * ctxt = NULL;
	Tracon_sharing *ts_parsing = NULL;
	void *saved_memblock = NULL;
	int current_prune_level = -1; /* -1: No pruning has been done yet. */
	int needed_prune_level = opts->min_null_count;
	bool more_pruning_possible = false;

	unsigned int max_null_count = opts->max_null_count;
	max_null_count = (unsigned int)MIN(max_null_count, sent->length);
	bool one_step_parse = (unsigned int)opts->min_null_count != max_null_count;
	int max_prune_level = (int)max_null_count;
	bool optimize_pruning = true; /* Perform pruning null count optimization. */

	unsigned int *ncu[2];
	ncu[0] = alloca(sent->length * sizeof(*ncu[0]));
	ncu[1] = alloca(sent->length * sizeof(*ncu[1]));

	/* Null-count optimization not implemented for islands_ok==true. */
	if (opts->islands_ok)
		optimize_pruning = false;

	/* Pruning per null-count and one-step-parse are costly for sentences
	 * whose parsing takes tens of milliseconds or so. Disable them for
	 * short-enough sentences. */
	if (sent->length < sent->min_len_multi_pruning)
		optimize_pruning = false;

	if (!optimize_pruning)
	{
		/* Turn-off null-count optimization. */
		if (opts->min_null_count == 0)
			max_prune_level = 0;
		else
		{
			needed_prune_level = MAX_SENTENCE;
			one_step_parse = false;
		}
	}

	/* Build lists of disjuncts.  L-2.14q (linkgram): Lisp builds and packs
	 * them when it can (src/native-disjuncts.lisp); C then only makes room
	 * for them, and lg_kd_adopt() has Lisp write them. */
	Tracon_sharing *ts_pruning;
	unsigned int native_counts[2] = {0, 0};
	int native = lg_kd_native_build(sent, opts, native_counts);
	if (native < 0)
	{
		sent->lisp_power_prune_error = true;
		return; /* Nothing to free yet. */
	}
	if (native > 0)
	{
		if (resources_exhausted(opts->resources)) return; /* Nothing to free yet. */
		ts_pruning = pack_sentence_for_pruning_native(sent, native_counts[0], native_counts[1]);
	}
	else
	{
		prepare_to_parse(sent, opts);
		if (resources_exhausted(opts->resources)) return; /* Nothing to free yet. */

		ts_pruning = pack_sentence_for_pruning(sent);
		free_sentence_disjuncts(sent, /*category_too*/false);
	}
	if(!lg_kd_adopt(sent,ts_pruning)) goto parse_end_cleanup;

	if (one_step_parse)
	{
		/* Save the disjuncts for possible parse w/ an increased null count. */
		saved_memblock = save_disjuncts(sent, ts_pruning);
	}

	print_time(opts, "Encoded for pruning%s%s",
	           (NULL == ts_pruning->tracon_list) ? " (skipped)" : "",
	           (one_step_parse) ? " (one-step)" : "");

	for (unsigned int nl = opts->min_null_count; nl <= max_null_count; nl++)
	{
		sent->null_count = nl;

		/* We may be here again for parsing with a higher null_count since
		 * num_valid_linkages of the previous parse was 0 because all the
		 * linkages had P.P. violations. Ensure that in case of a timeout we
		 * will not end up with the previous num_linkages_found. */
		sent->num_linkages_found = 0;
		sent->overflowed = false;
		sent->num_valid_linkages = 0;
		sent->num_linkages_post_processed = 0;

		if (needed_prune_level > current_prune_level)
		{
			current_prune_level = needed_prune_level;
			if (needed_prune_level < max_prune_level)
				needed_prune_level++;
			else
				needed_prune_level = MAX_SENTENCE;

			if (more_pruning_possible)
				restore_disjuncts(sent, saved_memblock, ts_pruning);

			more_pruning_possible =
				one_step_parse && (current_prune_level != MAX_SENTENCE);

			if(sent->lisp_power_prune_error)goto parse_end_cleanup;
			unsigned int expected_null_count =
				pp_and_power_prune(sent, ts_pruning, current_prune_level, opts,
				                   ncu);
			if (expected_null_count == UINT_MAX) {
				sent->lisp_power_prune_error = true;
				goto parse_end_cleanup;
			}
			if (lg_power_test_mode()) goto parse_end_cleanup;
			if (expected_null_count > nl)
			{
				if (opts->verbosity >= D_USER_TIMES)
				{
					prt_error("#### Skip parsing (w/%u ", nl);
					if (expected_null_count-1 > nl)
						prt_error("to %u nulls)\n", expected_null_count-1);
					else
						prt_error("null%s)\n", (nl != 1) ? "s" : "");
				}
				notify_no_complete_linkages(nl, max_null_count);
				nl = expected_null_count-1;
				/* To get a result, parse w/null count which is at most one less
				 * than the number of tokens (w/all nulls there is no linkage). */
				if (nl == sent->length-1) nl--;
				continue;
			}
		}

		if (NULL != ts_pruning)
		{
			free_tracon_sharing(ts_parsing);
			/* L-2.14r (linkgram): Lisp packs them when it can, from its
			 * pruned records; C then only makes room for them. */
			/* disjuncts, connectors, and the next tracon id in each
			 * direction, which sizes the counter's tables */
			unsigned int parse_counts[4] = {0, 0, 0, 0};
			int native_parse = lg_kd_native_parse_pack(sent, ts_pruning, parse_counts);
			if (native_parse < 0)
			{
				ts_parsing = NULL; /* freed above */
				sent->lisp_power_prune_error = true;
				goto parse_end_cleanup;
			}
			/* L-2.14v: C packs from its copies of the pruned records; Lisp
			 * makes them first when it has not (operation 6). */
			if (native_parse == 0 && !lg_kd_action(sent, ts_pruning, 6))
			{
				ts_parsing = NULL;
				sent->lisp_power_prune_error = true;
				goto parse_end_cleanup;
			}
			ts_parsing = (native_parse > 0)
				? pack_sentence_for_parsing_native(sent, parse_counts)
				: pack_sentence_for_parsing(sent);
			print_time(opts, "Encoded for parsing");

			if (!more_pruning_possible)
			{
				/* At this point no further pruning will be done. Free the
				 * pruning tracon stuff here instead of at the end. */
				free_tracon_memblock(ts_pruning);
				ts_pruning = NULL;
				if (NULL != saved_memblock)
					free_saved_memblock(saved_memblock);
			}

			/* Lisp gives a block it packed its connectors' origins itself. */
			if (native_parse == 0) gword_record_in_connector(sent);
			if(!lg_kd_adopt(sent,ts_parsing))goto parse_end_cleanup;

			free_fast_matcher(sent, mchxt);
			mchxt = alloc_fast_matcher(sent, ncu);
			if(sent->lisp_fast_match_error) goto parse_end_cleanup;
			print_time(opts, "Initialized fast matcher");
			if (resources_exhausted(opts->resources)) goto parse_end_cleanup;
		}

		free_linkages(sent);

		free_count_context(ctxt, sent);
		ctxt = alloc_count_context(sent, ts_parsing);

		int counted=do_parse(sent,mchxt,ctxt,opts);
		if(counted<0) {sent->lisp_count_error=true;goto parse_end_cleanup;}
		sent->num_linkages_found=counted;


		print_time(opts, "Counted parses (%d w/%u null%s)",
		           sent->num_linkages_found, sent->null_count,
		           (sent->null_count != 1) ? "s" : "");

		/* In case of a timeout, the linkage is partial and may be
		 * inconsistent. It is also usually different on each run.
		 * So in that case, pretend that the linkage count is 0. */
		if (resources_exhausted(opts->resources))
		{
			sent->num_linkages_found = 0;
			goto parse_end_cleanup;
		}

		if (lg_count_test_mode()) goto parse_end_cleanup;

		if (sent->num_linkages_found > 0)
		{
			extractor_t * pex = extractor_new(sent);
			setup_linkages(sent, pex, mchxt, ctxt, opts);
			if(sent->lisp_fast_match_error || sent->lisp_extraction_error) {free_extractor(pex);goto parse_end_cleanup;}
			process_linkages(sent, pex, opts);
			if(sent->lisp_extraction_error) {free_extractor(pex);goto parse_end_cleanup;}
			if (IS_GENERATION(sent->dict)) {
			    find_unused_disjuncts(sent, pex);
			    if(sent->lisp_extraction_error) {free_extractor(pex);goto parse_end_cleanup;}
			}
#ifdef PC_DISPLAY
			display_parse_choice(pex);
#endif
			free_extractor(pex);

			post_process_lkgs(sent, opts);
			if(sent->lisp_post_process_error)goto parse_end_cleanup;
			if (resources_exhausted(opts->resources))
			{
				sent->num_linkages_found = 0;
				sent->num_valid_linkages = 0;
				sent->num_linkages_post_processed = 0;
				goto parse_end_cleanup;
			}

			if (sent->num_valid_linkages > 0) break;

			if (verbosity >= D_USER_INFO)
			{
				/* FIXME:
				 * 1. Issue this message if verbosity != 0.
				 * 2. Don't continue parsing with higher null counts. */
				if ((sent->num_linkages_post_processed > 0) &&
				    (sent->num_linkages_post_processed == sent->num_linkages_alloced) &&
				    ((int)opts->linkage_limit < sent->num_linkages_found) &&
				    !IS_GENERATION(sent->dict))
					prt_error("Info: All examined linkages (%zu) had P.P. violations.\n"
					          "Consider increasing the linkage limit.\n"
					          "At the command line, use !limit\n",
					          sent->num_linkages_post_processed);
			}
		}

		notify_no_complete_linkages(nl, max_null_count);
	}
	if ((sent->num_linkages_found == 0) && IS_GENERATION(sent->dict))
		find_unused_disjuncts(sent, NULL);

	sort_linkages(sent, opts);

parse_end_cleanup:
	if (NULL != ts_pruning)
	{
		free_categories(sent);
		free_tracon_memblock(ts_pruning);
		free_saved_memblock(saved_memblock);
	}
	free_tracon_sharing(ts_parsing);
	free_count_context(ctxt, sent);
	free_fast_matcher(sent, mchxt);
}

/* L-2.14w (linkgram): the steps of classic_parse(), which
 * src/parse-loop.lisp runs in Lisp.  Each does one statement or block of
 * classic_parse(); the order, the null counts, the pruning levels and the
 * cleanup are decided in Lisp.  classic_parse() stays as the oracle. */
#define CP_API(ret,name,args) link_public_api(ret) name args; ret name args
CP_API(long,lg_cp_get,(Sentence s,Parse_Options o,int f)) {
 switch(f){
 case 0:return s->length; case 1:return o->min_null_count; case 2:return o->max_null_count;
 case 3:return o->islands_ok; case 4:return s->min_len_multi_pruning;
 case 5:return s->lisp_power_prune_error; case 6:return s->lisp_fast_match_error;
 case 7:return s->lisp_extraction_error; case 8:return s->lisp_post_process_error;
 case 9:return s->num_linkages_found; case 10:return s->num_valid_linkages;
 case 11:return s->num_linkages_post_processed; case 12:return s->num_linkages_alloced;
 case 13:return IS_GENERATION(s->dict); case 14:return resources_exhausted(o->resources);
 case 15:return lg_power_test_mode(); case 16:return lg_count_test_mode();
 case 17:return o->verbosity; case 18:return (long)o->linkage_limit;
 case 19:return s->overflowed; default:abort();}
}
CP_API(void,lg_cp_set,(Sentence s,int f,long v)) {
 switch(f){
 case 0:s->null_count=v;break; case 1:s->num_linkages_found=v;break; case 2:s->overflowed=v;break;
 case 3:s->num_valid_linkages=v;break; case 4:s->num_linkages_post_processed=v;break;
 case 5:s->lisp_power_prune_error=v;break; case 6:s->lisp_count_error=v;break;
 case 7:s->num_linkages_alloced=v;break; case 8:s->lisp_extraction_error=v;break; default:abort();}
}
/* Build lists of disjuncts: 0, or -1 when classic_parse() returns at once. */
CP_API(Tracon_sharing *,lg_cp_build,(Sentence sent,Parse_Options opts,int *status)) {
 Tracon_sharing *ts_pruning;
 unsigned int native_counts[2] = {0, 0};
 *status = 0;
 int native = lg_kd_native_build(sent, opts, native_counts);
 if (native < 0) {sent->lisp_power_prune_error = true; *status = -1; return NULL;}
 if (native > 0) {
  if (resources_exhausted(opts->resources)) {*status = -1; return NULL;}
  ts_pruning = pack_sentence_for_pruning_native(sent, native_counts[0], native_counts[1]);
 } else {
  prepare_to_parse(sent, opts);
  if (resources_exhausted(opts->resources)) {*status = -1; return NULL;}
  ts_pruning = pack_sentence_for_pruning(sent);
  free_sentence_disjuncts(sent, /*category_too*/false);
 }
 return ts_pruning;
}
CP_API(int,lg_cp_adopt,(Sentence s,Tracon_sharing *t)) {return lg_kd_adopt(s,t);}
CP_API(int,lg_cp_has_tracons,(Tracon_sharing *t)) {return NULL != t->tracon_list;}
CP_API(void *,lg_cp_save,(Sentence s,Tracon_sharing *t)) {return save_disjuncts(s,t);}
CP_API(void,lg_cp_restore,(Sentence s,void *saved,Tracon_sharing *t)) {restore_disjuncts(s,saved,t);}
CP_API(void,lg_cp_print_time,(Parse_Options o,const char *text)) {print_time(o,"%s",text);}
CP_API(unsigned int **,lg_cp_ncu_new,(size_t n)) {
 unsigned int **ncu=malloc(2*sizeof(*ncu));ncu[0]=malloc((n?n:1)*sizeof(**ncu));ncu[1]=malloc((n?n:1)*sizeof(**ncu));return ncu;
}
CP_API(void,lg_cp_ncu_free,(unsigned int **ncu)) {if(ncu){free(ncu[0]);free(ncu[1]);free(ncu);}}
CP_API(long,lg_cp_prune,(Sentence s,Tracon_sharing *t,int level,Parse_Options o,unsigned int **ncu)) {
 unsigned int r=pp_and_power_prune(s,t,level,o,ncu);return r==UINT_MAX?-1:(long)r;
}
CP_API(void,lg_cp_skip_message,(Parse_Options o,unsigned int nl,unsigned int expected)) {
 if (o->verbosity >= D_USER_TIMES) {
  prt_error("#### Skip parsing (w/%u ", nl);
  if (expected-1 > nl) prt_error("to %u nulls)\n", expected-1);
  else prt_error("null%s)\n", (nl != 1) ? "s" : "");
 }
}
CP_API(void,lg_cp_notify,(unsigned int nl,unsigned int max)) {notify_no_complete_linkages(nl,max);}
/* Pack for parsing: Lisp when it can, else C from its copies (operation 6
 * first).  *NATIVE: what lg_kd_native_parse_pack() said; NULL on error. */
CP_API(Tracon_sharing *,lg_cp_pack_parse,(Sentence s,Tracon_sharing *ts_pruning,Parse_Options o,int *native)) {
 unsigned int parse_counts[4] = {0, 0, 0, 0};
 int native_parse = lg_kd_native_parse_pack(s, ts_pruning, parse_counts);
 *native = native_parse;
 if (native_parse < 0) return NULL;
 if (native_parse == 0 && !lg_kd_action(s, ts_pruning, 6)) {*native = -1; return NULL;}
 Tracon_sharing *t = (native_parse > 0)
  ? pack_sentence_for_parsing_native(s, parse_counts)
  : pack_sentence_for_parsing(s);
 print_time(o, "Encoded for parsing");
 return t;
}
CP_API(void,lg_cp_free_tracon_sharing,(Tracon_sharing *t)) {free_tracon_sharing(t);}
CP_API(void,lg_cp_free_pruning,(Tracon_sharing *t)) {free_tracon_memblock(t);}
CP_API(void,lg_cp_free_saved,(void *saved)) {free_saved_memblock(saved);}
CP_API(void,lg_cp_gword_record,(Sentence s)) {gword_record_in_connector(s);}
CP_API(fast_matcher_t *,lg_cp_matcher,(Sentence s,fast_matcher_t *old,unsigned int **ncu)) {
 free_fast_matcher(s,old);return alloc_fast_matcher(s,ncu);
}
CP_API(count_context_t *,lg_cp_count_context,(Sentence s,count_context_t *old,Tracon_sharing *t)) {
 free_count_context(old,s);return alloc_count_context(s,t);
}
CP_API(int,lg_cp_do_parse,(Sentence s,fast_matcher_t *m,count_context_t *c,Parse_Options o)) {return do_parse(s,m,c,o);}
CP_API(void,lg_cp_free_linkages,(Sentence s)) {free_linkages(s);}
/* The linkages of a count: 0, or -1 when classic_parse() goes to cleanup. */
CP_API(int,lg_cp_linkages,(Sentence sent,fast_matcher_t *mchxt,count_context_t *ctxt,Parse_Options opts)) {
 extractor_t * pex = extractor_new(sent);
 setup_linkages(sent, pex, mchxt, ctxt, opts);
 if(sent->lisp_fast_match_error || sent->lisp_extraction_error) {free_extractor(pex);return -1;}
 process_linkages(sent, pex, opts);
 if(sent->lisp_extraction_error) {free_extractor(pex);return -1;}
 if (IS_GENERATION(sent->dict)) {
  find_unused_disjuncts(sent, pex);
  if(sent->lisp_extraction_error) {free_extractor(pex);return -1;}
 }
 free_extractor(pex);
 return 0;
}
CP_API(void,lg_cp_post_process,(Sentence s,Parse_Options o)) {post_process_lkgs(s,o);}
CP_API(void,lg_cp_info_message,(Sentence sent,Parse_Options opts)) {
 if (verbosity >= D_USER_INFO)
 {
  if ((sent->num_linkages_post_processed > 0) &&
      (sent->num_linkages_post_processed == sent->num_linkages_alloced) &&
      ((int)opts->linkage_limit < sent->num_linkages_found) &&
      !IS_GENERATION(sent->dict))
   prt_error("Info: All examined linkages (%zu) had P.P. violations.\n"
             "Consider increasing the linkage limit.\n"
             "At the command line, use !limit\n",
             sent->num_linkages_post_processed);
 }
}
CP_API(void,lg_cp_unused,(Sentence s)) {find_unused_disjuncts(s,NULL);}
CP_API(void,lg_cp_sort,(Sentence s,Parse_Options o)) {sort_linkages(s,o);}
/* parse_end_cleanup: */
CP_API(void,lg_cp_cleanup,(Sentence sent,Tracon_sharing *ts_pruning,void *saved_memblock,Tracon_sharing *ts_parsing,count_context_t *ctxt,fast_matcher_t *mchxt)) {
 if (NULL != ts_pruning)
 {
  free_categories(sent);
  free_tracon_memblock(ts_pruning);
  free_saved_memblock(saved_memblock);
 }
 free_tracon_sharing(ts_parsing);
 free_count_context(ctxt, sent);
 free_fast_matcher(sent, mchxt);
}

/* L-2.14z (linkgram): the steps of setup_linkages() and process_linkages(),
 * whose loop src/parse-loop.lisp runs (lisp-linkages): what is left in C
 * makes and frees C's linkage structures, and makes a linkage from C's
 * copies when Lisp cannot (lg_cp_c_linkage). */
CP_API(extractor_t *,lg_cp_extractor_new,(Sentence s)) {return extractor_new(s);}
CP_API(void,lg_cp_free_extractor,(extractor_t *p)) {free_extractor(p);}
CP_API(int,lg_cp_build_parse_set,(extractor_t *pex,Sentence s,fast_matcher_t *m,count_context_t *c,Parse_Options o)) {
 return build_parse_set(pex, s, m, c, s->null_count, o);
}
CP_API(void,lg_cp_overflow_warning,(Sentence sent,Parse_Options opts)) {
 err_ctxt ec = { sent };
 err_msgc(&ec, lg_Warn, "Count overflow.\n"
  "Considering a random subset of %zu of an unknown and large number of linkages\n",
  opts->linkage_limit);
}
/* setup_linkages() without linkages. */
CP_API(void,lg_cp_no_linkages,(Sentence sent)) {
 sent->num_linkages_alloced = 0;
 sent->num_linkages_post_processed = 0;
 sent->num_valid_linkages = 0;
 sent->lnkages = NULL;
}
/* setup_linkages(): the array of N linkages. */
CP_API(void,lg_cp_linkage_array,(Sentence sent,int n)) {
 sent->num_linkages_alloced = n;
 if (sent->lnkages) free_linkages(sent);
 sent->lnkages = linkage_array_new(sent->num_linkages_alloced);
}
CP_API(Linkage,lg_cp_linkage,(Sentence s,size_t i)) {return &s->lnkages[i];}
CP_API(void,lg_cp_set_index,(Linkage l,int index)) {l->lifo.index = index;}
CP_API(void,lg_cp_init_linkage,(Sentence s,Linkage l)) {partial_init_linkage(s, l, s->length);}
CP_API(void,lg_cp_free_linkage,(Linkage l)) {free_linkage(l);}
/* A linkage the morphology check rejected, ready for the next try. */
CP_API(void,lg_cp_clear_linkage,(Sentence sent,Linkage lkg)) {
 lkg->num_links = 0;
 lkg->num_words = sent->length;
 memset(lkg->chosen_disjuncts, 0, sent->length * sizeof(Disjunct *));
}
/* One linkage made by C from its copies (process_linkages() after
 * lg_lk_process()): 1 kept, 0 rejected (cleared), -1 an error. */
CP_API(int,lg_cp_c_linkage,(Sentence sent,extractor_t *pex,Linkage lkg,Parse_Options opts)) {
 bool need_sane_morphism = !IS_GENERATION(sent->dict) || optional_word_exists(sent);
 if (!lg_kd_parse_views(sent)) {sent->lisp_extraction_error = true; return -1;} /* L-2.15a */
 extract_links(pex, lkg);
 if (sent->lisp_extraction_error) return -1;
 compute_link_names(lkg, sent->string_set);
 if (verbosity_level(+D_PL))
 {
  err_msg(lg_Debug, "chosen_disjuncts before:\n\\");
  print_chosen_disjuncts_words(lkg, /*prt_opt*/true);
 }
 if (need_sane_morphism)
 {
  if (sane_linkage_morphism(sent, lkg, opts))
  {
   remove_empty_words(lkg);
   if (verbosity_level(+D_PL))
   {
    err_msg(lg_Debug, "chosen_disjuncts after:\n\\");
    print_chosen_disjuncts_words(lkg, /*prt_opt*/false);
   }
  }
  else
  {
   lkg->num_links = 0;
   lkg->num_words = sent->length;
   memset(lkg->chosen_disjuncts, 0, sent->length * sizeof(Disjunct *));
   return 0;
  }
 }
 if (IS_GENERATION(sent->dict))
  compute_generated_words(sent, lkg);
 if (!lg_lk_adopt(lkg)) return -1;
 return 1;
}
CP_API(void,lg_cp_morphism_message,(size_t invalid,int tries)) {
 if (verbosity >= D_USER_INFO)
 {
  lgdebug(0, "Info: sane_morphism(): %zu of %d linkages had "
          "invalid morphology construction\n", invalid, tries);
 }
}
CP_API(void,lg_cp_unused_extracted,(Sentence s,extractor_t *pex)) {find_unused_disjuncts(s,pex);}
