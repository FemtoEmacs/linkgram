/*************************************************************************/
/* Copyright (c) 2004                                                    */
/* Daniel Sleator, David Temperley, and John Lafferty                    */
/* Copyright (c) 2014 Linas Vepstas                                      */
/* All rights reserved                                                   */
/*                                                                       */
/* Use of the link grammar parsing system is subject to the terms of the */
/* license set forth in the LICENSE file included with this software.    */
/* This license allows free redistribution and use in source and binary  */
/* forms, with or without modification, subject to certain conditions.   */
/*                                                                       */
/*************************************************************************/

/* see bottom of file for comments on post processing */

#include <memory.h>
#include <stdint.h>

#include "post-process.h"
#include "native-disjunct-data.h"

#include "api-structures.h"
#include "native-linkage-data.h"
#include "native-sentence-data.h"
#include "connectors.h"
#include "error.h"
#include "linkage/linkage.h"
#include "linkage/score.h"
#include "pp_knowledge.h"
#include "pp_linkset.h"
#include "pp-structures.h"
#include "resources.h"
#include "string-set.h"

/* L-2.12 callbacks. Rule decisions are Lisp's; native fields remain the
 * interface consumed by the constituent builder and the retained oracle. */
typedef int (*lg_pp_domain_fn)(Postprocessor *,Linkage,int);
typedef int (*lg_pp_scan_fn)(Postprocessor *,Linkage);
typedef int (*lg_pp_all_fn)(Sentence,Parse_Options);
typedef int (*lg_pp_names_fn)(Postprocessor *,Linkage);
typedef void (*lg_pp_release_fn)(Postprocessor *);
static lg_pp_domain_fn lisp_pp_domain;
static lg_pp_scan_fn lisp_pp_scan;
static lg_pp_all_fn lisp_pp_all;
static lg_pp_names_fn lisp_pp_names;
static lg_pp_release_fn lisp_pp_release;
static lg_pp_names_fn lisp_pp_export;
static lg_pp_release_fn lisp_pp_clear;
typedef int (*lg_pp_context_fn)(Postprocessor *);
static lg_pp_context_fn lisp_pp_context;
typedef int (*lg_pp_names_export_fn)(Linkage);
typedef void (*lg_pp_names_release_fn)(uint64_t);
static lg_pp_names_export_fn lisp_pp_names_export;
static lg_pp_names_release_fn lisp_pp_names_release;
typedef int (*lg_pp_scalar_fn)(Postprocessor *,int);
static lg_pp_scalar_fn lisp_pp_scalar;
static bool native_pp_storage;
static TLS bool pp_verify;
static TLS uint64_t pp_stats[24];
static void post_process_scan_linkage(Postprocessor *,Linkage);
static void linkage_set_domain_names(Postprocessor *,Linkage);
#define PP_MAX_DOMAINS 128

/**
 * post_process_match -- compare two link-types.
 *
 * string comparison in postprocessing. The first parameter is a
 * post-processing symbol. The second one is a connector name from a
 * link. The upper case parts must match. We imagine that the first
 * arg is padded with an infinite sequence of "#" and that the 2nd one
 * is padded with "*". "#" matches anything, but "*" is just like an
 * ordinary char for matching purposes.
 *
 * For efficiency, the algo is not straightforward:
 * 1. In the first "while", there is no check for (*t != '\0').
 * Instead, this condition is detected by (*s != *t) when the uppercase
 * part of "s" is longer than that of "t".
 * 2. "t" is not checked for uppercase in the loop.
 * Instead, if its uppercase part is longer then that of "s", the check
 * after the loop detects that.
 */

bool post_process_match(const char *s, const char *t)
{
	if (NULL == t) return false;
	if (islower((unsigned char)*t)) t++; /* Skip head-dependent indicator */
	while (is_connector_name_char(*s))
	{
		if (*s != *t) return false;
		s++;
		t++;
	}
	if (is_connector_name_char(*t)) return false;
	while (*t != '\0')
	{
		if (*s == '\0') return true;
		if (*s != *t && *s != '#') return false;
		s++;
		t++;
	}
	while (*s != '\0')
	{
		if (*s != '*' && *s != '#') return false;
		s++;
	}
	return true;
}

/***************** utility routines (not exported) ***********************/

/**
 * Returns false if the string s does not match anything in
 * the array. The array elements are post-processing symbols.
 */
static bool string_in_list(const char * s, const char * a[])
{
	int i;
	for (i=0; a[i] != NULL; i++)
		if (post_process_match(a[i], s)) return true;
	return false;
}

/**
 * Return the name of the domain associated with the provided starting
 * link. Return -1 if link isn't associated with a domain.
 */
static size_t find_domain_name(Postprocessor *pp,const char *link,Linkage l)
{
 int n=pp_start_count(pp->knowledge);
 if(n<0){l->sent->lisp_post_process_error=true;return SIZE_MAX;}
 for(int i=0;i<n;i++) {
  const char *name=pp_start_name(pp->knowledge,i);int domain=pp_start_type(pp->knowledge,i);
  if(!name || domain<0){l->sent->lisp_post_process_error=true;return SIZE_MAX;}
  if(post_process_match(name,link))return (size_t)domain;
 }
 return SIZE_MAX;
}

/** Returns true if domain d1 is contained in domain d2 */
static bool contained_in(const Domain * d1, const Domain * d2,
                        const Linkage sublinkage)
{
	bool *mark = alloca(sublinkage->num_links*sizeof(bool));
	List_o_links * lol;
	memset(mark, 0, sublinkage->num_links*(sizeof(bool)));
	for (lol=d2->lol; lol != NULL; lol = lol->next)
		mark[lol->link] = true;
	for (lol=d1->lol; lol != NULL; lol = lol->next)
		if (!mark[lol->link]) return false;
	return true;
}

/** Returns the predicate "the given link is in the given domain" */
static bool link_in_domain(size_t link, const Domain * d)
{
	List_o_links * lol;
	for (lol = d->lol; lol != NULL; lol = lol->next)
		if (lol->link == link) return true;
	return false;
}

/* #define CHECK_DOMAIN_NESTING */

#if defined(CHECK_DOMAIN_NESTING)
/* Although this is no longer used, I'm leaving the code here for future reference --DS 3/98 */

/* Returns true if the domains actually form a properly nested structure */
static bool check_domain_nesting(Postprocessor *pp, int num_links)
{
	size_t id1, id2;
	Domain * d1, * d2;
	int counts[4];
	char mark[MAX_NUM_LINKS];
	List_o_links * lol;
	int i;
	PP_data *pp_data = &pp->pp_data;

	for (id1 = 0; id1 < pp_data->N_domains; id1++)
	{
		d1 = &pp_data->domain_array[id1];
		for (id2 = id1+1; id2 < pp_data->N_domains; id2++)
		{
			d2 = &pp_data->domain_array[id2];

			memset(mark, 0, num_links);
			for (lol=d2->lol; lol != NULL; lol = lol->next)
				mark[lol->link] = 1;

			for (lol=d1->lol; lol != NULL; lol = lol->next)
				mark[lol->link] += 2;

			counts[0] = counts[1] = counts[2] = counts[3] = 0;
			for (i=0; i<num_links; i++)
			{
				assert(mark[i] < 4, "Miscount of link marks!");
				counts[(size_t)mark[i]]++; /* cast avoids compiler warning */
			}
			if ((counts[1] > 0) && (counts[2] > 0) && (counts[3] > 0))
				return false;
		}
	}
	return true;
}
#endif

/**
 * Free the list of links pointed to by lol
 * (does not free any strings)
 */
static void free_List_o_links(List_o_links *lol)
{
	List_o_links * xlol;
	while (lol != NULL)
	{
		xlol = lol->next;
		free(lol);
		lol = xlol;
	}
}

static void free_D_tree_leaves(DTreeLeaf *dtl)
{
	DTreeLeaf * xdtl;
	while (dtl != NULL)
	{
		xdtl = dtl->next;
		free(dtl);
		dtl = xdtl;
	}
}

static void pp_free_domain_array(PP_data *ppd)
{
	size_t d;
	for (d = 0; d < ppd->domlen; d++)
	{
		free_List_o_links(ppd->domain_array[d].lol);
		ppd->domain_array[d].lol = NULL;
		free_D_tree_leaves(ppd->domain_array[d].child);
		ppd->domain_array[d].child = NULL;
	}
}

/**
 * Gets called after every invocation of post_process()
 */
void post_process_free_data(PP_data * ppd)
{
	size_t w;
	for (w = 0; w < ppd->wowlen; w++)
	{
		free_List_o_links(ppd->word_links[w]);
		ppd->word_links[w] = NULL;
	}

	pp_free_domain_array(ppd);
	free_List_o_links(ppd->links_to_ignore);
	ppd->links_to_ignore = NULL;
	ppd->num_words = 0;
	ppd->N_domains = 0;
}

void post_process_clear(Postprocessor *p)
{
 if(lisp_pp_clear) lisp_pp_clear(p);
 post_process_free_data(&p->pp_data);
}
bool post_process_materialize(Postprocessor *p, Linkage l)
{
 if(lisp_pp_export && lisp_pp_export(p,l)<0) {
  l->sent->lisp_post_process_error=true;
  post_process_clear(p);
  return false;
 }
 return true;
}

#ifdef THIS_FUNCTION_IS_NOT_CURRENTLY_USED
static void connectivity_dfs(Postprocessor *pp, Linkage sublinkage,
                             int w, pp_linkset *ls)
{
	List_o_links *lol;
	assert(w < pp_data->num_words, "Bad word index");
	pp_data->visited[w] = true;
	for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
	{
		if (!pp_data->visited[lol->word] &&
				!pp_linkset_match(ls, sublinkage->link[lol->link]->name))
			connectivity_dfs(pp, sublinkage, lol->word, ls);
	}
}
#endif /* THIS_FUNCTION_IS_NOT_CURRENTLY_USED */

const char * linkage_get_violation_name(const Linkage linkage)
{
	return linkage->lifo.pp_violation_msg;
}

/************************ rule application *******************************/

static void clear_visited(PP_data *pp_data)
{
	memset(pp_data->visited, 0, pp_data->num_words * sizeof(bool));
}

static bool apply_rules(Postprocessor *pp, PP_data *pp_data,
                        bool (applyfn) (PP_data *, Linkage, pp_rule *),
                        Linkage sublinkage,
                        pp_rule *rule_array,
                        const char **msg)
{
	int i;
	for (i = 0; (*msg = rule_array[i].msg) != NULL; i++)
	{
		if (!applyfn(pp_data, sublinkage, &(rule_array[i])))
		{
			int group=rule_array==pp->knowledge->contains_one_rules?0:rule_array==pp->knowledge->contains_none_rules?1:rule_array==pp->knowledge->form_a_cycle_rules?2:3;
			if(!pp_rule_use_add(pp->knowledge,group,i))sublinkage->sent->lisp_post_process_error=true;
			return false;
		}
	}
	return true;
}

static bool
apply_relevant_rules(Postprocessor *pp,
                     bool (applyfn)(PP_data *, Linkage, pp_rule *),
                     Linkage sublinkage,
                     pp_rule *rule_array,
                     int *relevant_rules,
                     const char **msg)
{
	int i, idx;
	PP_data *pp_data = &pp->pp_data;

	/* If we didn't accumulate link names for this sentence, we need
	 *  to apply all rules. */
	if (pp_linkset_population(pp->set_of_links_of_sentence) == 0) {
		return apply_rules(pp, pp_data, applyfn, sublinkage, rule_array, msg);
	}

	/* We did, and we don't. */
	for (i = 0; (idx = relevant_rules[i]) != -1; i++)
	{
		*msg = rule_array[idx].msg;
		if (!applyfn(pp_data, sublinkage, &(rule_array[idx]))) return false;
	}
	return true;
}

/**
 * returns true if and only if all groups containing the specified link
 * contain at least one from the required list. (as determined by exact
 * string matching)
 */
static bool
apply_contains_one(PP_data *pp_data, Linkage sublinkage, pp_rule *rule)
{
	DTreeLeaf * dtl;
	size_t d, count;

	for (d=0; d<pp_data->N_domains; d++)
	{
		for (dtl = pp_data->domain_array[d].child;
		     dtl != NULL &&
		        !post_process_match(rule->selector,
		           sublinkage->link_array[dtl->link].link_name);
		     dtl = dtl->next) {}
		if (dtl != NULL)
		{
			/* selector link of rule appears in this domain */
			count=0;
			for (dtl = pp_data->domain_array[d].child; dtl != NULL; dtl = dtl->next)
			{
				if (string_in_list(sublinkage->link_array[dtl->link].link_name,
				                   rule->link_array))
				{
					count=1;
					break;
				}
			}
			if (count == 0) return false;
		}
	}
	return true;
}


/**
 * Returns true if and only if:
 * all groups containing the selector link do not contain anything
 * from the link_array contained in the rule. Uses exact string matching.
 */
static bool
apply_contains_none(PP_data *pp_data, Linkage sublinkage, pp_rule *rule)
{
	size_t d;

	for (d=0; d<pp_data->N_domains; d++)
	{
		DTreeLeaf * dtl;
		for (dtl = pp_data->domain_array[d].child;
		     dtl != NULL &&
		         !post_process_match(rule->selector,
		                  sublinkage->link_array[dtl->link].link_name);
		     dtl = dtl->next) {}
		if (dtl != NULL)
		{
			/* selector link of rule appears in this domain */
			for (dtl = pp_data->domain_array[d].child; dtl != NULL; dtl = dtl->next)
			{
				if (string_in_list(sublinkage->link_array[dtl->link].link_name,
				                   rule->link_array))
					return false;
			}
		}
	}
	return true;
}

/**
 * Returns true if and only if
 * (1) the sentence doesn't contain the selector link for the rule, or
 * (2) it does, and it also contains one or more from the rule's link set
 */
static bool
apply_contains_one_globally(PP_data *pp_data, Linkage sublinkage, pp_rule *rule)
{
	size_t i;
	for (i = 0; i < sublinkage->num_links; i++)
	{
		if (post_process_match(rule->selector, sublinkage->link_array[i].link_name)) break;
	}
	if (i == sublinkage->num_links) return true;

	/* selector link of rule appears in sentence */
	size_t count = 0;
	for (size_t j = 0; j < sublinkage->num_links && count == 0; j++)
	{
		if (string_in_list(sublinkage->link_array[j].link_name, rule->link_array))
		{
			count = 1;
			break;
		}
	}
	if (count == 0) return false; else return true;
}

/**
 * For each link in the linkage that is in the must_form_a_cycle list,
 * we want to make sure that that link is in a cycle.  We do this
 * simply by deleting the link, then seeing if the end points of that
 * link are still connected.
 */
static void reachable_without_dfs(PP_data *pp_data,
                    Linkage sublinkage, size_t a, size_t b, size_t w)
{
	/* This is a depth first search of words reachable from w, excluding
	 * any direct edge between word a and word b. */
	List_o_links *lol;
	assert(w < pp_data->num_words, "Bad word index");
	pp_data->visited[w] = true;
	for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
	{
		assert(lol->word < pp_data->num_words, "Bad word index");
		if (!pp_data->visited[lol->word] &&
		    !(w == a && lol->word == b) &&
		    !(w == b && lol->word == a))
		{
				reachable_without_dfs(pp_data, sublinkage, a, b, lol->word);
		}
	}
}

/**
 * Returns true if the linkage is connected when ignoring the links
 * whose names are in the given list of link names.
 * Actually, what it does is this: it returns false if the connectivity
 * of the subgraph reachable from word 0 changes as a result of deleting
 * these links.
 */
static bool
apply_must_form_a_cycle(PP_data *pp_data, Linkage sublinkage, pp_rule *rule)
{
	List_o_links *lol;
	size_t w;

	for (w = 0; w < pp_data->num_words; w++)
	{
		for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
		{
			if (w > lol->word) continue; /* only consider each edge once */
			if (!pp_linkset_match(rule->link_set, sublinkage->link_array[lol->link].link_name)) continue;

			clear_visited(pp_data);
			reachable_without_dfs(pp_data, sublinkage, w, lol->word, w);
			if (!pp_data->visited[lol->word]) return false;
		}
	}

	for (lol = pp_data->links_to_ignore; lol != NULL; lol = lol->next)
	{
		w = sublinkage->link_array[lol->link].lw;
		/* (w, lol->word) are the left and right ends of the edge we're considering */
		if (!pp_linkset_match(rule->link_set, sublinkage->link_array[lol->link].link_name)) continue;

		clear_visited(pp_data);
		reachable_without_dfs(pp_data, sublinkage, w, lol->word, w);

		assert(lol->word < pp_data->num_words, "Bad word index");
		if (!pp_data->visited[lol->word]) return false;
	}

	return true;
}

/**
 * Checks to see that all domains with this name have the property that
 * all of the words that touch a link in the domain are not to the left
 * of the root word of the domain.
 */
static bool
apply_bounded(PP_data *pp_data, Linkage sublinkage, pp_rule *rule)
{
	size_t d, lw;
	List_o_links * lol;
	char d_type = rule->domain;

	for (d = 0; d < pp_data->N_domains; d++)
	{
		if (pp_data->domain_array[d].type != d_type) continue;
		lw = sublinkage->link_array[pp_data->domain_array[d].start_link].lw;
		for (lol = pp_data->domain_array[d].lol; lol != NULL; lol = lol->next)
		{
			if (sublinkage->link_array[lol->link].lw < lw) return false;
		}
	}
	return true;
}

/**
 * fill in the pp->pp_data.word_links array with a list of words
 * neighboring each word (actually a list of links).  This is an
 * undirected graph.
 */
static void build_graph(Postprocessor *pp, Linkage sublinkage)
{
	PP_data *pp_data = &pp->pp_data;

	/* Get more size, if needed */
	if (pp_data->wowlen <= pp_data->num_words)
	{
		pp_data->wowlen += pp_data->num_words;
		size_t newsz = pp_data->wowlen * sizeof(List_o_links *);
		pp_data->word_links = (List_o_links **) realloc(
			pp_data->word_links, newsz);
	}
	memset(pp_data->word_links, 0, pp_data->wowlen * sizeof(List_o_links *));

	for (size_t link = 0; link < sublinkage->num_links; link++)
	{
		if (NULL == sublinkage->link_array[link].link_name) continue;

		List_o_links * lol = (List_o_links *) malloc(sizeof(List_o_links));
		lol->link = link;
		lol->word = sublinkage->link_array[link].rw;

		if (pp_linkset_match(pp->knowledge->ignore_these_links,
		                     sublinkage->link_array[link].link_name))
		{
			lol->next = pp_data->links_to_ignore;
			pp_data->links_to_ignore = lol;
			continue;
		}

		lol->next = pp_data->word_links[sublinkage->link_array[link].lw];
		pp_data->word_links[sublinkage->link_array[link].lw] = lol;

		/* Do it again, for left word */
		lol = (List_o_links *) malloc(sizeof(List_o_links));
		lol->link = link;
		lol->word = sublinkage->link_array[link].lw;

		lol->next = pp_data->word_links[sublinkage->link_array[link].rw];
		pp_data->word_links[sublinkage->link_array[link].rw] = lol;
	}
}

static void setup_domain_array(Postprocessor *pp,
                               const char *string, int start_link)
{
	PP_data *pp_data = &pp->pp_data;
	size_t n = pp_data->N_domains;

	/* Grab more memory if needed */
	if (pp_data->domlen <= n)
	{
		size_t oldsz, incsz;
#define DOMINC 16
		oldsz = pp_data->domlen * sizeof(Domain);
		incsz = DOMINC * sizeof(Domain);
		pp_data->domain_array = (Domain *) realloc(pp_data->domain_array,
			oldsz + incsz);
		memset(&pp_data->domain_array[pp_data->domlen], 0, incsz);
		pp_data->domlen += DOMINC;
	}

	pp_data->domain_array[n].string = string;
	pp_data->domain_array[n].lol    = NULL;
	pp_data->domain_array[n].size   = 0;
	pp_data->domain_array[n].start_link = start_link;

	pp_data->N_domains++;
	assert(pp_data->N_domains<PP_MAX_DOMAINS, "raise value of PP_MAX_DOMAINS");
}

static void add_link_to_domain(PP_data *pp_data, int link)
{
	size_t n = pp_data->N_domains - 1;  /* the very last one */
	List_o_links *lol = (List_o_links *) malloc(sizeof(List_o_links));

	lol->next = pp_data->domain_array[n].lol;
	pp_data->domain_array[n].lol = lol;
	pp_data->domain_array[n].size++;
	lol->link = link;
}

static void depth_first_search(Postprocessor *pp, Linkage sublinkage,
                               size_t w, size_t root, size_t start_link)
{
	List_o_links *lol;
	PP_data *pp_data = &pp->pp_data;

	assert(w < pp_data->num_words, "Bad word index");
	pp_data->visited[w] = true;
	for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
	{
		if (lol->word < w && lol->link != start_link)
		{
			add_link_to_domain(pp_data, lol->link);
		}
	}
	for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
	{
		if (!pp_data->visited[lol->word] && (lol->word != root) &&
		       !(lol->word < root && lol->word < w &&
		       pp_linkset_match(pp->knowledge->restricted_links,
		                sublinkage->link_array[lol->link].link_name)))
		{
			depth_first_search(pp, sublinkage, lol->word, root, start_link);
		}
	}
}

static void bad_depth_first_search(Postprocessor *pp, Linkage sublinkage,
                                   size_t w, size_t root, size_t start_link)
{
	List_o_links * lol;
	PP_data *pp_data = &pp->pp_data;

	assert(w < pp_data->num_words, "Bad word index");
	pp_data->visited[w] = true;
	for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
	{
		if ((lol->word < w) && (lol->link != start_link) && (w != root))
		{
			add_link_to_domain(pp_data, lol->link);
		}
	}
	for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
	{
		assert(lol->word < pp_data->num_words, "Bad word index");
		if ((!pp_data->visited[lol->word]) && !(w == root && lol->word < w) &&
		     !(lol->word < root && lol->word < w &&
		          pp_linkset_match(pp->knowledge->restricted_links,
		                sublinkage->link_array[lol->link].link_name)))
		{
			bad_depth_first_search(pp, sublinkage, lol->word, root, start_link);
		}
	}
}

static void d_depth_first_search(Postprocessor *pp, Linkage sublinkage,
                    size_t w, size_t root, size_t right, size_t start_link)
{
	List_o_links * lol;
	PP_data *pp_data = &pp->pp_data;

	assert(w < pp_data->num_words, "Bad word index");
	pp_data->visited[w] = true;
	for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
	{
		if ((lol->word < w) && (lol->link != start_link) && (w != root))
		{
			add_link_to_domain(pp_data, lol->link);
		}
	}
	for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
	{
		assert(lol->word < pp_data->num_words, "Bad word index");
		if (!pp_data->visited[lol->word] && !(w == root && lol->word >= right) &&
		    !(w == root && lol->word < root) &&
		       !(lol->word < root && lol->word < w &&
		          pp_linkset_match(pp->knowledge->restricted_links,
		                   sublinkage->link_array[lol->link].link_name)))
		{
			d_depth_first_search(pp,sublinkage,lol->word,root,right,start_link);
		}
	}
}

static void left_depth_first_search(Postprocessor *pp, Linkage sublinkage,
                                    size_t w, size_t right, size_t start_link)
{
	List_o_links *lol;
	PP_data *pp_data = &pp->pp_data;

	assert(w < pp_data->num_words, "Bad word index");
	pp_data->visited[w] = true;
	for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
	{
		if (lol->word < w && lol->link != start_link)
		{
			add_link_to_domain(pp_data, lol->link);
		}
	}
	for (lol = pp_data->word_links[w]; lol != NULL; lol = lol->next)
	{
		assert(lol->word < pp_data->num_words, "Bad word index");
		if (!pp_data->visited[lol->word] && (lol->word != right))
		{
			depth_first_search(pp, sublinkage, lol->word, right, start_link);
		}
	}
}

/* domain_compare() is used to sort domains, and the code expects
 * that a "stable sort" is used, i.e. that when two entries compare,
 * the order is not changed. However, some OS distributions provide
 * an unstable qsort(). To work around this, the below does an
 * address compare to preserve order. I suppose this would break
 * if the heap was ever upside-down (!?)
 * linkgram, L-2.17c: it does not work around macOS's qsort(), which moves
 * the elements it compares; lg_qsort() (utilities.c) is stable everywhere.
 */
static int domain_compare(const Domain * d1, const Domain * d2)
{
	if (d1->size == d2->size)
		return (d1 > d2);
	return (d1->size - d2->size); /* for sorting the domains by size */
}

static void build_domains(Postprocessor *pp, Linkage sublinkage)
{
	PP_data *pp_data = &pp->pp_data;
	pp_data->N_domains = 0;

	for (size_t link = 0; link<sublinkage->num_links; link++)
	{
		if (NULL == sublinkage->link_array[link].link_name) continue;
		const char *s = sublinkage->link_array[link].link_name;

		if (pp_linkset_match(pp->knowledge->ignore_these_links, s)) continue;
		if (pp_linkset_match(pp->knowledge->domain_starter_links, s))
		{
			setup_domain_array(pp, s, link);
			if (pp_linkset_match(pp->knowledge->domain_contains_links, s))
				add_link_to_domain(pp_data, link);

			clear_visited(pp_data);
			depth_first_search(pp, sublinkage, sublinkage->link_array[link].rw,
			                   sublinkage->link_array[link].lw, link);
		}
		else
		if (pp_linkset_match(pp->knowledge->urfl_domain_starter_links, s))
		{
			setup_domain_array(pp, s, link);
			/* always add the starter link to its urfl domain */
			add_link_to_domain(pp_data, link);

			clear_visited(pp_data);
			bad_depth_first_search(pp, sublinkage,sublinkage->link_array[link].rw,
			                       sublinkage->link_array[link].lw, link);
		}
		else
		if (pp_linkset_match(pp->knowledge->urfl_only_domain_starter_links, s))
		{
			setup_domain_array(pp, s, link);
			/* do not add the starter link to its urfl_only domain */
			clear_visited(pp_data);
			d_depth_first_search(pp, sublinkage, sublinkage->link_array[link].lw,
			                     sublinkage->link_array[link].lw,
			                     sublinkage->link_array[link].rw, link);
		}
		else
		if (pp_linkset_match(pp->knowledge->left_domain_starter_links, s))
		{
			setup_domain_array(pp, s, link);
			/* do not add the starter link to a left domain */
			clear_visited(pp_data);
			left_depth_first_search(pp, sublinkage, sublinkage->link_array[link].lw,
			                        sublinkage->link_array[link].rw, link);
		}
	}

	/* sort the domains by size */
	lg_qsort((void *) pp_data->domain_array,
		pp_data->N_domains,
		sizeof(Domain),
		(int (*)(const void *, const void *)) domain_compare);

	/* sanity check: all links in all domains have a legal domain name */
	for (size_t d = 0; d < pp_data->N_domains; d++)
	{
		size_t i = find_domain_name(pp, pp_data->domain_array[d].string,sublinkage);
		if(sublinkage->sent->lisp_post_process_error)return;
		if (i == SIZE_MAX)
			prt_error("Error: post_process(): Need an entry for %s in LINK_TYPE_TABLE\n",
			          pp_data->domain_array[d].string);
		pp_data->domain_array[d].type = i;
	}
}

static void build_domain_forest(PP_data *pp_data, Linkage sublinkage)
{
	if (0 == pp_data->N_domains) return;

	pp_data->domain_array[pp_data->N_domains-1].parent = NULL;
	for (size_t d=0; d < pp_data->N_domains-1; d++)
	{
		size_t d1;
		for (d1 = d+1; d1 < pp_data->N_domains; d1++)
		{
			if (contained_in(&pp_data->domain_array[d], &pp_data->domain_array[d1], sublinkage))
			{
				pp_data->domain_array[d].parent = &pp_data->domain_array[d1];
				break;
			}
		}
		if (d1 == pp_data->N_domains)
		{
			/* we know this domain is a root of a new tree */
			pp_data->domain_array[d].parent = NULL;
		}
	}

	/* The parent links of domain nodes have been established.
	 * Now do the leaves. */
	for (size_t d = 0; d < pp_data->N_domains; d++)
	{
		pp_data->domain_array[d].child = NULL;
	}

	for (size_t link=0; link < sublinkage->num_links; link++)
	{
		for (size_t d=0; d<pp_data->N_domains; d++)
		{
			if (link_in_domain(link, &pp_data->domain_array[d]))
			{
				DTreeLeaf * dtl = (DTreeLeaf *) malloc(sizeof(DTreeLeaf));
				dtl->link = link;
				dtl->parent = &pp_data->domain_array[d];
				dtl->next = pp_data->domain_array[d].child;
				pp_data->domain_array[d].child = dtl;
				break;
			}
		}
	}
}

static int
internal_process(Postprocessor *pp, Linkage sublinkage, const char **msg)
{
	PP_data *pp_data = &pp->pp_data;

	/* quick test: try applying just the relevant global rules */
	if (!apply_relevant_rules(pp, apply_contains_one_globally,
	                          sublinkage,
	                          pp->knowledge->contains_one_rules,
	                          pp->relevant_contains_one_rules, msg))
	{
		for (size_t i = 0; i < pp_data->wowlen; i++)
			pp_data->word_links[i] = NULL;
		pp_data->N_domains = 0;
		return -1;
	}

	/* build graph; confirm that it's legally connected */
	build_graph(pp, sublinkage);
	build_domains(pp, sublinkage);
	if(sublinkage->sent->lisp_post_process_error)return 1;
	build_domain_forest(&pp->pp_data, sublinkage);

#if defined(CHECK_DOMAIN_NESTING)
	/* These messages were deemed to not be useful, so
	 * this code is commented out. See comment above. */
	if (!check_domain_nesting(pp, sublinkage->num_links))
		prt_error("Warning: The domains are not nested.\n");
#endif

	/* The order below should be optimal for most cases */
	if (!apply_relevant_rules(pp, apply_contains_one, sublinkage,
	                          pp->knowledge->contains_one_rules,
	                          pp->relevant_contains_one_rules, msg)) return 1;
	if (!apply_relevant_rules(pp, apply_contains_none, sublinkage,
	                          pp->knowledge->contains_none_rules,
	                          pp->relevant_contains_none_rules, msg)) return 1;
	if (!apply_rules(pp, pp_data, apply_must_form_a_cycle, sublinkage,
	                 pp->knowledge->form_a_cycle_rules,msg)) return 1;
	if (!apply_rules(pp, pp_data, apply_bounded, sublinkage,
	                 pp->knowledge->bounded_rules, msg)) return 1;
	return 0; /* This linkage satisfied all the rules */
}


/**
 * Call this (a) after having called post_process_scan_linkage() on all
 * generated linkages, but (b) before calling post_process() on any
 * particular linkage. Here we mark all rules which we know (from having
 * accumulated a set of link names appearing in *any* linkage) that won't
 * ever be needed.
 */
static void prune_irrelevant_rules(Postprocessor *pp)
{
	pp_rule *rule;
	int coIDX, cnIDX, rcoIDX = 0, rcnIDX = 0;

	/* If we didn't scan any linkages, there's no pruning to be done. */
	if (pp_linkset_population(pp->set_of_links_of_sentence) == 0) return;

	for (coIDX = 0; ; coIDX++)
	{
		rule = &(pp->knowledge->contains_one_rules[coIDX]);
		if (rule->msg == NULL) break;
		if (pp_linkset_match_bw(pp->set_of_links_of_sentence, rule->selector))
		{
			/* Mark rule as being relevant to this sentence */
			pp->relevant_contains_one_rules[rcoIDX++] = coIDX;
			pp_linkset_add(pp->set_of_links_in_an_active_rule, rule->selector);
		}
	}
	pp->relevant_contains_one_rules[rcoIDX] = -1;  /* end sentinel */

	for (cnIDX = 0; ; cnIDX++)
	{
		rule = &(pp->knowledge->contains_none_rules[cnIDX]);
		if (rule->msg == NULL) break;
		if (pp_linkset_match_bw(pp->set_of_links_of_sentence, rule->selector))
		{
			pp->relevant_contains_none_rules[rcnIDX++] = cnIDX;
			pp_linkset_add(pp->set_of_links_in_an_active_rule, rule->selector);
		}
	}
	pp->relevant_contains_none_rules[rcnIDX] = -1;

	if (verbosity_level(5))
	{
		err_msg(lg_Debug, "PP: Saw %zu unique link names in all linkages.\n\\",
		       pp_linkset_population(pp->set_of_links_of_sentence));
		err_msg(lg_Debug, "PP: Using %i 'contains one' rules "
		                  "and %i 'contains none' rules\n",
		       rcoIDX, rcnIDX);
	}
}


/***************** definitions of exported functions ***********************/

#define PP_INITLEN 60 /* just starting size, it is expanded if needed */

static void pp_new_domain_array(PP_data *pp_data)
{
	pp_data->domlen = PP_INITLEN;
	pp_data->domain_array = (Domain*) malloc(pp_data->domlen * sizeof(Domain));
	memset(pp_data->domain_array, 0, pp_data->domlen * sizeof(Domain));
}

/**
 * read rules from path and initialize the appropriate fields in
 * a postprocessor structure, a pointer to which is returned.
 */
static void pp_context_drop(Postprocessor *p)
{
 pp_linkset_close(p->set_of_links_of_sentence);p->set_of_links_of_sentence=NULL;
 pp_linkset_close(p->set_of_links_in_an_active_rule);p->set_of_links_in_an_active_rule=NULL;
 free(p->relevant_contains_one_rules);p->relevant_contains_one_rules=NULL;
 free(p->relevant_contains_none_rules);p->relevant_contains_none_rules=NULL;
}
static void pp_context_view(Postprocessor *p)
{
 if(!p->set_of_links_of_sentence)p->set_of_links_of_sentence=pp_linkset_open(1024);
 if(!p->set_of_links_in_an_active_rule)p->set_of_links_in_an_active_rule=pp_linkset_open(1024);
 if(!p->relevant_contains_one_rules){p->relevant_contains_one_rules=malloc((p->knowledge->n_contains_one_rules+1)*sizeof(int));p->relevant_contains_one_rules[0]=-1;}
 if(!p->relevant_contains_none_rules){p->relevant_contains_none_rules=malloc((p->knowledge->n_contains_none_rules+1)*sizeof(int));p->relevant_contains_none_rules[0]=-1;}
}
static int pp_context_raw(Postprocessor *p,int f)
{
 switch(f){case 0:return p->q_pruned_rules;case 1:return p->n_global_rules_firing;case 2:return p->n_local_rules_firing;case 3:return p->violation!=NULL;default:abort();}
}
static int pp_context_value(Postprocessor *p,int f)
{
 return p->native_context && lisp_pp_scalar?lisp_pp_scalar(p,f):pp_context_raw(p,f);
}
static bool pp_context_materialize(Postprocessor *p)
{
 return !p->native_context || !lisp_pp_context || lisp_pp_context(p)>=0;
}
static Postprocessor *post_process_new_storage(pp_knowledge *kno, bool native)
{
	Postprocessor *pp;
	PP_data *pp_data;

	if (NULL == kno) return NULL;

	pp = (Postprocessor *) malloc (sizeof(Postprocessor));
	pp->knowledge = kno;
	pp->string_set = string_set_create();
	pp->native_context=native;
	pp->set_of_links_of_sentence=NULL;
	pp->set_of_links_in_an_active_rule=NULL;
	pp->relevant_contains_one_rules=NULL;
	pp->relevant_contains_none_rules=NULL;
	if(!native)pp_context_view(pp);
	pp->violation = NULL;
	pp->n_local_rules_firing = 0;
	pp->n_global_rules_firing = 0;

	pp->q_pruned_rules = false;

	pp_data = &pp->pp_data;
	memset(pp_data,0,sizeof(*pp_data));
	if(native)return pp;
	pp_data->vlength = PP_INITLEN;
	pp_data->visited = (bool*) malloc(pp_data->vlength * sizeof(bool));
	memset(pp_data->visited, 0, pp_data->vlength * sizeof(bool));

	pp_data->links_to_ignore = NULL;
	pp_new_domain_array(pp_data);

	pp_data->wowlen = PP_INITLEN;
	pp_data->word_links = (List_o_links **) malloc(pp_data->wowlen * sizeof(List_o_links*));
	memset(pp_data->word_links, 0, pp_data->wowlen * sizeof(List_o_links *));

	return pp;
}

Postprocessor *post_process_new(pp_knowledge *kno)
{
 return post_process_new_storage(kno,native_pp_storage && lisp_pp_domain);
}

void post_process_free(Postprocessor *pp)
{
	PP_data *pp_data;

	/* frees up memory associated with pp, previously allocated by open */
	if (pp == NULL) return;
	if(lisp_pp_release)lisp_pp_release(pp);
	string_set_delete(pp->string_set);
	pp_context_drop(pp);
	pp->knowledge = NULL;
	pp->violation = NULL;

	pp_data = &pp->pp_data;
	post_process_free_data(pp_data);
	free(pp_data->visited);
	free(pp_data->domain_array);
	free(pp_data->word_links);

	free(pp);
}

/**
 * During a first pass (prior to actual post-processing of the linkages
 * of a sentence), call this once for every generated linkage. Here we
 * simply maintain a set of "seen" link names for rule pruning, later on.
 */
static void post_process_scan_linkage_c(Postprocessor *pp, Linkage linkage)
{
	size_t i;
	if (pp == NULL) return;
	for (i = 0; i < linkage->num_links; i++)
	{
		pp_linkset_add(pp->set_of_links_of_sentence,
			linkage->link_array[i].link_name);
	}
}

static size_t report_rule_use(pp_knowledge *k,int group,pp_rule *set)
{
	size_t cnt = 0;
	for (size_t i=0; set[i].msg != NULL; i++)
	{
		err_msg(lg_Debug, "Used: %d rule: %s\n", pp_rule_use_get(k,group,i), set[i].msg);
		cnt++;
	}
	return cnt;
}

static size_t report_unused_rule(pp_knowledge *k,int group,pp_rule *set)
{
	size_t cnt = 0;
	for (size_t i=0; set[i].msg != NULL; i++)
	{
		if (0 == pp_rule_use_get(k,group,i))
		{
			err_msg(lg_Debug, "Unused rule: %s\n", set[i].msg);
			cnt++;
		}
	}
	return cnt;
}

static void report_pp_stats(Postprocessor *pp)
{
	size_t rule_cnt = 0;
	size_t unused_cnt = 0;
	pp_knowledge * kno;
	if (!verbosity_level(9)) return;

	err_msg(lg_Debug, "PP stats: local_rules_firing=%d\n", pp->n_local_rules_firing);
	kno = pp->knowledge;

	err_msg(lg_Debug, "\nPP stats: form_a_cycle_rules\n");
	rule_cnt += report_rule_use(kno,2,kno->form_a_cycle_rules);

	err_msg(lg_Debug, "\nPP stats: contains_one_rules\n");
	rule_cnt += report_rule_use(kno,0,kno->contains_one_rules);

	err_msg(lg_Debug, "\nPP stats: contains_none_rules\n");
	rule_cnt += report_rule_use(kno,1,kno->contains_none_rules);

	err_msg(lg_Debug, "\nPP stats: bounded_rules\n");
	rule_cnt += report_rule_use(kno,3,kno->bounded_rules);

	err_msg(lg_Debug, "\nPP stats: Rules that were not used:\n");
	unused_cnt += report_unused_rule(kno,2,kno->form_a_cycle_rules);
	unused_cnt += report_unused_rule(kno,0,kno->contains_one_rules);
	unused_cnt += report_unused_rule(kno,1,kno->contains_none_rules);
	unused_cnt += report_unused_rule(kno,3,kno->bounded_rules);

	err_msg(lg_Debug, "\nPP stats: %zu of %zu rules unused\n", unused_cnt, rule_cnt);
}

/**
 * NB: linkage->link[i]->l=-1 means that this connector is to be ignored.
 */
static void do_post_process_c(Postprocessor *pp, Linkage sublinkage, bool is_long)
{
	const char *msg;
	PP_data *pp_data;

	if (pp == NULL) return;
	pp_data = &pp->pp_data;

	// XXX wtf .. why is this not leaking memory ?
	pp_data->links_to_ignore = NULL;

	pp_data->num_words = sublinkage->num_words;

	/* Grab more memory if needed */
	if (pp_data->vlength <= pp_data->num_words)
	{
		size_t newsz;
		pp_data->vlength += pp_data->num_words;
		newsz = pp_data->vlength * sizeof(bool);
		pp_data->visited = (bool *) realloc(pp_data->visited, newsz);
	}
	clear_visited(pp_data);

	/* For long sentences, we can save some time by pruning the rules
	 * which can't possibly be used during postprocessing the linkages
	 * of this sentence. For short sentences, this is pointless. */
	if (is_long && pp->q_pruned_rules == false)
	{
		prune_irrelevant_rules(pp);
	}
	pp->q_pruned_rules = true;

	switch (internal_process(pp, sublinkage, &msg))
	{
		case -1:
			/* some global test failed even before we had to build the domains */
			pp->n_global_rules_firing++;
			pp->violation = msg;
			report_pp_stats(pp);
			return;
		case 1:
			/* one of the "normal" post processing tests failed */
			pp->n_local_rules_firing++;
			pp->violation = msg;
			break;
		case 0:
			/* This linkage is legal according to the post processing rules */
			pp->violation = NULL;
			break;
	}

	report_pp_stats(pp);
}

/**
 * This does basic post-processing for all linkages.
 */
static void post_process_lkgs_c(Sentence sent, Parse_Options opts)
{
	size_t in;
	size_t N_linkages_post_processed = 0;
	size_t N_valid_linkages = sent->num_valid_linkages;
	size_t N_linkages_alloced = sent->num_linkages_alloced;
	bool twopass = sent->length >= opts->twopass_length;
	Postprocessor *pp = sent->postprocessor;

	/* Special-case the "amy/ady" morphology handling. */
	/* More generally, it there's no post-processor, do nothing. */
	/* Well, almost nothing. We still want to assign a score. */
	// if (sent->dict->affix_table->anysplit)
	if (NULL == pp)
	{
		sent->num_linkages_post_processed = sent->num_valid_linkages;
		for (in=0; in < N_linkages_alloced; in++)
		{
			Linkage lkg = &sent->lnkages[in];
			if(!lg_lk_action(lkg,3))return;linkage_score(lkg, opts);
		}
		return;
	}

#define TCD 512 /* timer checking divisor */

	/* (optional) First pass: just visit the linkages */
	/* The purpose of the first pass is to make the post-processing
	 * more efficient.  Because (hopefully) by the time the real work
	 * is done in the 2nd pass, the relevant rule set has been pruned
	 * in the first pass.
	 */
	if (twopass)
	{
		for (in=0; in < N_linkages_alloced; in++)
		{
			Linkage lkg = &sent->lnkages[in];
			Linkage_info *lifo = &lkg->lifo;

			if (lifo->N_violations) continue;

			post_process_scan_linkage(pp, lkg);
			if(sent->lisp_post_process_error)return;

			if (((TCD-1) == in%TCD) && resources_exhausted(opts->resources)) break;
		}
	}

	/* Second pass: actually perform post-processing */
	for (in=0; in < N_linkages_alloced; in++)
	{
		Linkage lkg = &sent->lnkages[in];
		Linkage_info *lifo = &lkg->lifo;

		if (lifo->N_violations) continue;

		do_post_process(pp, lkg, twopass);
		if(sent->lisp_post_process_error)return;
		if(!pp_context_materialize(pp)){sent->lisp_post_process_error=true;return;}
		post_process_clear(pp);

		if (NULL != pp->violation)
		{
			N_valid_linkages--;
			lifo->N_violations++;

			/* Set the message, only if not set */
			if (NULL == lifo->pp_violation_msg)
				lifo->pp_violation_msg = pp->violation;
		}
		N_linkages_post_processed++;

		if(!lg_lk_action(lkg,3))return;linkage_score(lkg, opts);
		if (((TCD-1) == in%TCD) && resources_exhausted(opts->resources)) break;
	}

	/* If the timer expired, then we never finished post-processing.
	 * Mark the remaining sentences as bad, as otherwise strange
	 * results get reported. */
	for (; in < N_linkages_alloced; in++)
	{
		Linkage lkg = &sent->lnkages[in];
		Linkage_info *lifo = &lkg->lifo;

		if (lifo->N_violations) continue;

		N_valid_linkages--;
		lifo->N_violations++;

		/* Set the message, only if not set */
		if (NULL == lifo->pp_violation_msg)
			lifo->pp_violation_msg = "Timeout during postprocessing";
	}

	print_time(opts, "Postprocessed all linkages");

	if (verbosity_level(6))
	{
		err_msg(lg_Info, "%zu of %zu linkages with no P.P. violations\n",
		        N_valid_linkages, N_linkages_post_processed);
	}

	sent->num_linkages_post_processed = N_linkages_post_processed;
	sent->num_valid_linkages = N_valid_linkages;
}

/* ================ compute the domain names ============= */
/*
 * The code below is used in one place only: when printing the domain
 * names.  If the domain names are not being printed, then this is a
 * complete waste of CPU time.
 */

static void free_domain_names(PP_domains *ppi)
{
	if (ppi->num_domains > 0) free(ppi->domain_name);
	ppi->domain_name = NULL;
	ppi->num_domains = 0;
}

static void free_pp_names_view(Linkage lkg)
{
	size_t j;
	if (!lkg || !lkg->pp_domains) return;

	for (j = 0; j < lkg->num_links; ++j)
		free_domain_names(&lkg->pp_domains[j]);
	free(lkg->pp_domains);
	lkg->pp_domains = NULL;
}

void linkage_free_pp_domains(Linkage lkg)
{
 if(!lkg)return;
 if(lkg->lisp_pp_names_id && lisp_pp_names_release)lisp_pp_names_release(lkg->lisp_pp_names_id);
 lkg->lisp_pp_names_id=0;
 free_pp_names_view(lkg);
}
static bool pp_names_materialize(Linkage lkg, bool refresh)
{
 if(!lkg->lisp_pp_names_id || (!refresh && lkg->pp_domains))return true;
 if(!lisp_pp_names_export || lisp_pp_names_export(lkg)<0) {
  lkg->sent->lisp_post_process_error=true;
  linkage_free_pp_domains(lkg);
  return false;
 }
 return true;
}

typedef struct D_type_list_s D_type_list;
struct D_type_list_s
{
	D_type_list * next;
	int type;
};

static void free_d_type(D_type_list * dtl)
{
	D_type_list * dtlx;
	for (; dtl != NULL; dtl = dtlx)
	{
		dtlx = dtl->next;
		free((void*) dtl);
	}
}

static D_type_list ** build_type_array(PP_data *pp_data,
                                       size_t numlinks)
{
	size_t nbytes = numlinks * sizeof(D_type_list*);
	D_type_list** dta = malloc(nbytes);
	memset(dta, 0, nbytes);

	for (size_t d = 0; d < pp_data->N_domains; d++)
	{
		List_o_links * lol;
		for (lol = pp_data->domain_array[d].lol; lol != NULL; lol = lol->next)
		{
			assert(lol->link < numlinks, "Something wrong about link numbering!");

			D_type_list * dtl;
			dtl = (D_type_list *) malloc(sizeof(D_type_list));
			dtl->type = pp_data->domain_array[d].type;
			dtl->next = dta[lol->link];
			dta[lol->link] = dtl;
		}
	}
	return dta;
}

/**
 * Store the domain names in the linkage. These are not needed
 * unless the user asks the domain names to be printed!
 */
static void linkage_set_domain_names_c(Postprocessor *postprocessor,
                                     Linkage linkage)
{
	if (NULL == linkage) return;
	if (NULL == postprocessor) return;
	if (0 == postprocessor->pp_data.N_domains) return;

	/* Copy the post-processing results over into the linkage */
	if (postprocessor->violation != NULL) return;

	D_type_list **dta = build_type_array(&postprocessor->pp_data,
	                                     linkage->num_links);

	assert(NULL == linkage->pp_domains, "Not expecting pp_domains here!");

	linkage->pp_domains = malloc(sizeof(PP_domains) * linkage->num_links);
	memset(linkage->pp_domains, 0, sizeof(PP_domains) * linkage->num_links);

	for (size_t j = 0; j < linkage->num_links; ++j)
	{
		D_type_list * d;
		int k = 0;
		for (d = dta[j]; d != NULL; d = d->next) k++;
		linkage->pp_domains[j].num_domains = k;
		if (k > 0)
		{
			linkage->pp_domains[j].domain_name =
				(const char **) malloc(k * sizeof(const char *));
		}
		k = 0;
		for (d = dta[j]; d != NULL; d = d->next)
		{
			char buff[] = {d->type, '\0'};

			linkage->pp_domains[j].domain_name[k] =
			      string_set_add (buff, postprocessor->string_set);

			k++;
		}
	}

	/* Done with the d_type_array */
	for (size_t i=0; i<linkage->num_links; i++)
		free_d_type(dta[i]);
	free(dta);
}

/**
 * Compute linkage domain names.
 *
 * This assumes that post-processing has been done once, already;
 * however, it re-performs post-processing a second time, because
 * the data need to obtain the domain names has been lost.
 */
void compute_domain_names(Linkage lkg)
{
	Postprocessor *pp = lkg->sent->postprocessor;
	if (NULL == pp) return;

	Linkage_info *lifo = &lkg->lifo;
	if (lifo->N_violations) return;

	// If pp_domains is set, it's been computed already
	if (NULL != lkg->pp_domains || lkg->lisp_pp_names_id) return;

	do_post_process(pp, lkg, true);
	if(lkg->sent->lisp_post_process_error)return;
	linkage_set_domain_names(pp, lkg);
	post_process_clear(pp);
}

static inline bool verify_link_index(const Linkage linkage, LinkIdx index)
{
	if (!linkage) return false;
	if (index >= linkage->num_links) return false;
	return true;
}

/** XXX this will not return valid data unless compute_domain_names
 * has been called first. FIXME? or does this matter?
 */
int linkage_get_link_num_domains(const Linkage linkage, LinkIdx index)
{
	if (!verify_link_index(linkage, index)) return -1;
	if (!pp_names_materialize(linkage,false) || !linkage->pp_domains) return -1;
	return linkage->pp_domains[index].num_domains;
}

/** XXX this will not return valid data unless compute_domain_names
 * has been called first. FIXME? or does this matter?
 */
const char ** linkage_get_link_domain_names(const Linkage linkage, LinkIdx index)
{
	if (!verify_link_index(linkage, index)) return NULL;
	if (!pp_names_materialize(linkage,false) || !linkage->pp_domains) return NULL;
	return linkage->pp_domains[index].domain_name;
}


/* OLD COMMENTS (OUT OF DATE):
  This file does the post-processing.
  The main routine is "post_process()".  It uses the link names only,
  and not the connectors.

  A domain is a set of links.  Each domain has a defining link.
  Only certain types of links serve to define a domain.  These
  parameters are set by the lists of link names in a separate,
  human-readable file referred to herein as the 'knowledge file.'

  The domains are nested: given two domains, either they're disjoint,
  or one contains the other, i.e. they're tree structured.  The set of links
  in a domain (but in no smaller domain) are called the "group" of the
  domain.  Data structures are built to store all this stuff.
  The tree structured property is not mathematically guaranteed by
  the domain construction algorithm.  Davy simply claims that because
  of how he built the dictionary, the domains will always be so
  structured.  The program checks this and gives an error message
  if it's violated.

  Define the "root word" of a link (or domain) to be the word at the
  left end of the link.  The other end of the defining link is called
  the "right word".

  The domain corresponding to a link is defined to be the set of links
  reachable by starting from the right word, following links and never
  using the root word or any word to its left.

  There are some minor exceptions to this.  The "restricted_link" lists
  those connectors that, even if they point back before the root word,
  are included in the domain.  Some of the starting links are included
  in their domain, these are listed in the "domain_contains_links" list.

  Such was the way it was.  Now Davy tells me there should be another type
  of domain that's quite different.  Let's call these "urfl" domains.
  Certain type of connectors start urfl domains.  They're listed below.
  In a urfl domain, the search includes the root word.  It does a separate
  search to find urfl domains.

  Restricted links should work just as they do with ordinary domains. If they
  come out of the right word, or anything to the right of it (that's
  in the domain), they should be included but should not be traced
  further. If they come out of the root word, they should not be
  included.
  */

/*
  I also, unfortunately, want to propose a new type of domain. These
  would include everything that can be reached from the root word of the
  link, to the right, that is closer than the right word of the link.
  (They would not include the link itself.)

  In the following sentence, then, the "Urfl_Only Domain" of the G link
  would include only the "O" link:

     +-----G----+
     +---O--+   +-AI+
     |      |   |   |
  hitting dogs is fun.a

  In the following sentence it would include the "O", the "TT", the "I",
  the second "O", and the "A".

     +----------------G---------------+
     +-----TT-----+  +-----O-----+    |
     +---O---+    +-I+    +---A--+    +-AI+
     |       |    |  |    |      |    |   |
  telling people to do stupid things is fun.a

  This would allow us to judge the following:

  kicking dogs bores me
  *kicking dogs kicks dogs
  explaining the program is easy
  *explaining the program is running

  (These are distinctions that I thought we would never be able to make,
  so I told myself they were semantic rather than syntactic. But with
  domains, they should be easy.)
  */

  /* Modifications, 6/96 ALB:
     1) Rules and link sets are relegated to a separate, user-written
        file(s), herein referred to as the 'knowledge file'
     2) This information is read by a lexer, in pp_lexer.l (lex code)
        whose exported routines are all prefixed by 'pp_lexer'
     3) when postprocessing a sentence, the links of each domain are
        placed in a set for quick lookup, ('contains one' and 'contains none')
     4) Functions which were never called have been eliminated:
        link_inhabits(), match_in_list(), group_type_contains(),
        group_type_contains_one(),  group_type_contains_all()
     5) Some 'one-by-one' initializations have been replaced by faster
        block memory operations (memset etc.)
     6) The above comments are correct but incomplete! (1/97)
     7) observation: the 'contains one' is, empirically, by far the most
        violated rule, so it should come first in applying the rules.

    Modifications, 9/97 ALB:
     Deglobalization. Made code consistent with api.
   */

/* Native storage and verification bridge for the Lisp postprocessor. */
#include "disjunct-utils.h"
#include "dict-common/dict-common.h"
static pp_rule *lp_rules(pp_knowledge *k,int kind) {
 switch(kind){case 0:return k->contains_one_rules;case 1:return k->contains_none_rules;case 2:return k->form_a_cycle_rules;case 3:return k->bounded_rules;default:abort();}
}
static size_t lp_nrules(pp_knowledge *k,int kind) {
 switch(kind){case 0:return k->n_contains_one_rules;case 1:return k->n_contains_none_rules;case 2:return k->n_form_a_cycle_rules;case 3:return k->n_bounded_rules;default:abort();}
}
static int *lp_uses(pp_knowledge *k,int *set) {
 size_t n=0;for(int g=0;g<4;g++)n+=lp_nrules(k,g);int *v=malloc((n?n:1)*sizeof(int));size_t i=0;
 for(int g=0;g<4;g++)for(size_t j=0;j<lp_nrules(k,g);j++,i++){v[i]=pp_rule_use_get(k,g,j);if(v[i]<0 || (set && !pp_rule_use_set(k,g,j,set[i]))){free(v);return NULL;}}
 return v;
}
static void lp_copy_set(pp_linkset *to,pp_linkset *from) {
 if(!from)return;for(unsigned int h=0;h<from->hash_table_size;h++)for(pp_linkset_node *n=from->hash_table[h];n;n=n->next)pp_linkset_add(to,n->str);
}
static bool lp_same_set(pp_linkset *a,pp_linkset *b) {
 if(pp_linkset_population(a)!=pp_linkset_population(b))return false;
 if(!pp_linkset_population(a))return true;
 for(unsigned int i=0;i<a->hash_table_size;i++)for(pp_linkset_node *p=a->hash_table[i];p;p=p->next) {
  unsigned int h=37;const unsigned char *s=(const unsigned char *)p->str;if(islower(*s))s++;
  while(is_connector_name_char(*s))h=*s+++31*h;
  bool found=false;for(pp_linkset_node *q=b->hash_table[h%b->hash_table_size];q;q=q->next)if(!strcmp(p->str,q->str)){found=true;break;}
  if(!found)return false;
 }
 return true;
}
static bool lp_same_lol(List_o_links *a,List_o_links *b,bool word) {
 for(;a && b;a=a->next,b=b->next)if(a->link!=b->link || (word && a->word!=b->word))return false;
 return !a && !b;
}
static bool lp_same_pp(Postprocessor *a,Postprocessor *b) {
 if((!a->violation)!=(!b->violation) || (a->violation && strcmp(a->violation,b->violation))){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);return false;}
 if(a->n_global_rules_firing!=b->n_global_rules_firing || a->n_local_rules_firing!=b->n_local_rules_firing || a->q_pruned_rules!=b->q_pruned_rules){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);return false;}
 if(!lp_same_set(a->set_of_links_of_sentence,b->set_of_links_of_sentence) || !lp_same_set(a->set_of_links_in_an_active_rule,b->set_of_links_in_an_active_rule)){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);return false;}
 for(int g=0;g<2;g++){int *x=g?a->relevant_contains_none_rules:a->relevant_contains_one_rules,*y=g?b->relevant_contains_none_rules:b->relevant_contains_one_rules;
  for(size_t i=0;;i++){if(x[i]!=y[i]){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);return false;}if(x[i]==-1)break;}}
 PP_data *x=&a->pp_data,*y=&b->pp_data;
 if(x->num_words!=y->num_words || x->N_domains!=y->N_domains){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);return false;}
 for(size_t w=0;w<x->num_words;w++)if(x->visited[w]!=y->visited[w] || !lp_same_lol(x->word_links[w],y->word_links[w],true)){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);return false;}
 if(!lp_same_lol(x->links_to_ignore,y->links_to_ignore,true)){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);return false;}
 for(size_t i=0;i<x->N_domains;i++) {
  Domain *d=&x->domain_array[i],*e=&y->domain_array[i];
  if(d->size!=e->size || d->start_link!=e->start_link || d->type!=e->type || strcmp(d->string,e->string) || !lp_same_lol(d->lol,e->lol,false)){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);fprintf(stderr,"domain %zu: Lisp %zu/%zu/%d/%s, C %zu/%zu/%d/%s\n",i,d->size,d->start_link,d->type,d->string,e->size,e->start_link,e->type,e->string);for(List_o_links *z=d->lol;z;z=z->next)fprintf(stderr," L%zu",z->link);for(List_o_links *z=e->lol;z;z=z->next)fprintf(stderr," C%zu",z->link);fprintf(stderr,"\n");return false;}
  ptrdiff_t p=d->parent?d->parent-x->domain_array:-1,q=e->parent?e->parent-y->domain_array:-1;if(p!=q){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);return false;}
  DTreeLeaf *u=d->child,*v=e->child;
  for(;u && v;u=u->next,v=v->next)if(u->link!=v->link || u->parent-x->domain_array!=v->parent-y->domain_array){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);return false;}
  if(u || v){fprintf(stderr,"PP oracle mismatch at line %d\n",__LINE__);return false;}
 }
 return true;
}
static Postprocessor *lp_clone(Postprocessor *p) {
 Postprocessor *q=post_process_new_storage(p->knowledge,false);lp_copy_set(q->set_of_links_of_sentence,p->set_of_links_of_sentence);lp_copy_set(q->set_of_links_in_an_active_rule,p->set_of_links_in_an_active_rule);
 q->q_pruned_rules=p->q_pruned_rules;q->violation=p->violation;q->n_local_rules_firing=p->n_local_rules_firing;q->n_global_rules_firing=p->n_global_rules_firing;
 for(int g=0;g<2;g++){int *a=g?p->relevant_contains_none_rules:p->relevant_contains_one_rules,*b=g?q->relevant_contains_none_rules:q->relevant_contains_one_rules;
  for(size_t i=0;;i++){b[i]=a[i];if(a[i]==-1)break;}}
 return q;
}
void do_post_process(Postprocessor *p,Linkage l,bool is_long) {
 if(!p || l->sent->lisp_post_process_error)return;
 if((!lisp_pp_domain || pp_verify) && !lg_lk_reader(l))return; /* L-2.15a, L-2.15e */
 if((!lisp_pp_domain || pp_verify) && !pp_rules_refresh(p->knowledge)){l->sent->lisp_post_process_error=true;return;}
 if(!lisp_pp_domain) {if(!pp_context_materialize(p)){l->sent->lisp_post_process_error=true;return;}post_process_clear(p);pp_stats[0]++;do_post_process_c(p,l,is_long);return;}
 Postprocessor *oracle=NULL;int *expected=NULL;
 if(pp_verify) {
 if(!pp_context_materialize(p)){l->sent->lisp_post_process_error=true;post_process_clear(p);return;}
 oracle=lp_clone(p);int *before=lp_uses(p->knowledge,NULL);
 if(!before){l->sent->lisp_post_process_error=true;post_process_free(oracle);return;}
 /* Reference decisions use C counter fields, seeded with native totals.
  * Restore those fields before returning to the authoritative Lisp owner. */
 bool shadow=pp_rule_uses_shadow(true);
 int *raw_before=lp_uses(p->knowledge,before);
 do_post_process_c(oracle,l,is_long);
 expected=lp_uses(p->knowledge,raw_before);
 pp_rule_uses_shadow(shadow);free(before);free(raw_before);
 if(l->sent->lisp_post_process_error){free(expected);post_process_free(oracle);post_process_clear(p);return;}
}
 pp_stats[1]++;if(lisp_pp_domain(p,l,is_long)<0)l->sent->lisp_post_process_error=true;
 if(oracle) {
  if(!l->sent->lisp_post_process_error && !pp_context_materialize(p))l->sent->lisp_post_process_error=true;
  if(!l->sent->lisp_post_process_error)post_process_materialize(p,l);
  int *actual=lp_uses(p->knowledge,NULL);if(!actual)l->sent->lisp_post_process_error=true;size_t n=0;for(int g=0;g<4;g++)n+=lp_nrules(p->knowledge,g);
  if(!l->sent->lisp_post_process_error) {
   if(!lp_same_pp(p,oracle) || memcmp(expected,actual,n*sizeof(int))) {pp_stats[5]++;l->sent->lisp_post_process_error=true;prt_error("Lisp post-processing domains, rules or state differ from C\n");}
   else {pp_stats[4]++;pp_stats[13]+=p->pp_data.N_domains;}
  }
  free(expected);free(actual);post_process_free(oracle);
 }
 if(l->sent->lisp_post_process_error)post_process_clear(p);
}
static void post_process_scan_linkage(Postprocessor *p,Linkage l) {
 if(!p)return;if(!lisp_pp_scan){if(!pp_rules_refresh(p->knowledge)){l->sent->lisp_post_process_error=true;return;}if(!pp_context_materialize(p)){l->sent->lisp_post_process_error=true;return;}post_process_scan_linkage_c(p,l);return;}
 pp_stats[2]++;if(lisp_pp_scan(p,l)<0)l->sent->lisp_post_process_error=true;
}
void post_process_lkgs(Sentence s,Parse_Options o) {
 if(!lg_so_sentence_action(s,2))return;
 if((!lisp_pp_all || pp_verify) && !lg_lk_reader_all(s))return; /* L-2.15a, L-2.15e */
 if(!lisp_pp_all) {pp_stats[17]++;post_process_lkgs_c(s,o);for(size_t i=0;i<s->num_linkages_alloced;i++)lg_lk_action(&s->lnkages[i],3);return;}
 pp_stats[3]++;if(lisp_pp_all(s,o)<0)s->lisp_post_process_error=true;
}
static void linkage_set_domain_names(Postprocessor *p,Linkage l) {
 if((!lisp_pp_names || pp_verify) && !lg_lk_reader(l))return; /* L-2.15a, L-2.15e */
 if(!lisp_pp_names){if(!pp_context_materialize(p)){l->sent->lisp_post_process_error=true;return;}if(post_process_materialize(p,l))linkage_set_domain_names_c(p,l);return;}
 struct Linkage_s oracle=*l;
 if(pp_verify){if(!post_process_materialize(p,l))return;oracle.pp_domains=NULL;oracle.lisp_pp_names_id=0;linkage_set_domain_names_c(p,&oracle);}
 pp_stats[12]++;if(lisp_pp_names(p,l)<0){l->sent->lisp_post_process_error=true;linkage_free_pp_domains(l);}
 if(pp_verify) {
  if(!l->sent->lisp_post_process_error)pp_names_materialize(l,true);
  bool same=!l->sent->lisp_post_process_error && ((!oracle.pp_domains)==(!l->pp_domains));
  if(same && oracle.pp_domains)for(size_t i=0;i<l->num_links && same;i++) {
   PP_domains *a=&l->pp_domains[i],*b=&oracle.pp_domains[i];same=a->num_domains==b->num_domains;
   for(int j=0;j<a->num_domains && same;j++)same=!strcmp(a->domain_name[j],b->domain_name[j]);
  }
  if(!same && !l->sent->lisp_post_process_error){pp_stats[5]++;l->sent->lisp_post_process_error=true;prt_error("Lisp domain names differ from C\n");}
  else if(same) pp_stats[14]++;
  linkage_free_pp_domains(&oracle);
 }

}
#define LP_API(ret,name,args) link_public_api(ret) name args;ret name args
LP_API(void,lg_set_post_process,(lg_pp_domain_fn d,lg_pp_scan_fn s,lg_pp_all_fn a,lg_pp_names_fn n,lg_pp_release_fn r)) {lisp_pp_domain=d;lisp_pp_scan=s;lisp_pp_all=a;lisp_pp_names=n;lisp_pp_release=r;}
LP_API(void,lg_pp_storage_callbacks,(lg_pp_names_fn export,lg_pp_release_fn clear,int native)) {lisp_pp_export=export;lisp_pp_clear=clear;native_pp_storage=!!native;}
LP_API(void,lg_pp_native_begin,(Postprocessor *p)) {
 PP_data *d=&p->pp_data;post_process_free_data(d);
 free(d->word_links);free(d->visited);free(d->domain_array);memset(d,0,sizeof(*d));
}
LP_API(size_t,lg_pp_storage_records,(Postprocessor *p)) {return p->pp_data.wowlen+p->pp_data.vlength+p->pp_data.domlen;}
LP_API(void,lg_pp_context_callback,(lg_pp_context_fn f)) {lisp_pp_context=f;}
LP_API(int,lg_pp_context_native,(Postprocessor *p)) {return p->native_context;}
LP_API(void,lg_pp_context_drop,(Postprocessor *p)) {
 if(p->native_context){pp_context_drop(p);p->q_pruned_rules=false;p->n_global_rules_firing=0;p->n_local_rules_firing=0;p->violation=NULL;}
}
LP_API(void,lg_pp_scalar_callback,(lg_pp_scalar_fn f)) {lisp_pp_scalar=f;}
LP_API(void,lg_pp_fields_view,(Postprocessor *p,int pruned,int global,int local,int present,const char *message)) {
 p->q_pruned_rules=!!pruned;p->n_global_rules_firing=global;p->n_local_rules_firing=local;
 p->violation=present?string_set_add(message,p->string_set):NULL;
}
LP_API(int,lg_pp_context_raw,(Postprocessor *p,int field)) {return pp_context_raw(p,field);}
LP_API(void,lg_pp_context_view,(Postprocessor *p)) {pp_context_drop(p);pp_context_view(p);}
LP_API(void,lg_pp_context_name,(Postprocessor *p,int active,const char *name)) {
 pp_linkset_add(active?p->set_of_links_in_an_active_rule:p->set_of_links_of_sentence,string_set_add(name,p->string_set));
}
LP_API(unsigned int,lg_pp_context_records,(Postprocessor *p)) {
 return !!p->set_of_links_of_sentence+!!p->set_of_links_in_an_active_rule+!!p->relevant_contains_one_rules+!!p->relevant_contains_none_rules;
}
LP_API(bool,lg_pp_verifying,(void)) {return pp_verify;}
LP_API(void,lg_pp_note,(int n)) {pp_stats[n]++;}
LP_API(void,lg_pp_verify,(int on)) {pp_verify=!!on;}
LP_API(void,lg_pp_reset_stats,(void)) {memset(pp_stats,0,sizeof(pp_stats));}
LP_API(uint64_t,lg_pp_stat,(int i)) {return pp_stats[i];}
LP_API(void,lg_pp_fail,(Linkage l)) {l->sent->lisp_post_process_error=true;}
LP_API(void,lg_pp_fail_sent,(Sentence s)) {s->lisp_post_process_error=true;}
LP_API(int,lg_pp_failed,(Sentence s)) {return s->lisp_post_process_error;}
LP_API(pp_linkset *,lg_pp_kset,(Postprocessor *p,int i)) {
 pp_knowledge *k=p->knowledge;if(!pp_rules_materialize(k))return NULL;switch(i){case 0:return k->domain_starter_links;case 1:return k->urfl_domain_starter_links;case 2:return k->urfl_only_domain_starter_links;case 3:return k->domain_contains_links;case 4:return k->must_form_a_cycle_links;case 5:return k->restricted_links;case 6:return k->ignore_these_links;case 7:return k->left_domain_starter_links;default:abort();}
}
LP_API(unsigned int,lg_pp_rule_count,(Postprocessor *p,int g)) {return lp_nrules(p->knowledge,g);}
LP_API(const char *,lg_pp_rule_string,(Postprocessor *p,int g,int i,int f)) {if(!pp_rules_materialize(p->knowledge))return NULL;pp_rule *r=&lp_rules(p->knowledge,g)[i];return f?r->msg:r->selector;}
LP_API(const char *,lg_pp_rule_pattern,(Postprocessor *p,int g,int i,int j)) {if(!pp_rules_materialize(p->knowledge))return NULL;pp_rule *r=&lp_rules(p->knowledge,g)[i];return r->link_array?r->link_array[j]:NULL;}
LP_API(pp_linkset *,lg_pp_rule_set,(Postprocessor *p,int g,int i)) {return pp_rules_materialize(p->knowledge)?lp_rules(p->knowledge,g)[i].link_set:NULL;}
LP_API(int,lg_pp_rule_domain,(Postprocessor *p,int g,int i)) {return pp_rules_domain(p->knowledge,g,i);}
LP_API(int,lg_pp_rule_used,(Postprocessor *p,int g,int i)) {return pp_rule_use_add(p->knowledge,g,i)?0:-1;}
LP_API(pp_knowledge *,lg_pp_rule_uses_knowledge,(Postprocessor *p)) {return p->knowledge;}
LP_API(unsigned int,lg_pp_start_count,(Postprocessor *p)) {return pp_start_count(p->knowledge);}
LP_API(const char *,lg_pp_start_name,(Postprocessor *p,int i)) {return pp_start_name(p->knowledge,i);}
LP_API(int,lg_pp_start_type,(Postprocessor *p,int i)) {return pp_start_type(p->knowledge,i);}
LP_API(pp_linkset *,lg_pp_seen,(Postprocessor *p)) {return p->set_of_links_of_sentence;}
LP_API(int,lg_pp_context,(Postprocessor *p,int f)) {return pp_context_value(p,f);}
LP_API(void,lg_pp_pruned,(Postprocessor *p)) {p->q_pruned_rules=true;}
LP_API(int,lg_pp_relevant,(Postprocessor *p,int kind,int i)) {return (kind?p->relevant_contains_none_rules:p->relevant_contains_one_rules)[i];}
LP_API(void,lg_pp_relevant_set,(Postprocessor *p,int kind,int i,int n)) {(kind?p->relevant_contains_none_rules:p->relevant_contains_one_rules)[i]=n;}
LP_API(void,lg_pp_active,(Postprocessor *p,int g,int i)) {pp_linkset_add(p->set_of_links_in_an_active_rule,lp_rules(p->knowledge,g)[i].selector);}
LP_API(void,lg_pp_scan_add,(Postprocessor *p,Linkage l,int i)) {lg_lk_views(l);pp_linkset_add(p->set_of_links_of_sentence,l->link_array[i].link_name);}
LP_API(Sentence,lg_pp_sentence,(Linkage l)) {return l->sent;}
LP_API(int,lg_pp_link_end,(Linkage l,int i,int dir)) {lg_lk_views(l);return dir?l->link_array[i].rw:l->link_array[i].lw;}
LP_API(const char *,lg_pp_link_name,(Linkage l,int i)) {lg_lk_views(l);return l->link_array[i].link_name;}
LP_API(Connector *,lg_pp_link_connector,(Linkage l,int i,int dir)) {lg_lk_views(l);return dir?l->link_array[i].rc:l->link_array[i].lc;}
LP_API(Disjunct *,lg_pp_disjunct,(Linkage l,int w)) {lg_lk_views(l);return l->chosen_disjuncts[w];}
LP_API(const char *,lg_pp_word_string,(Disjunct *d)) {return d->word_string;}
LP_API(float,lg_pp_disjunct_cost,(Disjunct *d)) {return d->is_category?d->category[0].cost:d->cost;}
LP_API(int64_t,lg_pp_lget,(Linkage l,int f)) {switch(f){case 0:return l->num_words;case 1:return l->num_links;case 2:return l->lifo.N_violations;case 3:return l->lifo.unused_word_cost;case 4:return l->lifo.link_cost;case 5:return l->lifo.index;case 6:return l->dupe;case 7:return l->is_sent_long;default:abort();}}
LP_API(void,lg_pp_lset,(Linkage l,int f,int v)) {switch(f){case 2:l->lifo.N_violations=v;break;case 3:l->lifo.unused_word_cost=v;break;case 4:l->lifo.link_cost=v;break;case 6:l->dupe=!!v;break;default:abort();}}
LP_API(float,lg_pp_cost,(Linkage l)) {return l->lifo.disjunct_cost;}
LP_API(void,lg_pp_cost_set,(Linkage l,float v)) {l->lifo.disjunct_cost=v;}
LP_API(int64_t,lg_pp_sget,(Sentence s,int f)) {if(s->native_sentence && f<7){static const int map[]={2,4,3,1,0,6,7};return lg_so_sentence_get(s,map[f]);}switch(f){case 0:return s->num_linkages_alloced;case 1:return s->num_valid_linkages;case 2:return s->num_linkages_post_processed;case 3:return s->num_linkages_found;case 4:return s->length;case 5:return s->overflowed;case 6:return s->rand_state;case 7:return s->dict->shuffle_linkages;default:abort();}}
LP_API(void,lg_pp_sset,(Sentence s,int f,int64_t v)) {switch(f){case 0:s->num_linkages_alloced=v;break;case 1:s->num_valid_linkages=v;break;case 2:s->num_linkages_post_processed=v;break;default:abort();}static const int map[]={2,4,3};lg_so_sentence_changed(s,map[f]);}
LP_API(Postprocessor *,lg_pp_processor,(Sentence s)) {return s->postprocessor;}
LP_API(Linkage,lg_pp_linkage,(Sentence s,unsigned int i)) {return &s->lnkages[i];}
LP_API(int,lg_pp_twopass,(Parse_Options o)) {return o->twopass_length;}
LP_API(int,lg_pp_limit,(Parse_Options o)) {return o->linkage_limit;}
LP_API(int,lg_pp_resources,(Parse_Options o)) {return resources_exhausted(o->resources);}
LP_API(void,lg_pp_violation,(Linkage l,Postprocessor *p,int timeout)) {l->lifo.N_violations++;if(!l->lifo.pp_violation_msg)l->lifo.pp_violation_msg=timeout?"Timeout during postprocessing":p->violation;}
LP_API(void,lg_pp_native_violation,(Linkage l,Postprocessor *p,int timeout,int present,const char *message)) {
 l->lifo.N_violations++;
 if(!l->lifo.pp_violation_msg)l->lifo.pp_violation_msg=timeout?"Timeout during postprocessing":(present?string_set_add(message,p->string_set):NULL);
}
LP_API(void,lg_pp_free_data,(Postprocessor *p)) {post_process_clear(p);}
LP_API(void,lg_pp_finish,(Postprocessor *p,int code,int g,int i)) {if(code==-1)p->n_global_rules_firing++;if(code==1)p->n_local_rules_firing++;p->violation=g<0?NULL:lp_rules(p->knowledge,g)[i].msg;}
LP_API(void,lg_pp_output_begin,(Postprocessor *p,Linkage l,unsigned int nd)) {
 PP_data *d=&p->pp_data;post_process_free_data(d);d->num_words=l->num_words;
 if(d->wowlen<=d->num_words){d->wowlen+=d->num_words;d->word_links=realloc(d->word_links,d->wowlen*sizeof(*d->word_links));}
 memset(d->word_links,0,d->wowlen*sizeof(*d->word_links));
 if(d->vlength<=d->num_words){d->vlength+=d->num_words;d->visited=realloc(d->visited,d->vlength*sizeof(bool));}
 memset(d->visited,0,d->num_words*sizeof(bool));
 if(d->domlen<nd){d->domlen=nd+16;d->domain_array=realloc(d->domain_array,d->domlen*sizeof(Domain));}
 if(d->domlen)memset(d->domain_array,0,d->domlen*sizeof(Domain));d->N_domains=nd;
}
LP_API(void,lg_pp_output_edge,(Postprocessor *p,int w,int link,int other)) {List_o_links *n=malloc(sizeof(*n));*n=(List_o_links){link,other,p->pp_data.word_links[w]};p->pp_data.word_links[w]=n;}
LP_API(void,lg_pp_output_ignore,(Postprocessor *p,int link,int other)) {List_o_links *n=malloc(sizeof(*n));*n=(List_o_links){link,other,p->pp_data.links_to_ignore};p->pp_data.links_to_ignore=n;}
LP_API(void,lg_pp_output_domain,(Postprocessor *p,Linkage l,int i,int start,int type)) {Domain *d=&p->pp_data.domain_array[i];d->string=l->link_array[start].link_name;d->start_link=start;d->type=type;}
LP_API(void,lg_pp_output_member,(Postprocessor *p,int i,int link)) {Domain *d=&p->pp_data.domain_array[i];List_o_links *n=calloc(1,sizeof(*n));n->link=link;n->next=d->lol;d->lol=n;d->size++;}
LP_API(void,lg_pp_output_parent,(Postprocessor *p,int i,int parent)) {p->pp_data.domain_array[i].parent=parent<0?NULL:&p->pp_data.domain_array[parent];}
LP_API(void,lg_pp_output_child,(Postprocessor *p,int i,int link)) {Domain *d=&p->pp_data.domain_array[i];DTreeLeaf *n=malloc(sizeof(*n));*n=(DTreeLeaf){d,d->child,link};d->child=n;}
LP_API(void,lg_pp_output_visited,(Postprocessor *p,int w,int value)) {p->pp_data.visited[w]=!!value;}
LP_API(unsigned int,lg_pp_domain_count,(Postprocessor *p)) {return p->pp_data.N_domains;}
LP_API(int,lg_pp_domain_type,(Postprocessor *p,int i)) {return (unsigned char)p->pp_data.domain_array[i].type;}
LP_API(List_o_links *,lg_pp_domain_members,(Postprocessor *p,int i)) {return p->pp_data.domain_array[i].lol;}
LP_API(List_o_links *,lg_pp_lol_next,(List_o_links *p)) {return p->next;}
LP_API(unsigned int,lg_pp_lol_link,(List_o_links *p)) {return p->link;}
LP_API(void,lg_pp_names_callbacks,(lg_pp_names_export_fn export,lg_pp_names_release_fn release)) {lisp_pp_names_export=export;lisp_pp_names_release=release;}
LP_API(uint64_t,lg_pp_names_id,(Linkage l)) {return l->lisp_pp_names_id;}
LP_API(void,lg_pp_names_set_id,(Linkage l,uint64_t id)) {l->lisp_pp_names_id=id;}
LP_API(void,lg_pp_names_view_reset,(Linkage l)) {free_pp_names_view(l);}
LP_API(unsigned int,lg_pp_names_view_records,(Linkage l)) {
 if(!l->pp_domains)return 0;
 unsigned int n=1;for(size_t i=0;i<l->num_links;i++)n+=!!l->pp_domains[i].domain_name;
 return n;
}
/* Exercise relocation without duplicating ownership or freeing link arrays. */
LP_API(int,lg_pp_names_test_relocate,(Linkage l)) {
 struct Linkage_s *moved=malloc(sizeof(*moved));*moved=*l;
 l->pp_domains=NULL;l->lisp_pp_names_id=0;
 int n=linkage_get_link_num_domains(moved,0);
 *l=*moved;free(moved);return n;
}
LP_API(int,lg_pp_names_begin,(Linkage l)) {if(l->pp_domains)return -1;l->pp_domains=calloc(l->num_links,sizeof(PP_domains));return 0;}
LP_API(void,lg_pp_name_add,(Postprocessor *p,Linkage l,int link,int type)) {PP_domains *d=&l->pp_domains[link];d->domain_name=realloc(d->domain_name,(d->num_domains+1)*sizeof(char *));char s[2]={(char)type,0};d->domain_name[d->num_domains++]=string_set_add(s,p->string_set);}
LP_API(void,lg_pp_linkage_free,(Sentence s,int i)) {free_linkage(&s->lnkages[i]);}
LP_API(void,lg_pp_linkage_move,(Sentence s,unsigned int target,unsigned int source,unsigned int n)) {memmove(&s->lnkages[target],&s->lnkages[source],n*sizeof(struct Linkage_s));}
#undef LP_API
link_public_api(unsigned int) lg_pp_seen_population(Postprocessor *p);
unsigned int lg_pp_seen_population(Postprocessor *p) {return pp_linkset_population(p->set_of_links_of_sentence);}
link_public_api(void) lg_pp_scan(Postprocessor *p,Linkage l);
void lg_pp_scan(Postprocessor *p,Linkage l) {post_process_scan_linkage(p,l);}
link_public_api(const char *) lg_pp_connector_name(Connector *c);
const char *lg_pp_connector_name(Connector *c) {return connector_string(c);}
link_public_api(void) lg_pp_test_twopass(Parse_Options o,int n);
void lg_pp_test_twopass(Parse_Options o,int n) {o->twopass_length=n;lg_so_option_changed(o,9);}
/* qsort moves the existing storage layout; Lisp supplies the comparator. */
link_public_api(Domain *) lg_pp_order_new(int n);
Domain *lg_pp_order_new(int n) {return calloc(n?n:1,sizeof(Domain));}
link_public_api(void) lg_pp_order_set(Domain *a,int i,int size);
void lg_pp_order_set(Domain *a,int i,int size) {a[i].size=size;a[i].start_link=i;}
link_public_api(int) lg_pp_order_size(Domain *a);
int lg_pp_order_size(Domain *a) {return a->size;}
link_public_api(void) lg_pp_order_sort(Domain *a,int n,int (*fn)(const void *,const void *));
void lg_pp_order_sort(Domain *a,int n,int (*fn)(const void *,const void *)) {lg_qsort(a,n,sizeof(Domain),fn);}
link_public_api(int) lg_pp_order_index(Domain *a,int i);
int lg_pp_order_index(Domain *a,int i) {return a[i].start_link;}
link_public_api(void) lg_pp_order_free(Domain *a);
void lg_pp_order_free(Domain *a) {free(a);}

/* Small independent graphs exercise all four domain traversals and rule
 * families even when a corpus has no examples of a particular rule. */
typedef struct {
 pp_knowledge knowledge;
 struct Sentence_s sentence;
 struct Linkage_s linkage;
 Postprocessor *pp;
 pp_linkset *sets[8];
 StartingLinkAndDomain starts[2];
 pp_rule rules[4][2];
 const char *patterns[2];
 Link links[8];
} PP_fixture;
link_public_api(PP_fixture *) lg_pp_fixture_new(int mode,int rule,int variant);
PP_fixture *lg_pp_fixture_new(int mode,int rule,int variant) {
 PP_fixture *f=calloc(1,sizeof(*f));pp_knowledge *k=&f->knowledge;
 for(int i=0;i<8;i++)f->sets[i]=pp_linkset_open(8);
 k->domain_starter_links=f->sets[0];k->urfl_domain_starter_links=f->sets[1];
 k->urfl_only_domain_starter_links=f->sets[2];k->domain_contains_links=f->sets[3];
 k->must_form_a_cycle_links=f->sets[4];k->restricted_links=f->sets[5];
 k->ignore_these_links=f->sets[6];k->left_domain_starter_links=f->sets[7];
 pp_linkset_add(f->sets[mode==3?7:mode],"S");
 if(variant&1)pp_linkset_add(f->sets[3],"S");
 if(variant&2)pp_linkset_add(f->sets[5],"B");
 if(variant&4)pp_linkset_add(f->sets[6],"I");
 f->starts[0]=(StartingLinkAndDomain){"S",'s'};f->starts[1].domain=-1;
 k->starting_link_lookup_table=f->starts;k->nStartingLinks=1;
 k->contains_one_rules=f->rules[0];k->contains_none_rules=f->rules[1];
 k->form_a_cycle_rules=f->rules[2];k->bounded_rules=f->rules[3];
 if(rule>=0) {
  int g=rule<=1?0:rule-1;pp_rule *r=&f->rules[g][0];
  r->selector="A";r->msg="fixture rule rejected";r->domain='s';
  const char *pattern=rule==0?"MISSING":rule==1?"C":rule==2?"B":"I";
  r->link_set=pp_linkset_open(8);pp_linkset_add(r->link_set,pattern);
  f->patterns[0]=pattern;r->link_array=f->patterns;
  if(g==0)k->n_contains_one_rules=1;if(g==1)k->n_contains_none_rules=1;
  if(g==2)k->n_form_a_cycle_rules=1;if(g==3)k->n_bounded_rules=1;
 }
 const char *names[]={"S","A","B","C","T","X","I","U"};
 int left[]={2,3,1,0,2,4,0,3},right[]={4,4,3,1,3,5,5,5};
 for(int i=0;i<8;i++){f->links[i].lw=left[i];f->links[i].rw=right[i];f->links[i].link_name=names[i];}
 /* Include accepted and rejected cases for every local rule family. */
 if((variant&8) && rule==2)f->links[2].link_name="Z";
 if((variant&8) && rule==3){f->links[3].lw=1;f->links[3].rw=3;}
 if((variant&8) && rule==4){f->links[2].lw=2;f->links[3].lw=2;f->links[3].rw=3;f->links[6].lw=2;}
 f->linkage.sent=&f->sentence;f->linkage.num_words=6;f->linkage.num_links=(variant&8)?8:7;f->linkage.link_array=f->links;
 pp_rule_uses_init(k);f->pp=post_process_new(k);return f;
}
link_public_api(Linkage) lg_pp_fixture_linkage(PP_fixture *f);
Linkage lg_pp_fixture_linkage(PP_fixture *f) {return &f->linkage;}
link_public_api(Postprocessor *) lg_pp_fixture_processor(PP_fixture *f);
Postprocessor *lg_pp_fixture_processor(PP_fixture *f) {return f->pp;}
link_public_api(int) lg_pp_fixture_run(PP_fixture *f,int twopass);
int lg_pp_fixture_run(PP_fixture *f,int twopass) {
 if(twopass)post_process_scan_linkage(f->pp,&f->linkage);
 do_post_process(f->pp,&f->linkage,!!twopass);
 if(f->sentence.lisp_post_process_error)return -1;
 linkage_set_domain_names(f->pp,&f->linkage);
 int rejected=pp_context_value(f->pp,3);
 if(rejected<0)f->sentence.lisp_post_process_error=true;
 return f->sentence.lisp_post_process_error?-1:(rejected?1:0);
}
link_public_api(void) lg_pp_fixture_free(PP_fixture *f);
void lg_pp_fixture_free(PP_fixture *f) {
 linkage_free_pp_domains(&f->linkage);post_process_free(f->pp);pp_rule_uses_release(&f->knowledge);
 for(int i=0;i<8;i++)pp_linkset_close(f->sets[i]);
 for(int g=0;g<4;g++)if(f->rules[g][0].link_set)pp_linkset_close(f->rules[g][0].link_set);
 free(f);
}
