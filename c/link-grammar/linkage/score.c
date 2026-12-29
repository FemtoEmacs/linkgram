/*************************************************************************/
/* Copyright (c) 2004                                                    */
/* Daniel Sleator, David Temperley, and John Lafferty                    */
/* Copyright (c) 2012, 2014 Linas Vepstas                                */
/* All rights reserved                                                   */
/*                                                                       */
/* Use of the link grammar parsing system is subject to the terms of the */
/* license set forth in the LICENSE file included with this software.    */
/* This license allows free redistribution and use in source and binary  */
/* forms, with or without modification, subject to certain conditions.   */
/*                                                                       */
/*************************************************************************/

#include <stdarg.h>
#include "api-structures.h" // Needed for Parse_Options
#include "disjunct-utils.h" // Needed for Disjunct
#include "linkage.h"
#include "native-disjunct-data.h"
#include "score.h"
#include "native-linkage-data.h"
#include "post-process/post-process.h"

/**
 * This function defines the cost of a link as a function of its length.
 */
static inline int cost_for_length(int length)
{
	return length-1;
}

/**
 * Computes the cost of the current parse of the current sentence,
 * due to the length of the links.
 */
static size_t compute_link_cost(Linkage lkg)
{
	size_t lcost, i;
	lcost =  0;
	for (i = 0; i < lkg->num_links; i++)
	{
		lcost += cost_for_length(lkg->link_array[i].rw - lkg->link_array[i].lw);
	}
	return lcost;
}

static int unused_word_cost(Linkage lkg)
{
	int lcost;
	size_t i;
	lcost =  0;
	for (i = 0; i < lkg->num_words; i++)
		lcost += (lkg->chosen_disjuncts[i] == NULL);
	return lcost;
}

/**
 * Computes the cost of the current parse of the current sentence
 * due to the cost of the chosen disjuncts.
 */
static float compute_disjunct_cost(Linkage lkg)
{
	size_t i;
	float lcost;
	lcost =  0.0;
	for (i = 0; i < lkg->num_words; i++)
	{
		Disjunct * dj = lkg->chosen_disjuncts[i];
		if (dj != NULL)
			lcost += dj->is_category ? dj->category[0].cost : dj->cost;
	}
	return lcost;
}

/** Assign parse score (cost) to linkage, used for parse ranking. */
static void linkage_score_c(Linkage lkg, Parse_Options opts)
{
	lkg->lifo.unused_word_cost = unused_word_cost(lkg);
	lkg->lifo.disjunct_cost = compute_disjunct_cost(lkg);
	lkg->lifo.link_cost = compute_link_cost(lkg);
}

typedef int (*lg_pp_score_fn)(Linkage,Parse_Options);
static lg_pp_score_fn lisp_pp_score;
link_public_api(void) lg_set_pp_score(lg_pp_score_fn);
void lg_set_pp_score(lg_pp_score_fn f) {lisp_pp_score=f;}
void linkage_score(Linkage l,Parse_Options o) {
 if((!lisp_pp_score || lg_pp_verifying()) && !lg_lk_reader(l))return; /* L-2.15a, L-2.15e */
 if(!lisp_pp_score) {if(!lg_lk_action(l,1))return;lg_pp_note(15);linkage_score_c(l,o);lg_lk_action(l,3);return;}
 struct Linkage_s expected;
 if(lg_pp_verifying()) {expected=*l;linkage_score_c(&expected,o);}
 lg_pp_note(6);if(lisp_pp_score(l,o)<0)l->sent->lisp_post_process_error=true;
 if(lg_pp_verifying() && !l->sent->lisp_post_process_error) {
  if(l->lifo.unused_word_cost!=expected.lifo.unused_word_cost || l->lifo.link_cost!=expected.lifo.link_cost ||
     memcmp(&l->lifo.disjunct_cost,&expected.lifo.disjunct_cost,sizeof(float))) {
   lg_pp_note(5);l->sent->lisp_post_process_error=true;prt_error("Lisp linkage score differs from C\n");
  } else lg_pp_note(7);
 }
}
