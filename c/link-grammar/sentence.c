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
#include "native-sentence-data.h"
#include "native-token-data.h"
#include "dict-common/dict-common.h"
#include "dict-common/dict-utils.h"
#include "disjunct-utils.h"             // free_sentence_disjuncts
#include "linkage/linkage.h"
#include "parse/histogram.h"            // PARSE_NUM_OVERFLOW
#include "parse/parse.h"
#include "post-process/post-process.h"  // post_process_new
#include "prepare/exprune.h"
#include "resources.h"
#include "sat-solver/sat-encoder.h"
#include "tokenize/lookup-exprs.h"
#include "tokenize/tokenize.h"
#include "tokenize/wordgraph.h"         // wordgraph_delete
#include "tokenize/word-structures.h"   // Word_struct

/***************************************************************
*
* Routines for creating destroying and processing Sentences
*
****************************************************************/

/* From options.c */
extern unsigned int global_rand_state;

Sentence sentence_create(const char *input_string, Dictionary dict)
{
	Sentence sent;

	sent = (Sentence) malloc(sizeof(struct Sentence_s));
	memset(sent, 0, sizeof(struct Sentence_s));

	sent->dict = dict;
	sent->string_set = string_set_create();
	sent->rand_state = global_rand_state;
	sent->Exp_pool = pool_new(__func__, "Exp", /*num_elements*/4096,
	                             sizeof(Exp), /*zero_out*/false,
	                             /*align*/false, /*exact*/false);
	sent->X_node_pool = pool_new(__func__, "X_node", /*num_elements*/256,
	                             sizeof(X_node), /*zero_out*/false,
	                             /*align*/false, /*exact*/false);

	sent->postprocessor = post_process_new(dict->base_knowledge);

	/* Make a copy of the input */
	sent->orig_sentence = string_set_add(input_string, sent->string_set);

	/* Set the minimum length for tracon sharing.
	 * In that case a tracon list is produced for the pruning step,
	 * and disjunct/connector packing is done too. */
	if (IS_GENERATION(dict))
		sent->min_len_encoding = 0;
	else
		sent->min_len_encoding = SENTENCE_MIN_LENGTH_TRAILING_HASH;
	const char *min_len_encoding = test_enabled("min-len-encoding");
	if (NULL != min_len_encoding)
		sent->min_len_encoding = atoi(min_len_encoding+1);

	/* Set the minimum length for pruning per null-count. */
	sent->min_len_multi_pruning = SENTENCE_MIN_LENGTH_MULTI_PRUNING;
	const char *min_len_multi_pruning = test_enabled("len-multi-pruning");
	if (NULL != min_len_multi_pruning)
		sent->min_len_multi_pruning = atoi(min_len_multi_pruning+1);

	if(!lg_so_sentence_new(sent)){sentence_delete(sent);return NULL;}
	return sent;
}

static int sentence_split_c(Sentence sent, Parse_Options opts)
{
	sent->dict->native_dictionary_error = false;
	if (!lg_md_publish(sent->dict)) return -1;
	/* 0 == global_rand_state denotes "repeatable rand".
	 * If non-zero, set it here so that anysplit can use it.
	 */
	if (false == opts->repeatable_rand && 0 == sent->rand_state)
	{
		if (0 == global_rand_state) global_rand_state = 42;
		sent->rand_state = global_rand_state;
	}

	/* Tokenize */
	if (!separate_sentence(sent, opts) || sent->dict->native_dictionary_error)
	{
		return -1;
	}

	Dictionary dict = sent->dict;
	if (!setup_dialect(dict, opts))
		return -4;

	/* Flatten the word graph created by separate_sentence() to a
	 * 2D-word-array which is compatible to the current parsers. */
	flatten_wordgraph(sent, opts);
	if (sent->lisp_tokenizer_error || sent->dict->native_dictionary_error) return -1;

	/* This may fail if UNKNOWN_WORD is needed, but is not defined in
	 * the dictionary. In that case, warnings for the unknown word were
	 * already printed. */
	if (!build_sentence_expressions(sent, opts) || sent->dict->native_dictionary_error)
	{
		err_ctxt ec = { sent };
		err_msgc(&ec, lg_Error,
			"Cannot parse sentence with unknown words!\n");

		return -2;
	}

	if (!lg_nt_adopt(sent)) return -1;
	if (verbosity >= D_USER_TIMES)
		prt_error("#### Finished tokenizing (%zu tokens)\n", sent->length);
	return 0;
}

void sentence_delete(Sentence sent)
{
	if (!sent) return;
	lg_so_sentence_action(sent,4);
	lg_nt_release(sent);
	sat_sentence_delete(sent);
	free_sentence_disjuncts(sent, /*categories_too*/true);
	free_words(sent);
	wordgraph_delete(sent);
	string_set_delete(sent->string_set);
	free_linkages(sent);
	post_process_free(sent->postprocessor);
	post_process_free(sent->constituent_pp);
	exp_stringify(NULL);
	free(sent->disjunct_used);

	global_rand_state = sent->rand_state;
	pool_delete(sent->Match_node_pool);
	pool_delete(sent->Table_tracon_pool);
	pool_delete(sent->wordvec_pool);
	pool_delete(sent->Exp_pool);
	pool_delete(sent->X_node_pool);

	/* Usually the memory pools created in build_disjuncts_for_exp() are
	 * deleted in build_sentence_disjuncts(). Delete them here in case
	 * build_disjuncts_for_exp() is directly called. */
	if (sent->Clause_pool != NULL)
	{
		pool_delete(sent->Clause_pool);
		pool_delete(sent->Tconnector_pool);
	}

	// This is a hack. Should just ask the backend to "do the right
	// thing".
	if (IS_SQL_DICT(sent->dict))
	{
#if 0 /* Cannot reuse in case a previous sentence is not deleted yet. */
		We could fix this by putting a use-count in the dict.
		condesc_reuse(sent->dict);
#endif
		pool_reuse(sent->dict->Exp_pool);
	}

	if (NULL != sent->wildcard_word_dc_memblock)
	{
		free_categories_from_disjunct_array(sent->wildcard_word_dc_memblock,
		                                    sent->wildcard_word_num_disjuncts);
		free(sent->wildcard_word_dc_memblock);
	}

	lg_so_sentence_release(sent);
	free(sent);
}

int sentence_length(Sentence sent)
{
	if(sent && sent->native_sentence)return lg_so_sentence_get(sent,0);

	if (!sent) return 0;
	return sent->length;
}

int sentence_null_count(Sentence sent)
{
	if(sent && sent->native_sentence)return lg_so_sentence_get(sent,5);

	if (!sent) return 0;
	return (int)sent->null_count;
}

int sentence_num_linkages_found(Sentence sent)
{
	if(sent && sent->native_sentence)return lg_so_sentence_get(sent,1);

	if (!sent) return 0;
	return sent->num_linkages_found;
}

int sentence_num_valid_linkages(Sentence sent)
{
	if(sent && sent->native_sentence)return lg_so_sentence_get(sent,4);

	if (!sent) return 0;
	return sent->num_valid_linkages;
}

int sentence_num_linkages_post_processed(Sentence sent)
{
	if(sent && sent->native_sentence)return lg_so_sentence_get(sent,3);

	if (!sent) return 0;
	return sent->num_linkages_post_processed;
}

int sentence_num_violations(Sentence sent, LinkageIdx i)
{
	if(sent && sent->native_sentence)return i>(unsigned int)(INT_MAX/3)||i>=(size_t)lg_so_sentence_get(sent,2)?0:lg_so_linkage_value(sent,i,0);
	if (!sent) return 0;

	if (!sent->lnkages) return 0;
	if (sent->num_linkages_alloced <= i) return 0; /* bounds check */
	return sent->lnkages[i].lifo.N_violations;
}

float sentence_disjunct_cost(Sentence sent, LinkageIdx i)
{
	if(sent && sent->native_sentence)return i>(unsigned int)(INT_MAX/3)||i>=(size_t)lg_so_sentence_get(sent,2)?0.0f:lg_so_linkage_cost(sent,i);
	if (!sent) return 0.0;

	if (!sent->lnkages) return 0.0;
	if (sent->num_linkages_alloced <= i) return 0.0; /* bounds check */
	return sent->lnkages[i].lifo.disjunct_cost;
}

int sentence_link_cost(Sentence sent, LinkageIdx i)
{
	if(sent && sent->native_sentence)return i>(unsigned int)(INT_MAX/3)||i>=(size_t)lg_so_sentence_get(sent,2)?0:lg_so_linkage_value(sent,i,2);
	if (!sent) return 0;

	if (!sent->lnkages) return 0;
	if (sent->num_linkages_alloced <= i) return 0; /* bounds check */
	return sent->lnkages[i].lifo.link_cost;
}

static int sentence_parse_c(Sentence sent, Parse_Options opts)
{
	sent->lisp_post_process_error = false;
	sent->lisp_extraction_error = false;
	sent->lisp_fast_match_error = false;
	sent->lisp_count_error = false;
	sent->lisp_power_prune_error = false;
	Dictionary dict = sent->dict;
	if (IS_GENERATION(dict))
	{
#if USE_SAT_SOLVER
		if (opts->use_sat_solver)
		{
			prt_error("Error: Cannot use the SAT parser in generation mode\n");
			return -3;
		}
#endif
		if (opts->max_null_count > 0)
		{
			prt_error("Error: Cannot parse with nulls in generation mode\n");
			return -3;
		}
	}

	if (opts->disjunct_cost == UNINITIALIZED_MAX_DISJUNCT_COST)
		opts->disjunct_cost = dict->default_max_disjunct_cost;

	if (opts->max_disjuncts == UNINITIALIZED_MAX_DISJUNCTS)
		opts->max_disjuncts = dict->default_max_disjuncts;

	sent->num_valid_linkages = 0;
	if (sent->lisp_tokenizer_error) return -1;
	if (sent->length && dict->native_dictionary_error) return -1;

	/* If the sentence has not yet been split, do so now.
	 * This is for backwards compatibility, for existing programs
	 * that do not explicitly call the splitter.
	 */
	if (0 == sent->length)
	{
		int rc = sentence_split(sent, opts);
		if (rc) return -1;
	}
	else
	{
		/* During a panic parse, we enter here a second time, with leftover
		 * garbage. Free it. We really should make the code that is panicking
		 * do this free, but right now, they have no API for it, so we do it
		 * as a favor. XXX FIXME someday. */
		free_sentence_disjuncts(sent, /*categories_too*/true);
	}

	/* Check for bad sentence length */
	if (MAX_SENTENCE <= sent->length)
	{
		prt_error("Error: sentence too long, contains more than %d words\n",
			MAX_SENTENCE);
		return -2;
	}

	resources_reset(opts->resources);

	/* Expressions were set up during the tokenize stage.
	 * Prune them, and then parse.
	 */
	if (!expression_prune_prepare(sent, opts)) return -3;
	print_time(opts, "Finished expression pruning");

#if USE_SAT_SOLVER
	if (opts->use_sat_solver)
	{
		sat_parse(sent, opts);
	}
	else
#endif
	{
		classic_parse(sent, opts);
	}
	if (sent->lisp_power_prune_error || sent->lisp_count_error || sent->lisp_fast_match_error || sent->lisp_extraction_error || sent->lisp_post_process_error) return -3;
	print_time(opts, "Finished parse");

	if ((verbosity > 0) && !IS_GENERATION(sent->dict) &&
	   (PARSE_NUM_OVERFLOW < sent->num_linkages_found))
	{
		prt_error("Warning: Combinatorial explosion! nulls=%u cnt=%d\n"
			"Consider retrying the parse with the max allowed disjunct cost set lower.\n"
			"At the command line, use !cost-max\n",
			sent->null_count, sent->num_linkages_found);
	}
	return sent->num_valid_linkages;
}

int sentence_split(Sentence s,Parse_Options o){if(!s||!o)return -1;if(s->native_sentence)return lg_so_split(s,o);lg_so_option_publish(o);return o->native_option_error?-1:sentence_split_c(s,o);}
int sentence_parse(Sentence s,Parse_Options o){
 if(!s||!o)return -3;if(s->native_sentence)return lg_so_parse(s,o);
 lg_so_option_publish(o);if(o->native_option_error)return -3;
 int code=sentence_parse_c(s,o);if(o->native_option_error)return -3;
 lg_so_option_changed(o,1);lg_so_option_changed(o,16);return code;
}
link_public_api(int) lg_so_parse_c(Sentence,Parse_Options);
int lg_so_parse_c(Sentence s,Parse_Options o){
 bool sn=s->native_sentence,on=o->native_options;Resources r=o->resources;Parse_Options ro=r->native_option;
 if(sn && !lg_so_sentence_action(s,1))return -3;
 if(on){lg_so_option_publish(o);if(o->native_option_error)return -3;}
 s->native_sentence=false;o->native_options=false;r->native_option=NULL;
 bool old_shadow=lg_so_rand_shadow(true);int code=sentence_parse_c(s,o);lg_so_rand_shadow(old_shadow);
 s->native_sentence=sn;o->native_options=on;r->native_option=ro;
 if(sn)lg_so_sentence_action(s,2);
 if(on){lg_so_option_changed(o,1);lg_so_option_changed(o,16);lg_so_resource(r,7);}
 return code;
}
link_public_api(int) lg_so_split_c(Sentence,Parse_Options);
int lg_so_split_c(Sentence s,Parse_Options o){return sentence_split_c(s,o);}
