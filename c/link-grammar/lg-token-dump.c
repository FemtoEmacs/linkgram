/*
 * lg-token-dump.c -- linkgram: a sentence's tokenization written out, to
 * compare the one Link Grammar's C tokenizer makes with the one the Lisp
 * tokenizer makes (src/tokenize.lisp, stage L-1.4).  New in linkgram; not
 * part of Link Grammar.
 *
 *   char *s = lg_tok_dump(sent);  ...  lg_tok_dump_free(s);
 *
 * After sentence_split(): every word of the Wordgraph, in the order they
 * were made, with its string, where it is in the sentence, its label,
 * morpheme type, status, tokenizing step, regex, the words it came from
 * and the words before and after it; then the words of the sentence as
 * the parser gets them (the flattened Wordgraph), each with its
 * alternatives, their Wordgraph words, and the dictionary entries found
 * for them.
 */

#include <stdio.h>
#include <string.h>

#include "api-structures.h"
#include "native-token-data.h"
#include "dict-common/dict-structures.h"
#include "print/print-util.h"
#include "tokenize/tok-structures.h"
#include "tokenize/word-structures.h"
#include "link-includes.h"

/* A compact, address-independent digest of every expression field the
 * disjunct builder reads. Include sibling order, dialect tags and costs. */
static uint64_t token_hash_int(uint64_t h, uint64_t n)
{
 for (int i=0;i<8;i++) {h=(h^(n&255))*UINT64_C(1099511628211);n>>=8;}
 return h;
}
static uint64_t token_exp_hash(uint64_t h, const Exp *e)
{
 if (!e) return token_hash_int(h,0);
 h=token_hash_int(h,e->type);
 uint32_t cost;memcpy(&cost,&e->cost,sizeof cost);h=token_hash_int(h,cost);
 if(e->type==CONNECTOR_type) {
  h=token_hash_int(h,e->dir);h=token_hash_int(h,e->multi);
  /* pos and farthest_word are workspace assigned by later stages. */
  const unsigned char *p=(const unsigned char *)e->condesc->more->string;
  do {h=(h^*p)*UINT64_C(1099511628211);} while(*p++);
 } else {
  h=token_hash_int(h,e->tag_type);if(e->tag_type!=Exptag_none) h=token_hash_int(h,e->tag_id);
  for(const Exp *c=e->operand_first;c;c=c->operand_next) h=token_exp_hash(h,c);
 }
 return token_hash_int(h,UINT64_MAX);
}

static long node(const Gword *w) { return (w == NULL) ? -1 : (long)w->node_num; }

static void put_list(dyn_str *s, const char *what, Gword **list)
{
	append_string(s, " %s(", what);
	if (list != NULL)
		for (Gword **w = list; *w != NULL; w++) append_string(s, " %ld", node(*w));
	dyn_strcat(s, ")");
}

link_public_api(char *) lg_tok_dump(Sentence sent);
char *lg_tok_dump(Sentence sent)
{
	lg_nt_word_views(sent); /* L-2.15g */
	dyn_str *s = dyn_str_new();
	const char *orig = sent->orig_sentence;

	for (const Gword *w = sent->wordgraph; w != NULL; w = w->chain_next)
	{
		append_string(s, "%zu \"%s\" [%ld,%ld) %s mt=%d st=%u ts=%d iu=%d sc=%zu re=%s u=%ld a=%ld",
		              w->node_num, w->subword,
		              w->start ? (long)(w->start - orig) : -1,
		              w->end ? (long)(w->end - orig) : -1,
		              w->label ? w->label : "-", (int)w->morpheme_type, w->status,
		              (int)w->tokenizing_step, w->issued_unsplit ? 1 : 0, w->split_counter,
		              w->regex_name ? w->regex_name : "-",
		              node(w->unsplit_word), node(w->alternative_id));
		append_string(s, " depth=%zu slot=%zu hp(", w->hier_depth, (size_t)w->sent_wordidx);
        if (w->hier_position) for (const Gword **p=w->hier_position;*p;p++)
            append_string(s," %ld",node(*p));
        dyn_strcat(s,")");
        put_list(s, "next", w->next);

		put_list(s, "prev", w->prev);
		dyn_strcat(s, "\n");
	}

	lg_nt_x_views(sent); /* L-2.15d */
	for (size_t i = 0; i < sent->length; i++)
	{
		const Word *wd = &sent->word[i];
		append_string(s, "word %zu \"%s\" optional=%d:", i,
		              wd->unsplit_word ? wd->unsplit_word : "-", wd->optional ? 1 : 0);
		if (wd->alternatives != NULL)
			for (const char **a = wd->alternatives; *a != NULL; a++)
				append_string(s, " \"%s\"", *a);
		put_list(s, "gwords", wd->gwords);
		for (const X_node *x = wd->x; x != NULL; x = x->next)
			append_string(s, " x(\"%s\" %ld exp=%016llx)", x->string, node(x->word),
                          (unsigned long long)token_exp_hash(UINT64_C(14695981039346656037),x->exp));
		dyn_strcat(s, "\n");
	}

	return dyn_str_take(s);
}

link_public_api(void) lg_tok_dump_free(char *s);
void lg_tok_dump_free(char *s) { free(s); }
