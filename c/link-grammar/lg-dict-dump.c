/*
 * lg-dict-dump.c -- linkgram: a dictionary written out, all of it, to
 * compare two of them (the one Link Grammar's C reader built with the one
 * the Lisp reader built, src/dict.lisp).  New in linkgram (stage L-1.2);
 * not part of Link Grammar.
 *
 *   lg_dict_dump(dict, "file")
 *
 * writes the defines, the expression tags, the idiom counter, the number
 * of entries, then every word in the dictionary's order with its file and
 * its expression; then the affix table's classes and the patterns.  Each
 * expression node is written once, when first met, with a number, and by
 * its number after that: two dictionaries whose words share the same
 * parts of expressions (the macros) write the same text.  Costs are
 * written exactly (%a).
 *
 *   lg_dict_dump_disjuncts(dict, "file", max_cost)
 *
 * (L-1.3) writes the disjuncts of every expression of the dictionary, in
 * the order of its words, as build_disjuncts_for_exp() makes them (in C,
 * or in Lisp when SBCL gave its builder): each disjunct's cost and word,
 * and its left and right connectors, each with its name, direction,
 * multi, position in the expression and farthest word; a connector shared
 * by several disjuncts (a tracon) is written once with a number and by
 * its number after that.
 */

#include <stdarg.h>
#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "api-structures.h"
#include "dict-common/dialect.h"       // setup_dialect
#include "dict-common/dict-utils.h"     // copy_Exp
#include "disjunct-utils.h"
#include "memory-pool.h"
#include "prepare/build-disjuncts.h"
#include "connectors.h"
#include "dict-common/dict-affix.h"
#include "dict-common/dict-common.h"
#include "dict-common/native-dictionary.h"
#include "native-token-data.h"
#include "dict-common/dict-defines.h"
#include "dict-common/dict-structures.h"
#include "link-includes.h"

typedef struct
{
	const void **key;
	unsigned int *value;
	size_t size;
	unsigned int count;
} seen_t;

static unsigned int seen_find(seen_t *s, const void *p)
{
	size_t h = ((size_t)p >> 4) * 2654435761u;
	for (size_t i = h % s->size; ; i = (i + 1) % s->size)
	{
		if (s->key[i] == NULL) return 0;
		if (s->key[i] == p) return s->value[i];
	}
}

static void seen_add(seen_t *s, const void *p, unsigned int v)
{
	if (2 * (s->count + 1) > s->size)
	{
		seen_t bigger = { calloc(4 * s->size, sizeof(void *)),
		                  calloc(4 * s->size, sizeof(unsigned int)), 4 * s->size, 0 };
		for (size_t i = 0; i < s->size; i++)
			if (s->key[i] != NULL) seen_add(&bigger, s->key[i], s->value[i]);
		free(s->key);
		free(s->value);
		*s = bigger;
	}
	size_t h = ((size_t)p >> 4) * 2654435761u;
	size_t i = h % s->size;
	while (s->key[i] != NULL) i = (i + 1) % s->size;
	s->key[i] = p;
	s->value[i] = v;
	s->count++;
}

static void put_string(FILE *f, const char *s)
{
	fputc('"', f);
	for (; s != NULL && *s != '\0'; s++)
	{
		if (*s == SUBSCRIPT_MARK) fputs("\\3", f);
		else if (*s == '"' || *s == '\\') { fputc('\\', f); fputc(*s, f); }
		else fputc(*s, f);
	}
	fputc('"', f);
}

static void put_exp(FILE *f, seen_t *seen, unsigned int *next, const Exp *e)
{
	if (e == NULL) { fputs("nil", f); return; }
	unsigned int n = seen_find(seen, e);
	if (n != 0) { fprintf(f, "#%u", n); return; }
	n = ++*next;
	seen_add(seen, e, n);
	if (e->type == CONNECTOR_type)
	{
		fprintf(f, "(%u c ", n);
		put_string(f, e->condesc ? e->condesc->more->string : NULL);
		fprintf(f, " %c %d %a len=%u)", e->dir, e->multi ? 1 : 0, e->cost,
		        e->condesc ? e->condesc->more->length_limit : 0);
		return;
	}
	/* tag_id is set only with a tag_type */
	fprintf(f, "(%u %s %a tag=%d:%u",
	        n, e->type == AND_type ? "and" : e->type == OR_type ? "or" : "?",
	        e->cost, (int)e->tag_type,
	        e->tag_type == Exptag_none ? 0 : (unsigned int)e->tag_id);
	for (const Exp *o = e->operand_first; o != NULL; o = o->operand_next)
	{
		fputc(' ', f);
		put_exp(f, seen, next, o);
	}
	fputc(')', f);
}

static void put_words(FILE *f, seen_t *seen, unsigned int *next, const Dict_node *dn)
{
	if (dn == NULL) return;
	put_words(f, seen, next, dn->left);
	put_string(f, dn->string);
	fputc(' ', f);
	put_string(f, dn->file);
	fputc(' ', f);
	put_exp(f, seen, next, dn->exp);
	fputc('\n', f);
	put_words(f, seen, next, dn->right);
}

/* The tags' names: the macro tags are numbered from 0, the dialect tags
 * from 1 (FIRST). */
static void put_tags(FILE *f, const char *what, const expression_tag *t, unsigned int first)
{
	if (t == NULL) { fprintf(f, "%s none\n", what); return; }
	fprintf(f, "%s %u\n", what, t->num);
	for (unsigned int i = first; i < t->num + first; i++)
	{
		fprintf(f, "  %u ", i);
		put_string(f, t->name ? t->name[i] : NULL);
		fputc('\n', f);
	}
}

static void put_regexes(FILE *f, const Regex_node *rn)
{
	for (; rn != NULL; rn = rn->next)
	{
		fputs("  regex ", f);
		put_string(f, rn->name);
		fputc(' ', f);
		put_string(f, rn->pattern);
		fprintf(f, " neg=%d cg=%d\n", rn->neg ? 1 : 0, rn->capture_group);
	}
}

static void put_dictionary(FILE *f, Dictionary dict, const char *what)
{
	seen_t seen = { calloc(1024, sizeof(void *)), calloc(1024, sizeof(unsigned int)), 1024, 0 };
	unsigned int next = 0;

	lg_ap_views(dict);
	fprintf(f, "%s entries=%d\n", what, dict->num_entries);
	fprintf(f, "defines %u\n", dict->dfine.size);
	for (unsigned int i = 0; i < dict->dfine.size; i++)
	{
		fputs("  ", f);
		put_string(f, dict->dfine.name[i]);
		fputc(' ', f);
		put_string(f, dict->dfine.value[i]);
		fputc('\n', f);
	}
	put_tags(f, "dialect-tags", &dict->dialect_tag, 1);
	put_tags(f, "macro-tags", dict->macro_tag, 0);
	fputs("idiom ", f);
	put_string(f, dict->current_idiom);
	fputc('\n', f);
	put_regexes(f, dict->regex_root);
	put_words(f, &seen, &next, dict->root);

	if (dict->afdict_class != NULL)
	{
		for (int c = 0; c < AFDICT_NUM_ENTRIES; c++)
		{
			const Afdict_class *ac = &dict->afdict_class[c];
			fprintf(f, "class %s %u\n", afdict_classname[c], ac->length);
			for (unsigned int i = 0; i < ac->length; i++)
			{
				fputs("  ", f);
				put_string(f, ac->string[i]);
				fputc('\n', f);
			}
			for (unsigned int i = 0; i < ac->Nregexes; i++)
				put_regexes(f, ac->regex[i]);
		}
	}
	free(seen.key);
	free(seen.value);
}

link_public_api(int) lg_dict_dump(Dictionary dict, const char *path);
int lg_dict_dump(Dictionary dict, const char *path)
{
	if (!lg_md_publish(dict) || !lg_nd_publish(dict)) return 0;
	FILE *f = fopen(path, "w");
	if (f == NULL) return 0;
	put_dictionary(f, dict, "dictionary");
	if (dict->affix_table != NULL)
		put_dictionary(f, dict->affix_table, "affix-table");
	fclose(f);
	return 1;
}

/* The disjuncts' text goes through out_printf(): hashed (FNV-1a, 64
 * bits) and, unless the expression has too many disjuncts, written. */
typedef struct
{
	FILE *f;
	uint64_t hash;
	bool write;
} out_t;

static void out_printf(out_t *o, const char *fmt, ...) GNUC_PRINTF(2,3);
static void out_printf(out_t *o, const char *fmt, ...)
{
	char buf[1024];
	va_list args;
	va_start(args, fmt);
	int n = vsnprintf(buf, sizeof(buf), fmt, args);
	va_end(args);
	if (n < 0) return;
	if (n >= (int)sizeof(buf)) n = sizeof(buf) - 1;
	for (int i = 0; i < n; i++)
	{
		o->hash ^= (unsigned char)buf[i];
		o->hash *= 1099511628211ULL;
	}
	if (o->write) fwrite(buf, 1, n, o->f);
}

static void out_string(out_t *o, const char *s)
{
	out_printf(o, "\"");
	for (; s != NULL && *s != '\0'; s++)
	{
		if (*s == SUBSCRIPT_MARK) out_printf(o, "\\3");
		else if (*s == '"' || *s == '\\') out_printf(o, "\\%c", *s);
		else out_printf(o, "%c", *s);
	}
	out_printf(o, "\"");
}

static void put_connectors(out_t *o, seen_t *seen, unsigned int *next, const Connector *c)
{
	out_printf(o, "(");
	for (; c != NULL; c = c->next)
	{
		unsigned int n = seen_find(seen, c);
		if (n != 0) { out_printf(o, " #%u", n); break; } /* the rest is shared too */
		n = ++*next;
		seen_add(seen, c, n);
		out_printf(o, " %u:", n);
		out_string(o, c->desc->more->string);
		out_printf(o, "%s pos=%u fw=%u", c->multi ? "@" : "", (unsigned int)c->exp_pos,
		        (unsigned int)c->farthest_word);
	}
	out_printf(o, ")");
}

typedef struct
{
	FILE *f;
	Sentence sent;
	Parse_Options opts;
	float max_cost;
	unsigned int max_written;  /* write the disjuncts of expressions with at most this many */
	uint64_t max_clauses;      /* skip the expressions that would make more clauses */
	seen_t done;
	unsigned int done_n;
	unsigned long long disjuncts;
	unsigned int skipped;
} dj_dump_t;

static void put_disjuncts_of(dj_dump_t *dd, const Dict_node *dn)
{
	if (dn == NULL) return;
	put_disjuncts_of(dd, dn->left);

	put_string(dd->f, dn->string);
	unsigned int old = seen_find(&dd->done, dn->exp);
	if (old != 0)
	{
		fprintf(dd->f, " as #%u\n", old);
	}
	else if (count_clause(dn->exp) > dd->max_clauses)
	{
		seen_add(&dd->done, dn->exp, ++dd->done_n);
		fprintf(dd->f, " #%u skipped (%llu clauses)\n", dd->done_n,
		        (unsigned long long)count_clause(dn->exp));
		dd->skipped++;
	}
	else
	{
		seen_add(&dd->done, dn->exp, ++dd->done_n);
		Sentence sent = dd->sent;
		Exp *e = copy_Exp(dn->exp, sent->Exp_pool, dd->opts);
		Disjunct *d = build_disjuncts_for_exp(sent, e, dn->string, NULL, dd->max_cost, NULL);
		unsigned int count = count_disjuncts(d);
		dd->disjuncts += count;
		out_t o = { dd->f, 14695981039346656037ULL, count <= dd->max_written };
		if (o.write) fprintf(dd->f, " #%u %u disjuncts\n", dd->done_n, count);
		seen_t seen = { calloc(1024, sizeof(void *)), calloc(1024, sizeof(unsigned int)), 1024, 0 };
		unsigned int next = 0;
		for (; d != NULL; d = d->next)
		{
			out_printf(&o, "  %a ", d->cost);
			out_string(&o, d->word_string);
			out_printf(&o, " ");
			put_connectors(&o, &seen, &next, d->left);
			out_printf(&o, " ");
			put_connectors(&o, &seen, &next, d->right);
			out_printf(&o, "\n");
		}
		if (!o.write)
			fprintf(dd->f, " #%u %u disjuncts, hash %016llx\n", dd->done_n, count,
			        (unsigned long long)o.hash);
		free(seen.key);
		free(seen.value);
		pool_reuse(sent->Exp_pool);
		pool_reuse(sent->Disjunct_pool);
		pool_reuse(sent->Connector_pool);
	}
	put_disjuncts_of(dd, dn->right);
}

/*
 * The disjuncts of every expression of DICT, up to MAX_COST: written out
 * for an expression with at most MAX_WRITTEN of them, hashed for the
 * others; an expression that would make more than MAX_CLAUSES clauses is
 * skipped (its name and number of clauses written).  At the end, a line
 * with the numbers of expressions, disjuncts and skipped expressions.
 */
link_public_api(int) lg_dict_dump_disjuncts(Dictionary dict, const char *path, float max_cost,
                                            unsigned int max_written, double max_clauses);
int lg_dict_dump_disjuncts(Dictionary dict, const char *path, float max_cost,
                           unsigned int max_written, double max_clauses)
{
	FILE *f = fopen(path, "w");
	if (f == NULL) return 0;

	if (!lg_md_publish(dict) || !lg_nd_publish(dict)) { fclose(f); return 0; }
	/* as display_disjuncts() in print-dict.c does */
	Parse_Options opts = parse_options_create();
	if (!setup_dialect(dict, opts)) { fclose(f); parse_options_delete(opts); return 0; }
	Sentence sent = sentence_create("", dict);
	sent->Disjunct_pool = pool_new(__func__, "Disjunct",
	                               /*num_elements*/8192, sizeof(Disjunct),
	                               /*zero_out*/false, /*align*/false, false);
	sent->Connector_pool = pool_new(__func__, "Connector",
	                              /*num_elements*/65536, sizeof(Connector),
	                              /*zero_out*/true, /*align*/false, false);
	dj_dump_t dd = { f, sent, opts, max_cost, max_written,
	                 max_clauses >= 1.8e19 ? UINT64_MAX : (uint64_t)max_clauses,
	                 { calloc(1024, sizeof(void *)), calloc(1024, sizeof(unsigned int)), 1024, 0 },
	                 0, 0, 0 };
	put_disjuncts_of(&dd, dict->root);
	fprintf(f, "expressions %u, disjuncts %llu, skipped %u\n", dd.done_n, dd.disjuncts, dd.skipped);
	free(dd.done.key);
	free(dd.done.value);
	sentence_delete(sent);
	parse_options_delete(opts);
	fclose(f);
	return 1;
}
