/*************************************************************************/
/* Copyright (c) 2004                                                    */
/* Daniel Sleator, David Temperley, and John Lafferty                    */
/* All rights reserved                                                   */
/*                                                                       */
/* Use of the link grammar parsing system is subject to the terms of the */
/* license set forth in the LICENSE file included with this software.    */
/* This license allows free redistribution and use in source and binary  */
/* forms, with or without modification, subject to certain conditions.   */
/*                                                                       */
/*************************************************************************/

/***********************************************************************
 pp_knowledge.c
 7/97
 Contains rules and associated information for post processing. This
 information is supplied in a human-readable file and is parsed by
 pp_lexer.h
***********************************************************************/

#include <stdlib.h>
#include "api-structures.h"
#include <limits.h>

#include "externs.h"
#include "pp_knowledge.h"
#include "pp_lexer.h"
#include "pp_linkset.h"
#include "string-set.h"
#include "dict-common/file-utils.h" // for dictopen
#include "utilities.h"              // for free()

#define D_PPK 10                       /* verbosity level for this file */
#define PP_MAX_UNIQUE_LINK_NAMES 1024  /* just needs to be approximate */

typedef int (*lg_pp_rule_uses_fn)(pp_knowledge *,int,int,int,int);
typedef void (*lg_pp_rule_uses_release_fn)(pp_knowledge *);
static lg_pp_rule_uses_fn lisp_rule_uses;
static lg_pp_rule_uses_release_fn lisp_rule_uses_release;
static bool native_rule_uses_enabled;
static TLS bool rule_uses_shadow;
static pp_rule *uses_rules(pp_knowledge *k,int group) {
 switch(group){case 0:return k->contains_one_rules;case 1:return k->contains_none_rules;case 2:return k->form_a_cycle_rules;case 3:return k->bounded_rules;default:abort();}
}
static size_t uses_count(pp_knowledge *k,int group) {
 switch(group){case 0:return k->n_contains_one_rules;case 1:return k->n_contains_none_rules;case 2:return k->n_form_a_cycle_rules;case 3:return k->n_bounded_rules;default:abort();}
}
void pp_rule_uses_init(pp_knowledge *k) {k->native_rule_uses=native_rule_uses_enabled;}
void pp_rule_uses_release(pp_knowledge *k) {
 if(lisp_rule_uses_release)lisp_rule_uses_release(k);
}
bool pp_rule_uses_shadow(bool on) {bool before=rule_uses_shadow;rule_uses_shadow=on;return before;}
int pp_rule_use_get(pp_knowledge *k,int group,int index) {
 if(k->native_rule_uses && !rule_uses_shadow)return lisp_rule_uses?lisp_rule_uses(k,group,index,0,0):-1;
 return uses_rules(k,group)[index].use_count;
}
bool pp_rule_use_set(pp_knowledge *k,int group,int index,int value) {
 if(k->native_rule_uses && !rule_uses_shadow)return lisp_rule_uses && lisp_rule_uses(k,group,index,1,value)>=0;
 uses_rules(k,group)[index].use_count=value;return true;
}
bool pp_rule_use_add(pp_knowledge *k,int group,int index) {
 if(k->native_rule_uses && !rule_uses_shadow)return lisp_rule_uses && lisp_rule_uses(k,group,index,2,1)>=0;
 int *count=&uses_rules(k,group)[index].use_count;if(*count==INT_MAX)return false;(*count)++;return true;
}
#define USE_API(ret,name,args) link_public_api(ret) name args;ret name args
USE_API(void,lg_pp_rule_uses_callbacks,(lg_pp_rule_uses_fn f,lg_pp_rule_uses_release_fn release,int enabled)) {lisp_rule_uses=f;lisp_rule_uses_release=release;native_rule_uses_enabled=!!enabled;}
USE_API(unsigned int,lg_pp_rule_uses_count,(pp_knowledge *k,int group)) {return uses_count(k,group);}
USE_API(int,lg_pp_rule_uses_native,(pp_knowledge *k)) {return k->native_rule_uses;}
USE_API(int,lg_pp_rule_use_raw,(pp_knowledge *k,int group,int index)) {return uses_rules(k,group)?uses_rules(k,group)[index].use_count:0;}
USE_API(int,lg_pp_rule_use_get,(pp_knowledge *k,int group,int index)) {return pp_rule_use_get(k,group,index);}
#undef USE_API

typedef int (*lg_ps_build_fn)(pp_knowledge *,PPLexTable *);
typedef int (*lg_ps_finish_fn)(pp_knowledge *);
typedef int (*lg_ps_read_fn)(pp_knowledge *,int,int);
typedef void (*lg_ps_release_fn)(pp_knowledge *);
static lg_ps_build_fn lisp_ps_build;
static lg_ps_finish_fn lisp_ps_finish;
static lg_ps_read_fn lisp_ps_read;
static lg_ps_release_fn lisp_ps_release;
int pp_start_count(pp_knowledge *k) {return k->native_starts?(lisp_ps_read?lisp_ps_read(k,0,0):-1):(int)k->nStartingLinks;}
const char *pp_start_name(pp_knowledge *k,int i) {
 if(!k->native_starts)return k->starting_link_lookup_table[i].starting_link;
 return lisp_ps_read && lisp_ps_read(k,1,i)>0?k->start_name_view:NULL;
}
int pp_start_type(pp_knowledge *k,int i) {return k->native_starts?(lisp_ps_read?lisp_ps_read(k,2,i):-1):k->starting_link_lookup_table[i].domain;}
#define PS_API(ret,name,args) link_public_api(ret) name args;ret name args
PS_API(void,lg_ps_callbacks,(lg_ps_build_fn build,lg_ps_finish_fn finish,lg_ps_read_fn read,lg_ps_release_fn release)) {lisp_ps_build=build;lisp_ps_finish=finish;lisp_ps_read=read;lisp_ps_release=release;}
PS_API(const char *,lg_ps_path,(pp_knowledge *k)) {return k->path;}
PS_API(void,lg_ps_name_view,(pp_knowledge *k,const char *name)) {k->start_name_view=string_set_add(name,k->string_set);}
PS_API(int,lg_ps_native,(pp_knowledge *k)) {return k->native_starts;}
PS_API(int,lg_ps_count,(pp_knowledge *k)) {return pp_start_count(k);}
PS_API(const char *,lg_ps_name,(pp_knowledge *k,int i)) {return pp_start_name(k,i);}
PS_API(int,lg_ps_type,(pp_knowledge *k,int i)) {return pp_start_type(k,i);}
PS_API(unsigned int,lg_ps_c_records,(pp_knowledge *k)) {return !!k->starting_link_lookup_table+!!k->set_of_links_starting_bounded_domain;}
PS_API(unsigned int,lg_ps_bounded_rules,(pp_knowledge *k)) {return k->n_bounded_rules;}
PS_API(int,lg_ps_bounded_type,(pp_knowledge *k,int i)) {return pp_rules_domain(k,3,i);}
PS_API(pp_linkset *,lg_ps_c_bounded_set,(pp_knowledge *k)) {return k->set_of_links_starting_bounded_domain;}
#undef PS_API

typedef int (*pr_build_fn)(pp_knowledge *,PPLexTable *);
typedef int (*pr_view_fn)(pp_knowledge *);
typedef int (*pr_domain_fn)(pp_knowledge *,int,int);
typedef void (*pr_release_fn)(pp_knowledge *);
static bool pr_c_builder;
static pr_build_fn pr_build;static pr_view_fn pr_view;static pr_domain_fn pr_domain;static pr_release_fn pr_release;
bool pp_rules_refresh(pp_knowledge *k){
 if(!k || !k->native_rules)return true;k->rules_view_ready=false;
 if(pr_view && pr_view(k)>=0)return true;k->rules_view_ready=false;return false;
}
bool pp_rules_materialize(pp_knowledge *k){return !k || !k->native_rules || k->rules_view_ready || pp_rules_refresh(k);}
int pp_rules_domain(pp_knowledge *k,int group,int i){return k->native_rules?(pr_domain?pr_domain(k,group,i):INT_MIN):uses_rules(k,group)[i].domain;}
#define PR_API(t,n,a) link_public_api(t) n a;t n a
PR_API(void,lg_pr_callbacks,(pr_build_fn b,pr_view_fn v,pr_domain_fn d,pr_release_fn r)){pr_build=b;pr_view=v;pr_domain=d;pr_release=r;}
PR_API(int,lg_pr_native,(pp_knowledge *k)){return k && k->native_rules;}
PR_API(pp_knowledge *,lg_pr_sentence,(Sentence s)){return s->postprocessor?s->postprocessor->knowledge:NULL;}
#undef PR_API
/****************** non-exported functions ***************************/

static bool check_domain_is_legal(pp_knowledge *k, const char *p)
{
  if (0x0 != p[1])
  {
    prt_error("Error: File %s: Domain (%s) must be a single character\n",
              k->path, p);
    return false;
  }
  return true;
}

static void initialize_set_of_links_starting_bounded_domain(pp_knowledge *k)
{
  int i,j,d,domain_of_rule;
  k->set_of_links_starting_bounded_domain =
    pp_linkset_open(PP_MAX_UNIQUE_LINK_NAMES);
  for (i=0; k->bounded_rules[i].msg!=0; i++)
    {
      domain_of_rule = k->bounded_rules[i].domain;
      for (j=0; (d=(k->starting_link_lookup_table[j].domain))!=-1; j++)
        if (d==domain_of_rule)
          pp_linkset_add(k->set_of_links_starting_bounded_domain,
                      k->starting_link_lookup_table[j].starting_link);
    }
}

/**
 * Read table of [link, domain type].
 * This tells us what domain type each link belongs to.
 * This lookup table *must* be defined in the knowledge file.
 */
static bool read_starting_link_table(pp_knowledge *k)
{
  const char *p;
  const char label[] = "STARTING_LINK_TYPE_TABLE";
  size_t i, even;
  int n_tokens;

  if (!pp_lexer_set_label(k->lt, label))
  {
    prt_error("Error: File %s: Couldn't find starting link table %s\n",
              k->path, label);
    return false;
  }

  n_tokens = pp_lexer_count_tokens_of_label(k->lt);
  if (pp_lexer_failed(k->lt)) return false;
  if (-1 == n_tokens) return false;
  even = n_tokens % 2;
  if(0 != even)
  {
    prt_error("Error: Link table must have format [<link> <domain name>]+\n");
    return false;
  }

  k->nStartingLinks = n_tokens/2;
  k->starting_link_lookup_table = (StartingLinkAndDomain*)
    malloc((1+k->nStartingLinks)*sizeof(StartingLinkAndDomain));
  for (i=0; i<k->nStartingLinks; i++)
  {
      /* read the starting link itself */
      p=pp_lexer_get_next_token_of_label(k->lt);
      if (pp_lexer_failed(k->lt) || !p) return false;
      k->starting_link_lookup_table[i].starting_link = string_set_add(p,k->string_set);

      /* read the domain type of the link */
      p = pp_lexer_get_next_token_of_label(k->lt);
      if (pp_lexer_failed(k->lt) || !p || !check_domain_is_legal(k, p)) return false;
      k->starting_link_lookup_table[i].domain = (int) p[0];
  }

  /* end sentinel */
  k->starting_link_lookup_table[k->nStartingLinks].domain = -1;
  return true;
}

static pp_linkset LINK_SET_ERROR; /* sentinel value for error */

static pp_linkset *read_link_set(pp_knowledge *k,
                                 const char *label, String_set *ss)
{
  /* read link set, marked by label in knowledge file, into a set of links
     whose handle is returned. Return NULL if link set not defined in file,
     in which case the set is taken to be empty. */
  int n_strings,i;
  pp_linkset *ls;
  if (!pp_lexer_set_label(k->lt, label))
  {
    if (verbosity_level(+D_PPK))
      prt_error("Warning: File %s: Link set %s not defined: assuming empty\n",
             k->path, label);
    n_strings = 0;
  }
  else
  {
    n_strings = pp_lexer_count_tokens_of_label(k->lt);
    if (pp_lexer_failed(k->lt)) return &LINK_SET_ERROR;
    if (-1 == n_strings) return &LINK_SET_ERROR;
  }
  ls = pp_linkset_open(n_strings);
  for (i=0; i<n_strings; i++) {
    const char *token=pp_lexer_get_next_token_of_label(k->lt);
    if(pp_lexer_failed(k->lt) || !token){pp_linkset_close(ls);return &LINK_SET_ERROR;}
    pp_linkset_add(ls,string_set_add(token,ss));
  }
  return ls;
}

static bool read_link_sets(pp_knowledge *k)
{
  String_set *ss = k->string_set;   /* shorthand */
  k->domain_starter_links     =read_link_set(k,"DOMAIN_STARTER_LINKS",ss);
  if (&LINK_SET_ERROR == k->domain_starter_links) return false;

  k->urfl_domain_starter_links=read_link_set(k,"URFL_DOMAIN_STARTER_LINKS",ss);
  if (&LINK_SET_ERROR == k->urfl_domain_starter_links) return false;

  k->domain_contains_links    =read_link_set(k,"DOMAIN_CONTAINS_LINKS",ss);
  if (&LINK_SET_ERROR == k->domain_contains_links) return false;

  k->ignore_these_links       =read_link_set(k,"IGNORE_THESE_LINKS",ss);
  if (&LINK_SET_ERROR == k->ignore_these_links) return false;

  k->restricted_links         =read_link_set(k,"RESTRICTED_LINKS",ss);
  if (&LINK_SET_ERROR == k->restricted_links) return false;

  k->must_form_a_cycle_links  =read_link_set(k,"MUST_FORM_A_CYCLE_LINKS",ss);
  if (&LINK_SET_ERROR == k->must_form_a_cycle_links) return false;

  k->urfl_only_domain_starter_links=
      read_link_set(k,"URFL_ONLY_DOMAIN_STARTER_LINKS",ss);
  if (&LINK_SET_ERROR == k->urfl_only_domain_starter_links) return false;

  k->left_domain_starter_links=read_link_set(k,"LEFT_DOMAIN_STARTER_LINKS",ss);
  if (&LINK_SET_ERROR == k->left_domain_starter_links) return false;

  return true;
}

static void free_link_sets(pp_knowledge *k)
{
  if (k->domain_starter_links != &LINK_SET_ERROR) pp_linkset_close(k->domain_starter_links);
  if (k->urfl_domain_starter_links != &LINK_SET_ERROR) pp_linkset_close(k->urfl_domain_starter_links);
  if (k->domain_contains_links != &LINK_SET_ERROR) pp_linkset_close(k->domain_contains_links);
  if (k->ignore_these_links != &LINK_SET_ERROR) pp_linkset_close(k->ignore_these_links);
  if (k->restricted_links != &LINK_SET_ERROR) pp_linkset_close(k->restricted_links);
  if (k->must_form_a_cycle_links != &LINK_SET_ERROR) pp_linkset_close(k->must_form_a_cycle_links);
  if (k->urfl_only_domain_starter_links != &LINK_SET_ERROR) pp_linkset_close(k->urfl_only_domain_starter_links);
  if (k->left_domain_starter_links != &LINK_SET_ERROR) pp_linkset_close(k->left_domain_starter_links);
}

static bool read_form_a_cycle_rules(pp_knowledge *k, const char *label)
{
  size_t n_commas, n_tokens;
  size_t r, i;
  pp_linkset *lsHandle;
  const char **tokens;
  if (!pp_lexer_set_label(k->lt, label)) {
      k->n_form_a_cycle_rules = 0;
      if (verbosity_level(+D_PPK))
          prt_error("Warning: File %s: Not using any 'form a cycle' rules\n",
                    k->path);
  }
  else {
    n_commas = pp_lexer_count_commas_of_label(k->lt);
    if (pp_lexer_failed(k->lt)) return false;
    k->n_form_a_cycle_rules = (n_commas + 1)/2;
  }
  k->form_a_cycle_rules=
    (pp_rule*) calloc (1+k->n_form_a_cycle_rules,sizeof(pp_rule));
  for (r=0; r<k->n_form_a_cycle_rules; r++)
    {
      /* read link set */
      tokens = pp_lexer_get_next_group_of_tokens_of_label(k->lt, &n_tokens);
      if (pp_lexer_failed(k->lt)) return false;
      if (n_tokens <= 0)
      {
        prt_error("Error: File %s: Syntax error\n", k->path);
        return false;
      }
      lsHandle = pp_linkset_open(n_tokens);
      for (i=0; i<n_tokens; i++)
          pp_linkset_add(lsHandle,string_set_add(tokens[i], k->string_set));
      k->form_a_cycle_rules[r].link_set = lsHandle;

      /* read error message */
      tokens = pp_lexer_get_next_group_of_tokens_of_label(k->lt, &n_tokens);
      if (pp_lexer_failed(k->lt)) return false;
      if (n_tokens != 1)
      {
         prt_error("Error: File %s: Invalid syntax (rule %zu of %s)\n",
                   k->path, r+1,label);
         return false;
      }
      k->form_a_cycle_rules[r].msg = string_set_add(tokens[0], k->string_set);
      k->form_a_cycle_rules[r].use_count = 0;
    }

  /* sentinel entry */
  k->form_a_cycle_rules[k->n_form_a_cycle_rules].msg = 0;
  k->form_a_cycle_rules[k->n_form_a_cycle_rules].use_count = 0;

  return true;
}

static bool read_bounded_rules(pp_knowledge *k, const char *label)
{
  const char **tokens;
  size_t n_commas, n_tokens;
  size_t r;
  if (!pp_lexer_set_label(k->lt, label)) {
      k->n_bounded_rules = 0;
      if (verbosity_level(+D_PPK))
        prt_error("Warning: File %s: Not using any 'bounded' rules\n", k->path);
  }
  else {
    n_commas = pp_lexer_count_commas_of_label(k->lt);
    if (pp_lexer_failed(k->lt)) return false;
    k->n_bounded_rules = (n_commas + 1)/2;
  }
  k->bounded_rules = (pp_rule*) calloc (1+k->n_bounded_rules,sizeof(pp_rule));
  for (r=0; r<k->n_bounded_rules; r++)
    {
      /* read domain */
      tokens = pp_lexer_get_next_group_of_tokens_of_label(k->lt, &n_tokens);
      if (pp_lexer_failed(k->lt)) return false;
      if (n_tokens!=1)
      {
        prt_error("Error: File %s: Invalid syntax: rule %zu of %s\n",
                  k->path, r+1,label);
        return false;
      }
      k->bounded_rules[r].domain = (int) tokens[0][0];

      /* read error message */
      tokens = pp_lexer_get_next_group_of_tokens_of_label(k->lt, &n_tokens);
      if (pp_lexer_failed(k->lt)) return false;
      if (n_tokens!=1)
      {
        prt_error("Error: File %s: Invalid syntax: rule %zu of %s\n",
                  k->path, r+1,label);
        return false;
      }
      k->bounded_rules[r].msg = string_set_add(tokens[0], k->string_set);
      k->bounded_rules[r].use_count = 0;
    }

  /* sentinel entry */
  k->bounded_rules[k->n_bounded_rules].msg = 0;
  k->bounded_rules[k->n_bounded_rules].use_count = 0;

  return true;
}

static bool read_contains_rules(pp_knowledge *k, const char *label,
                                pp_rule **rules, size_t *nRules)
{
  /* Reading the 'contains_one_rules' and reading the
     'contains_none_rules' into their respective arrays */
  size_t n_tokens, i, r;
  int n_commas;
  const char *p;
  const char **tokens;
  if (!pp_lexer_set_label(k->lt, label)) {
      *nRules = 0;
      if (verbosity_level(+D_PPK))
        prt_error("Warning: File %s: Not using any %s rules\n", k->path, label);
  }
  else {
    n_commas = pp_lexer_count_commas_of_label(k->lt);
    if (pp_lexer_failed(k->lt)) return false;
    if (-1 == n_commas) return false;
    *nRules = (n_commas + 1)/3;
  }
  *rules = (pp_rule*) calloc (1+*nRules,sizeof(pp_rule));
  for (r=0; r<*nRules; r++)
    {
      /* first read link */
      tokens = pp_lexer_get_next_group_of_tokens_of_label(k->lt, &n_tokens);
      if (pp_lexer_failed(k->lt)) return false;
      if (n_tokens != 1)
      {
        prt_error("Error: File %s: Invalid syntax in %s (rule %zu)\n",
                  k->path, label, r+1);
        return false;
      }

      (*rules)[r].selector = string_set_add(tokens[0], k->string_set);
      (*rules)[r].selector_has_wildcard = (strchr(tokens[0], '*') != NULL);

      /* read link set */
      tokens = pp_lexer_get_next_group_of_tokens_of_label(k->lt, &n_tokens);
      if (pp_lexer_failed(k->lt)) return false;
      (*rules)[r].link_set = pp_linkset_open(n_tokens);
      (*rules)[r].link_set_size = n_tokens;
      (*rules)[r].link_array = (const char **) malloc((1+n_tokens)*sizeof(const char*));
      for (i=0; i<n_tokens; i++)
      {
        p = string_set_add(tokens[i], k->string_set);
        pp_linkset_add((*rules)[r].link_set, p);
        (*rules)[r].link_array[i] = p;
      }
      (*rules)[r].link_array[i]=0; /* NULL-terminator */

      /* read error message */
      tokens = pp_lexer_get_next_group_of_tokens_of_label(k->lt, &n_tokens);
      if (pp_lexer_failed(k->lt)) return false;
      if (n_tokens != 1)
      {
        prt_error("Error: File %s: Invalid syntax in %s (rule %zu)\n",
                  k->path, label, r+1);
        return false;
      }

      (*rules)[r].msg = string_set_add(tokens[0], k->string_set);
      (*rules)[r].use_count = 0;
    }

  /* sentinel entry */
  (*rules)[*nRules].msg = 0;
  (*rules)[*nRules].use_count = 0;

  return true;
}


static bool read_rules(pp_knowledge *k)
{
  if (!read_form_a_cycle_rules(k, "FORM_A_CYCLE_RULES")) return false;
  if (!read_bounded_rules(k,  "BOUNDED_RULES")) return false;
  if (!read_contains_rules(k, "CONTAINS_ONE_RULES" ,
      &(k->contains_one_rules), &(k->n_contains_one_rules)))
    return false;
  if (!read_contains_rules(k, "CONTAINS_NONE_RULES",
      &(k->contains_none_rules), &(k->n_contains_none_rules)))
    return false;
  return true;
}

static void free_rules(pp_knowledge *k)
{
 pp_rule *arrays[]={k->contains_one_rules,k->contains_none_rules,k->form_a_cycle_rules,k->bounded_rules};
 size_t counts[]={k->n_contains_one_rules,k->n_contains_none_rules,k->n_form_a_cycle_rules,k->n_bounded_rules};
 for(int g=0;g<4;g++)if(arrays[g]) {
  for(size_t i=0;i<counts[g];i++){free(arrays[g][i].link_array);pp_linkset_close(arrays[g][i].link_set);}
  free(arrays[g]);
 }
}

/********************* exported functions ***************************/

pp_knowledge *pp_knowledge_open(const char *path)
{
  /* read knowledge from disk into pp_knowledge */
  FILE *f = dictopen(path, "r");
  if (NULL == f)
  {
    prt_error("Error: Couldn't find post-process knowledge file %s\n", path);
    return NULL;
  }

  /* Ignore the file if it starts with ";DISABLE". */
  char buf[16];
  if ((NULL == fgets(buf, sizeof(buf), f)) && ferror(f))
  {
      prt_error("Error: File %s: Read error\n", path);
      return NULL;
  }
  if (0 == strncmp(";DISABLE", buf, sizeof(";DISABLE")-1))
  {
    if (verbosity_level(D_PPK))
      prt_error("Warning: File %s disabled\n", path);
    fclose(f);
    return NULL;
  }
  rewind(f);

  pp_knowledge *k = (pp_knowledge *) malloc (sizeof(pp_knowledge));
  *k = (pp_knowledge){0};
  k->lt = pp_lexer_open(f);
  fclose(f);
  if (NULL == k->lt) goto failure;
  k->string_set = string_set_create();
  k->path = string_set_add(path, k->string_set);
  if(k->lt->native) {
    if(!lisp_ps_build || lisp_ps_build(k,k->lt)<0)goto failure;
    k->native_starts=true;
  } else if (!read_starting_link_table(k)) goto failure;

  if(k->lt->native && !pr_c_builder){k->native_rules=true;if(!pr_build || pr_build(k,k->lt)<0)goto failure;}
  else {
    if (!read_link_sets(k) || pp_lexer_failed(k->lt)) goto failure;
    if (!read_rules(k) || pp_lexer_failed(k->lt)) goto failure;
  }
  if(k->native_starts){if(!lisp_ps_finish || lisp_ps_finish(k)<0)goto failure;}
  else initialize_set_of_links_starting_bounded_domain(k);

  /* If the knowledge file was empty, do nothing at all. */
  int starting_count=pp_start_count(k);
  if(starting_count<0)goto failure;
  if (0 == starting_count)
  {
    pp_knowledge_close(k);
    return NULL;
  }

  pp_rule_uses_init(k);
  /* Native token tables are only needed while constructing the rules. */
  if(k->lt->native){pp_lexer_close(k->lt);k->lt=NULL;}
  return k;

failure:
  prt_error("Error: Unable to open knowledge file %s.\n", path);
  pp_knowledge_close(k);
  return NULL;
}

void pp_knowledge_close(pp_knowledge *k)
{
  if (!k) return;
  if(pr_release)pr_release(k);
  pp_rule_uses_release(k);
  if(lisp_ps_release)lisp_ps_release(k);
  /* clear the memory taken up by k */
  free(k->starting_link_lookup_table);
  free_link_sets(k);
  free_rules(k);
  pp_linkset_close(k->set_of_links_starting_bounded_domain);
  string_set_delete(k->string_set);
  if (NULL != k->lt) pp_lexer_close(k->lt);
  free(k);
}

link_public_api(int) lg_pk_knowledge_retains_lexer(pp_knowledge *k);
int lg_pk_knowledge_retains_lexer(pp_knowledge *k) {return k->lt!=NULL;}


/* Views are allocated only at an explicit C boundary, and all records are
 * zero initialized so an incomplete export remains safely destructible. */
#define PR_API(t,n,a) link_public_api(t) n a;t n a
static pp_rule **pr_rules_slot(pp_knowledge *k,int g){switch(g){case 0:return &k->contains_one_rules;case 1:return &k->contains_none_rules;case 2:return &k->form_a_cycle_rules;default:return &k->bounded_rules;}}
static size_t *pr_count_slot(pp_knowledge *k,int g){switch(g){case 0:return &k->n_contains_one_rules;case 1:return &k->n_contains_none_rules;case 2:return &k->n_form_a_cycle_rules;default:return &k->n_bounded_rules;}}
static pp_linkset **pr_set_slot(pp_knowledge *k,int g){switch(g){case 0:return &k->domain_starter_links;case 1:return &k->urfl_domain_starter_links;case 2:return &k->urfl_only_domain_starter_links;case 3:return &k->domain_contains_links;case 4:return &k->must_form_a_cycle_links;case 5:return &k->restricted_links;case 6:return &k->ignore_these_links;default:return &k->left_domain_starter_links;}}
PR_API(void,lg_pr_counts,(pp_knowledge *k,int g,unsigned int n)){*pr_count_slot(k,g)=n;}
PR_API(void,lg_pr_reset,(pp_knowledge *k)){
 k->rules_view_ready=false;free_link_sets(k);free_rules(k);for(int g=0;g<8;g++)*pr_set_slot(k,g)=NULL;for(int g=0;g<4;g++)*pr_rules_slot(k,g)=NULL;
}
PR_API(void,lg_pr_ready,(pp_knowledge *k)){k->rules_view_ready=true;}
PR_API(void,lg_pr_begin_rules,(pp_knowledge *k,int g,unsigned int n)){*pr_count_slot(k,g)=n;*pr_rules_slot(k,g)=calloc(n+1,sizeof(pp_rule));}
PR_API(void,lg_pr_begin_set,(pp_knowledge *k,int g,unsigned int capacity)){*pr_set_slot(k,g)=pp_linkset_open(capacity);}
PR_API(void,lg_pr_set_add,(pp_knowledge *k,int g,const char *text)){pp_linkset_add(*pr_set_slot(k,g),string_set_add(text,k->string_set));}
PR_API(void,lg_pr_rule,(pp_knowledge *k,int g,int i,const char *selector,int has_selector,int domain,const char *msg,int has_msg,unsigned int array_n,unsigned int capacity)){
 pp_rule *r=&(*pr_rules_slot(k,g))[i];r->selector=has_selector?string_set_add(selector,k->string_set):NULL;r->selector_has_wildcard=r->selector&&strchr(r->selector,'*');r->domain=domain;r->msg=has_msg?string_set_add(msg,k->string_set):NULL;
 r->link_set=pp_linkset_open(capacity);r->link_set_size=array_n;if(g<2)r->link_array=calloc(array_n+1,sizeof(char *));
}
PR_API(void,lg_pr_pattern,(pp_knowledge *k,int g,int i,unsigned int at,const char *text)){(*pr_rules_slot(k,g))[i].link_array[at]=string_set_add(text,k->string_set);}
PR_API(void,lg_pr_rule_add,(pp_knowledge *k,int g,int i,const char *text)){pp_linkset_add((*pr_rules_slot(k,g))[i].link_set,string_set_add(text,k->string_set));}
PR_API(pp_rule *,lg_pr_raw_rules,(pp_knowledge *k,int g)){return uses_rules(k,g);}
PR_API(pp_linkset *,lg_pr_raw_set,(pp_knowledge *k,int g)){return *pr_set_slot(k,g);}
PR_API(unsigned int,lg_pr_records,(pp_knowledge *k)){
 unsigned int n=0;for(int g=0;g<4;g++){pp_rule *r=uses_rules(k,g);if(r){n++;for(size_t i=0;i<uses_count(k,g);i++)n+=!!r[i].link_array+!!r[i].link_set;}}
 for(int g=0;g<8;g++)n+=!!*pr_set_slot(k,g);return n;
}
PR_API(int,lg_pr_materialize,(pp_knowledge *k)){return pp_rules_materialize(k)?0:-1;}
#undef PR_API

link_public_api(void) lg_pr_c_builder(int);
void lg_pr_c_builder(int on){pr_c_builder=!!on;}
link_public_api(int) lg_pr_byte(unsigned int);
int lg_pr_byte(unsigned int n){return (char)n;}
