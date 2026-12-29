/* L-2.14j: canonical data is transferred to Lisp; C objects are parser views.
 * Derived disjuncts, connector descriptors and parser workspaces remain C.
 * LGPL 2.1, following Link Grammar 5.13.2. */
#include "native-token-data.h"
#include "native-sentence-data.h"
#include "api-structures.h"
#include "dict-common/dict-common.h"
#include "dict-common/dict-affix.h"
#include "dict-common/dict-utils.h"
#include "dict-common/dialect.h"
#include "dict-common/regex-morph.h"
#include "tokenize/tok-structures.h"
#include "tokenize/word-structures.h"
#include "tokenize/wordgraph.h"
#include "tokenize/tokenize.h"
#include "tokenize/anysplit.h"
#include "string-id.h"
#include "string-set.h"
#include <stdint.h>
#define API(t,n,a) link_public_api(t) n a; t n a
static int (*md_import)(Dictionary), (*md_publish)(Dictionary);
static void (*md_release)(Dictionary);
static int (*nt_import)(Sentence), (*nt_publish)(Sentence);
static void (*nt_release)(Sentence);
static int (*cost_transfer)(Dictionary, Parse_Options, int);
static float (*cost_read)(Parse_Options, unsigned int);
static void (*cost_release)(Parse_Options);
API(void,lg_td_callbacks,(int (*mi)(Dictionary),int (*mp)(Dictionary),void (*mr)(Dictionary),
 int (*ti)(Sentence),int (*tp)(Sentence),void (*tr)(Sentence),
 int (*ct)(Dictionary,Parse_Options,int),float (*cr)(Parse_Options,unsigned int),void (*cf)(Parse_Options)))
{md_import=mi;md_publish=mp;md_release=mr;nt_import=ti;nt_publish=tp;nt_release=tr;cost_transfer=ct;cost_read=cr;cost_release=cf;}
bool lg_md_adopt(Dictionary d)
{
 if (!d->native_dictionary || !md_import) return true;
 if (md_import(d)!=1) {if(md_release)md_release(d);return false;}
 d->native_metadata=true;
 return true;
}
bool lg_md_publish(Dictionary d)
{if(!d->native_metadata)return true; if(md_publish(d)==1)return true;d->native_dictionary_error=true;return false;}
void lg_md_release(Dictionary d)
{if(d->native_metadata && md_release)md_release(d);d->native_metadata=false;}
bool lg_md_cost_restore(Dictionary d,Parse_Options o)
{int rc=cost_transfer(d,o,0);if(rc==1){o->dialect.dict=d;d->cached_dialect=&o->dialect;}return rc>=0;}
bool lg_md_cost_take(Dictionary d,Parse_Options o)
{
 int rc=cost_transfer(d,o,1);free(o->dialect.cost_table);o->dialect.cost_table=NULL;if(rc!=1)lg_md_cost_release(o);
 return rc==1;
}
void lg_md_cost_release(Parse_Options o) {if(cost_release)cost_release(o);}
float lg_md_cost(Parse_Options o,unsigned int i)
{if(o->dialect.cost_table)return o->dialect.cost_table[i];return cost_read?cost_read(o,i):10000.0f;}
/* Metadata import/export primitives. Strings supplied by Lisp are copied. */
API(Dictionary,lg_md_affix,(Dictionary d)){return d->affix_table;}
API(unsigned int,lg_md_af_count,(Dictionary a,int c,int regex)){Afdict_class *x=AFCLASS(a,c);return regex?x->Nregexes:x->length;}
API(const char *,lg_md_af_string,(Dictionary a,int c,int i)){return AFCLASS(a,c)->string[i];}
API(Regex_node *,lg_md_af_regex,(Dictionary a,int c,int i)){return AFCLASS(a,c)->regex[i];}
API(Regex_node *,lg_md_regex_root,(Dictionary a)){return a->regex_root;}
API(Regex_node *,lg_md_regex_next,(Regex_node *r)){return r->next;}
API(const char *,lg_md_regex_text,(Regex_node *r,int k)){return k?r->pattern:r->name;}
API(int,lg_md_regex_int,(Regex_node *r,int k)){return k?r->capture_group:r->neg;}
API(int,lg_md_pre_suf,(Dictionary a)){return lg_ap_views(a)->pre_suf_class_exists;}
API(void,lg_md_clear_affix,(Dictionary a))
{free_anysplit(a);lg_md_free_affix_classes(a);free_regexs(a->regex_root);a->regex_root=NULL;a->pre_suf_class_exists=false;}
API(void,lg_md_affix_begin,(Dictionary a,int pre))
{a->afdict_class=calloc(AFDICT_NUM_ENTRIES,sizeof(Afdict_class));a->pre_suf_class_exists=pre;}
API(void,lg_md_class_begin,(Dictionary a,int c,unsigned int n,unsigned int r))
{Afdict_class *x=AFCLASS(a,c);x->length=n;x->Nregexes=r;x->string=n?calloc(n,sizeof(char *)):NULL;x->regex=r?calloc(r,sizeof(Regex_node *)):NULL;}
API(void,lg_md_class_string,(Dictionary a,int c,int i,const char *s))
{AFCLASS(a,c)->string[i]=string_set_add(s,a->string_set);}
API(int,lg_md_add_regex,(Dictionary a,int c,int i,const char *name,const char *pattern,int neg,int cg))
{
 Regex_node *r=regex_new(string_set_add(name,a->string_set),pattern);r->neg=neg;r->capture_group=cg;
 if(c<0){Regex_node **p=&a->regex_root;while(*p)p=&(*p)->next;*p=r;}else AFCLASS(a,c)->regex[i]=r;
 return compile_regexs(r,a->patterns_owner?NULL:a); /* Lisp checked its names */
}
API(int,lg_md_affix_finish,(Dictionary a)){return anysplit_init(a);}
API(unsigned int,lg_md_tag_count,(Dictionary d)){return d->dialect_tag.num;}
API(const char *,lg_md_tag,(Dictionary d,unsigned int i)){return d->dialect_tag.name[i];}
API(unsigned int,lg_md_dialect_count,(Dictionary d,int k)){return d->dialect?(k?d->dialect->num_sections:d->dialect->num_table_tags):0;}
API(int,lg_md_has_dialect,(Dictionary d)){return d->dialect!=NULL;}
/* Section 0 is the default-section slot: read_dialect() sets only its index,
   never its name (uninitialized memory from realloc), so it has no name. */
API(const char *,lg_md_dialect_name,(Dictionary d,int k,unsigned int i)){return k?(i?d->dialect->section[i].name:NULL):d->dialect->table[i].name;}
API(float,lg_md_dialect_cost,(Dictionary d,unsigned int i)){return d->dialect->table[i].cost;}
API(unsigned int,lg_md_dialect_index,(Dictionary d,unsigned int i)){return d->dialect->section[i].index;}
API(void,lg_md_clear_dialect,(Dictionary d))
{free_dialect(d->dialect);d->dialect=NULL;free(d->dialect_tag.name);string_id_delete(d->dialect_tag.set);memset(&d->dialect_tag,0,sizeof(d->dialect_tag));d->dialect_tag.set=string_id_create();d->cached_dialect=NULL;}
API(void,lg_md_add_tag,(Dictionary d,const char *s)){exptag_dialect_add(d,s);}
API(void,lg_md_dialect_begin,(Dictionary d,unsigned int n,unsigned int sections))
{d->dialect=dialect_alloc();d->dialect->num_table_tags=n;d->dialect->num_sections=sections;d->dialect->table=calloc(n,sizeof(dialect_tag));d->dialect->section=calloc(sections+1,sizeof(dialect_section_tag));}
API(void,lg_md_table,(Dictionary d,unsigned int i,const char *name,float cost))
{d->dialect->table[i]=(dialect_tag){string_set_add(name,d->string_set),cost};}
API(void,lg_md_section,(Dictionary d,unsigned int i,const char *name,unsigned int index))
{d->dialect->section[i]=(dialect_section_tag){name?string_set_add(name,d->string_set):NULL,index};if(i && name)string_id_add(name,d->dialect->section_set);}
API(const char *,lg_md_conf,(Parse_Options o)){return o->dialect.conf;}
API(float,lg_md_raw_cost,(Parse_Options o,unsigned int i)){return o->dialect.cost_table[i];}
API(int,lg_md_has_cost,(Parse_Options o)){return o->dialect.cost_table!=NULL;}
API(void,lg_md_cost_begin,(Parse_Options o,unsigned int n)){free(o->dialect.cost_table);o->dialect.cost_table=calloc(n+1,sizeof(float));}
API(void,lg_md_cost_set,(Parse_Options o,unsigned int i,float f)){o->dialect.cost_table[i]=f;}
API(void,lg_md_cost_failed,(Parse_Options o)){if(o->dialect.dict)o->dialect.dict->native_dictionary_error=true;}
/* Word graph and tokenizer slot import, before parser workspaces exist. */
extern void free_words(Sentence);
static void clear_token_views(Sentence s)
{
 free_words(s);s->word=NULL;s->length=0;wordgraph_delete(s);s->gword_node_num=0;s->lisp_words_pending=false;
 pool_delete(s->Exp_pool);pool_delete(s->X_node_pool);
 s->Exp_pool=pool_new(__func__,"Exp views",4096,sizeof(Exp),false,false,false);
 s->X_node_pool=pool_new(__func__,"X views",256,sizeof(X_node),false,false,false);
}
bool lg_nt_adopt(Sentence s)
{
 if(s->native_tokens || !s->dict->native_metadata || !nt_import)return true;
 int result=nt_import(s);
 if(result==2)return true; /* Explicit raw-byte backend, before any import. */
 if(result!=1){if(nt_release)nt_release(s);s->lisp_tokenizer_error=true;return false;}
 clear_token_views(s);s->native_tokens=true;
 if(nt_publish(s)==1)return true;s->lisp_tokenizer_error=true;return false;
}
/* L-2.15d: the sentence's X nodes and expressions stay in Lisp (looked up,
 * pruned and expanded into disjuncts there, src/sentence-expressions.lisp);
 * every C reader of sent->word[i].x calls this first, and Lisp gives C
 * copies of them as they are then. */
static int (*nt_x_publish)(Sentence);
API(void,lg_nt_x_callback,(int (*f)(Sentence))){nt_x_publish=f;}
bool lg_nt_x_views(Sentence s)
{
 if(!s || !s->lisp_x_pending)return true;
 s->lisp_x_pending=false;
 if(nt_x_publish && nt_x_publish(s)==1)return true;
 s->lisp_x_pending=true;s->lisp_tokenizer_error=true;return false;
}
API(void,lg_nt_set_x_pending,(Sentence s,int v)){s->lisp_x_pending=v;}
/* L-2.15g: the sentence's words (the Wordgraph's Gwords, and each slot's
 * unsplit word, alternatives and words) stay in Lisp's records; a C reader
 * of them calls this first, and Lisp gives C copies of them (the slots
 * themselves, with their optional flags, are C's from the start). */
static int (*nt_word_publish)(Sentence);
API(void,lg_nt_word_callback,(int (*f)(Sentence))){nt_word_publish=f;}
bool lg_nt_word_views(Sentence s)
{
 if(!s || !s->lisp_words_pending)return true;
 s->lisp_words_pending=false;
 if(nt_word_publish && nt_word_publish(s)==1)return true;
 s->lisp_words_pending=true;s->lisp_tokenizer_error=true;return false;
}
API(void,lg_nt_set_words_pending,(Sentence s,int v)){s->lisp_words_pending=v;}
API(int,lg_nt_words_pending,(Sentence s)){return s->lisp_words_pending;}
API(int,lg_nt_word_views_now,(Sentence s)){return lg_nt_word_views(s);}
/* A slot's unsplit word, alternatives and words, its optional flag, X
 * nodes and disjuncts kept. */
API(void,lg_nt_slot_fill,(Sentence s,unsigned int i,const char *text,int na,int nw))
{Word *w=&s->word[i];free((void *)w->alternatives);free(w->gwords);w->unsplit_word=text?string_set_add(text,s->string_set):NULL;w->alternatives=na<0?NULL:calloc(na+1,sizeof(char *));w->gwords=nw<0?NULL:calloc(nw+1,sizeof(Gword *));}
API(int,lg_nt_x_pending,(Sentence s)){return s->lisp_x_pending;}
API(int,lg_nt_x_views_now,(Sentence s)){return lg_nt_x_views(s);}
/* Whether lg_nt_adopt() will import this sentence's tokens into Lisp. */
API(int,lg_nt_will_import,(Sentence s)){return !s->native_tokens && s->dict->native_metadata && nt_import!=NULL;}
void lg_nt_release(Sentence s){if(s->native_tokens && nt_release)nt_release(s);s->native_tokens=false;}
API(int,lg_nt_native,(Sentence s)){return s->native_tokens;}
/* Rebuilding the views changes the sentence's length (field 0) and its
   tokenizer error (field 10) here, outside the Lisp parse controller: tell
   the sentence's Lisp owner, or its next parse republishes the stale values
   (a failed view parsed; free_words() on a NULL word array of old length). */
API(int,lg_nt_refresh,(Sentence s))
{
 if(!s->native_tokens || s->Disjunct_pool)return 0;
 clear_token_views(s);
 int ok=nt_publish(s)==1;
 s->lisp_tokenizer_error=!ok;
 lg_so_sentence_changed(s,0);lg_so_sentence_changed(s,10);
 return ok;
}
API(Gword *,lg_nt_root,(Sentence s)){return s->wordgraph;}
API(uint64_t,lg_nt_number,(Gword *w)){return w->node_num;}
API(int,lg_nt_count,(Gword *w,int k))
{Gword **a=k==0?w->next:k==1?w->prev:k==2?(Gword **)w->hier_position:w->null_subwords;return a?(int)gwordlist_len((const Gword **)a):-1;}
API(Gword *,lg_nt_at,(Gword *w,int k,unsigned int i))
{Gword **a=k==0?w->next:k==1?w->prev:k==2?(Gword **)w->hier_position:w->null_subwords;return a[i];}
API(unsigned int,lg_nt_length,(Sentence s)){return s->length;}
API(int,lg_nt_optional,(Sentence s,unsigned int i)){return s->word[i].optional;}
API(const char *,lg_nt_unsplit,(Sentence s,unsigned int i)){return s->word[i].unsplit_word;}
API(int,lg_nt_slot_count,(Sentence s,unsigned int i,int k))
{void **a=k?(void **)s->word[i].gwords:(void **)s->word[i].alternatives;int n=0;if(!a)return -1;while(a[n])n++;return n;}
API(const char *,lg_nt_alt,(Sentence s,unsigned int i,unsigned int j)){return s->word[i].alternatives[j];}
API(Gword *,lg_nt_gword,(Sentence s,unsigned int i,unsigned int j)){return s->word[i].gwords[j];}
API(Gword *,lg_nt_xword,(X_node *x)){return (Gword *)x->word;}
API(Gword *,lg_nt_new,(Sentence s,const char *text,uint64_t num))
{Gword *w=gword_new(s,text);if(!s->wordgraph)s->wordgraph=w;w->node_num=num;if(s->gword_node_num<=num)s->gword_node_num=num+1;return w;}
API(void,lg_nt_text,(Sentence s,Gword *w,int k,const char *text))
{const char *v=text?string_set_add(text,s->string_set):NULL;if(k)w->regex_name=v;else w->label=v;}
API(void,lg_nt_list,(Gword *w,int k,unsigned int n))
{Gword ***p=k==0?&w->next:k==1?&w->prev:k==2?(Gword ***)&w->hier_position:&w->null_subwords;*p=calloc(n+1,sizeof(Gword *));}
API(void,lg_nt_list_set,(Gword *w,int k,unsigned int i,Gword *v))
{Gword **a=k==0?w->next:k==1?w->prev:k==2?(Gword **)w->hier_position:w->null_subwords;a[i]=v;}
API(void,lg_nt_slots,(Sentence s,unsigned int n)){s->word=calloc(n,sizeof(Word));s->length=n;}
API(void,lg_nt_slot,(Sentence s,unsigned int i,const char *text,int optional,int na,int nw))
{Word *w=&s->word[i];w->unsplit_word=text?string_set_add(text,s->string_set):NULL;w->optional=optional;w->alternatives=na<0?NULL:calloc(na+1,sizeof(char *));w->gwords=nw<0?NULL:calloc(nw+1,sizeof(Gword *));}
API(void,lg_nt_slot_alt,(Sentence s,unsigned int i,unsigned int j,const char *text)){s->word[i].alternatives[j]=string_set_add(text,s->string_set);}
API(void,lg_nt_slot_gword,(Sentence s,unsigned int i,unsigned int j,Gword *w)){s->word[i].gwords[j]=w;}
API(X_node *,lg_nt_xnew,(Sentence s,const char *text,Gword *w,Exp *e,X_node *next))
{X_node *x=pool_alloc(s->X_node_pool);*x=(X_node){string_set_add(text,s->string_set),e,next,w};return x;}
API(Exp *,lg_nt_exp_new,(Sentence s)){Exp *e=pool_alloc(s->Exp_pool);memset(e,0,sizeof(*e));return e;}
API(void,lg_nt_xslot,(Sentence s,unsigned int i,X_node *x)){s->word[i].x=x;}
API(void,lg_md_conf_view,(Parse_Options o,const char *conf)){free(o->dialect.conf);o->dialect.conf=strdup(conf);}
API(unsigned int,lg_md_records,(Dictionary d,int k))
{if(k==0)return d->affix_table && d->affix_table->afdict_class?17:0;if(k==1)return d->dialect_tag.num;return d->dialect?d->dialect->num_table_tags:0;}
/* Exported regression entry points; internal setup/accessors remain private. */
API(int,lg_md_setup_view,(Dictionary d,Parse_Options o)){return setup_dialect(d,o);}
API(float,lg_md_cost_value,(Parse_Options o,unsigned int i)){return lg_md_cost(o,i);}
/* L-2.17d.  The word patterns (4.0.regex) and the affix file (4.0.affix),
 * read and prepared in Lisp (src/word-patterns.lisp).  The affix table is
 * then a dictionary with only its names and defines, until a C reader asks
 * for the classes (lg_ap_views(), dict-common.h). */
static int (*ap_read)(Dictionary,const char *,const char *),(*ap_publish)(Dictionary);
API(void,lg_ap_callbacks,(int (*r)(Dictionary,const char *,const char *),int (*p)(Dictionary))){ap_read=r;ap_publish=p;}
/* 1: read; 0: an error, reported; -1: C must read them. */
int lg_ap_read(Dictionary d,const char *regex_name,const char *affix_name)
{return ap_read?ap_read(d,regex_name,affix_name):-1;}
API(Dictionary,lg_ap_shell,(Dictionary d,const char *name))
{
 Dictionary a=calloc(1,sizeof(struct Dictionary_s));
 a->string_set=string_set_create();a->lang=string_set_add(d->lang,a->string_set);a->name=string_set_add(name,a->string_set);
 a->line_number=1;a->dfine.set=string_id_create();a->patterns_owner=d;
 d->affix_table=a;d->patterns_owner=d;
 return a;
}
API(void,lg_ap_set_pending,(Dictionary d)){d->lisp_patterns_pending=true;}
API(int,lg_ap_pending,(Dictionary d)){return d->lisp_patterns_pending;}
API(void,lg_ap_clear_patterns,(Dictionary d)){free_regexs(d->regex_root);d->regex_root=NULL;}
/* On an error C has an empty copy, and the sentence is rejected. */
Dictionary lg_ap_make_views(Dictionary d)
{
 Dictionary o=d->patterns_owner,a=o->affix_table;
 o->lisp_patterns_pending=false;
 if(ap_publish(o)==1)return d;
 lg_ap_clear_patterns(o);lg_md_clear_affix(a);lg_md_affix_begin(a,0);
 lg_md_class_begin(a,AFDICT_INFIXMARK,1,0);lg_md_class_string(a,AFDICT_INFIXMARK,0,"");
 o->native_dictionary_error=true;
 return d;
}
API(int,lg_ap_views_now,(Dictionary d)){bool old=d->native_dictionary_error;d->native_dictionary_error=false;lg_ap_views(d);
 bool failed=d->native_dictionary_error;d->native_dictionary_error=old||failed;return !failed;}
