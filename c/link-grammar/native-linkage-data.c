/* L-2.14l: explicit views of Lisp linkage records. LGPL 2.1. */
#include "native-linkage-data.h"
#include "native-disjunct-data.h"
#include "api-structures.h"
#include "linkage/linkage.h"
#include "tokenize/wordgraph.h"
#include "disjunct-utils.h"
#include "string-set.h"
#include "post-process/post-process.h"
#include <string.h>
#include "dict-common/dict-common.h"
#include "connectors.h"
#include "dict-common/dict-affix.h"
#include "tokenize/tok-structures.h"
#include "error.h"
#define API(t,n,a) link_public_api(t) n a;t n a
static int (*callback)(Linkage,uint64_t,int);
static void (*release_callback)(uint64_t);
static uint64_t serial;
API(void,lg_lk_callbacks,(int(*f)(Linkage,uint64_t,int),void(*r)(uint64_t))){callback=f;release_callback=r;}
bool lg_lk_action(Linkage l,int op){if(!l->native_linkage_id)return true;if(callback(l,l->native_linkage_id,op)==1)return true;l->sent->lisp_post_process_error=true;return false;}
bool lg_lk_adopt(Linkage l){if(!l->sent->native_tokens||!callback)return true;if(!l->native_linkage_id){if(serial==UINT64_MAX){l->sent->lisp_post_process_error=true;return false;}l->native_linkage_id=++serial;}return lg_lk_action(l,0);}
void lg_lk_release(Linkage l){if(l->native_linkage_id&&release_callback)release_callback(l->native_linkage_id);l->native_linkage_id=0;l->lisp_views_pending=false;}
/* L-2.15e: C's copies of a linkage's Lisp record, made when C reads them. */
bool lg_lk_views(Linkage l)
{
 if(!l || !l->lisp_views_pending)return true;
 l->lisp_views_pending=false;
 if(lg_lk_action(l,1))return true;
 l->lisp_views_pending=true;return false;
}
bool lg_lk_reader(Linkage l){return lg_kd_parse_views(l->sent) && lg_lk_views(l);}
bool lg_lk_reader_all(Sentence s)
{
 if(!lg_kd_parse_views(s))return false;
 if(s->lnkages)for(size_t i=0;i<s->num_linkages_alloced;i++)if(!lg_lk_views(&s->lnkages[i]))return false;
 return true;
}
API(void,lg_lk_set_views_pending,(Linkage l,int v)){l->lisp_views_pending=v;}
API(int,lg_lk_views_pending,(Linkage l)){return l->lisp_views_pending;}
API(int,lg_lk_views_now,(Linkage l)){return lg_lk_views(l);}
API(uint64_t,lg_lk_id,(Linkage l)){return l->native_linkage_id;}
/* L-2.15e: where the id is in a linkage, for Lisp to read it without a call. */
API(unsigned int,lg_lk_id_offset,(void)){return (unsigned int)offsetof(struct Linkage_s,native_linkage_id);}
/* L-2.14t: linkages made in Lisp from the native records. */
static int (*process_callback)(Sentence,void *,Linkage,Parse_Options);
API(void,lg_lk_set_process,(int(*f)(Sentence,void *,Linkage,Parse_Options))){process_callback=f;}
/* L-2.14z: whether lg_lk_process() would ask Lisp (the Lisp linkage loop asks it directly). */
API(int,lg_lk_process_ready,(Sentence s)){return process_callback&&s->native_tokens&&callback;}
int lg_lk_process(Sentence s,void *p,Linkage l,Parse_Options o){
 if(!process_callback||!s->native_tokens||!callback)return 2;
 return process_callback(s,p,l,o);
}
/* L-2.14u: the displayed words made in Lisp. */
static int (*display_callback)(Linkage,Parse_Options);
API(void,lg_lk_set_display,(int(*f)(Linkage,Parse_Options))){display_callback=f;}
int lg_lk_display(Linkage l,Parse_Options o){
 if(!display_callback||!l->native_linkage_id||!l->sent->native_tokens||!callback)return 2;
 return display_callback(l,o);
}
/* What compute_chosen_words() reads of the dictionary and the options. */
API(long,lg_lk_display_info,(Sentence s,Parse_Options o,int f)){
 switch(f){case 0:return (unsigned char)INFIX_MARK(s->dict->affix_table);case 1:return o->display_morphology;
 case 2:return o->twopass_length;case 3:return test_enabled("removeZZZ")?1:0;default:return -1;}
}
/* wordgraph_null_join(): the display node C adds for null morphemes. */
API(Gword *,lg_lk_null_join,(Sentence s,const char *subword,Gword **words,unsigned int n)){
 Gword *g=gword_new(s,subword);g->status|=WS_PL;g->label="NJ";g->null_subwords=NULL;
 g->start=words[0]->start;g->end=words[n-1]->end;
 for(unsigned int i=0;i<n;i++)gwordlist_append(&g->null_subwords,words[i]);
 return g;
}
/* The id lg_lk_adopt() would give, for a record Lisp makes itself. */
API(uint64_t,lg_lk_new_id,(Linkage l)){if(serial==UINT64_MAX)return 0;l->native_linkage_id=++serial;return l->native_linkage_id;}
/* What sane_linkage_morphism() reads of the sentence and options. */
API(long,lg_lk_sent_info,(Sentence s,Parse_Options o,int f)){
 switch(f){case 0:return s->null_count;case 1:return s->length;case 2:return o->islands_ok;
 case 3:return s->dict->affix_table && lg_ap_views(s->dict->affix_table)->regex_root;case 4:return IS_GENERATION(s->dict);default:return -1;}
}
/* What intersect_strings() reads of a connector descriptor. */
API(const char *,lg_lk_desc_string,(condesc_t *d)){return d->more->string;}
API(uint64_t,lg_lk_desc_letters,(condesc_t *d)){return d->lc_letters;}
API(int,lg_lk_desc_uc,(condesc_t *d,int f)){return f?d->more->uc_length:d->more->uc_start;}
/* L-2.15h: what lk-capture-info reads of a linkage, in one call. */
API(const char *,lg_lk_info_read,(Linkage l,int64_t *v,float *cost)){
 v[0]=l->num_words;v[1]=l->num_links;v[2]=l->lifo.N_violations;v[3]=l->lifo.unused_word_cost;v[4]=l->lifo.link_cost; v[5]=l->lifo.index;v[6]=l->dupe;v[7]=l->is_sent_long;*cost=l->lifo.disjunct_cost;return l->lifo.pp_violation_msg;
}
API(const char *,lg_lk_string,(Linkage l,const char *s)){return string_set_add(s,l->sent->string_set);}
API(unsigned int,lg_lk_capacity,(Linkage l)){return l->lasz;}
API(void,lg_lk_active,(Linkage l,unsigned int words,unsigned int links)){l->num_words=words;l->num_links=links;}
API(const char *,lg_lk_word,(Linkage l,unsigned int i)){lg_lk_views(l);return l->word?l->word[i]:NULL;}
API(const char *,lg_lk_message,(Linkage l)){return l->lifo.pp_violation_msg;}
API(unsigned int,lg_lk_path_count,(Linkage l,int display)){lg_lk_views(l);Gword **p=display?l->wg_path_display:l->wg_path;unsigned int n=0;if(p)while(p[n])n++;return n;}
API(Gword *,lg_lk_path_word,(Linkage l,int display,unsigned int i)){lg_lk_views(l);return (display?l->wg_path_display:l->wg_path)[i];}
API(void,lg_lk_reset_view,(Linkage l,unsigned int nw,unsigned int nl,int words,unsigned int np,unsigned int nd)){
 free((void *)l->word);free(l->chosen_disjuncts);free(l->link_array);gwordlist_free(l->wg_path);gwordlist_free(l->wg_path_display);
 l->word=NULL;l->chosen_disjuncts=NULL;l->link_array=NULL;l->wg_path=l->wg_path_display=NULL;
 l->num_words=nw;l->num_links=nl;l->cdsz=nw;l->lasz=nl;
 l->chosen_disjuncts=calloc(nw?nw:1,sizeof(Disjunct *));l->link_array=calloc(nl?nl:1,sizeof(Link));
 if(words)l->word=calloc(nw?nw:1,sizeof(char *));
 if(np)l->wg_path=calloc(np+1,sizeof(Gword *));if(nd)l->wg_path_display=calloc(nd+1,sizeof(Gword *));
}
API(void,lg_lk_fill_word,(Linkage l,unsigned int i,Disjunct *d,const char *word)){l->chosen_disjuncts[i]=d;if(l->word)l->word[i]=string_set_add(word,l->sent->string_set);}
API(void,lg_lk_fill_link,(Linkage l,unsigned int i,int lw,int rw,Connector *lc,Connector *rc,const char *name,int present)){l->link_array[i]=(Link){lw,rw,lc,rc,present?string_set_add(name,l->sent->string_set):NULL};}
API(void,lg_lk_fill_path,(Linkage l,int display,unsigned int i,Gword *w)){(display?l->wg_path_display:l->wg_path)[i]=w;}
API(void,lg_lk_fill_info,(Linkage l,int index,int violations,int unused,int length,float cost,int dupe,int islong,const char *message,int present)){
 l->lifo.index=index;l->lifo.N_violations=violations;l->lifo.unused_word_cost=unused;l->lifo.link_cost=length;l->lifo.disjunct_cost=cost;l->dupe=dupe;l->is_sent_long=islong;l->lifo.pp_violation_msg=present?string_set_add(message,l->sent->string_set):NULL;
}
/* The platform qsort is a scalar ordering primitive only. Lisp owns the
 * order vector and duplicate policy; no linkage records are sorted here. */
typedef struct {Linkage view;unsigned int index;char padding[sizeof(struct Linkage_s)-sizeof(Linkage)-sizeof(unsigned int)];} lk_order;
extern int VDAL_compare_linkages(Linkage,Linkage);
static int order_compare(const void *a,const void *b){return VDAL_compare_linkages(((const lk_order *)a)->view,((const lk_order *)b)->view);}
extern int VDAL_compare_linkages_c(Linkage,Linkage);
API(void *,lg_lk_order,(Sentence s)){
 size_t n=s->num_linkages_alloced;lk_order *a=calloc(n?n:1,sizeof(*a));
 struct Linkage_s *expected=NULL;
 if(lg_pp_verifying()){if(!lg_lk_reader_all(s))return a;expected=malloc(n*sizeof(*expected));memcpy(expected,s->lnkages,n*sizeof(*expected));lg_qsort(expected,n,sizeof(*expected),(int(*)(const void *,const void *))VDAL_compare_linkages_c);}
 for(size_t i=0;i<n;i++){a[i].view=&s->lnkages[i];a[i].index=i;}lg_qsort(a,n,sizeof(*a),order_compare);
 if(expected){bool same=!s->lisp_post_process_error;for(size_t i=0;i<n&&same;i++)same=a[i].view->native_linkage_id==expected[i].native_linkage_id&&a[i].view->dupe==expected[i].dupe;
 if(same)lg_pp_note(11);else{lg_pp_note(5);s->lisp_post_process_error=true;prt_error("Native linkage ordering differs from C\n");}free(expected);}
 return a;
}
API(unsigned int,lg_lk_order_index,(lk_order *a,unsigned int i)){return a[i].index;}
API(void,lg_lk_order_free,(void *a)){free(a);}
API(void,lg_lk_reorder,(Sentence s,const unsigned int *order,unsigned int n)){
 struct Linkage_s *old=malloc(n*sizeof(*old));memcpy(old,s->lnkages,n*sizeof(*old));for(unsigned int i=0;i<n;i++)s->lnkages[i]=old[order[i]];free(old);
}
API(unsigned int *,lg_lk_indices,(unsigned int n)){return calloc(n?n:1,sizeof(unsigned int));}
API(void,lg_lk_index_set,(unsigned int *a,unsigned int i,unsigned int value)){a[i]=value;}
API(void,lg_lk_keep,(Sentence s,const unsigned int *order,unsigned int total,unsigned int kept)){
 struct Linkage_s *old=malloc(total*sizeof(*old));memcpy(old,s->lnkages,total*sizeof(*old));for(unsigned int i=0;i<kept;i++)s->lnkages[i]=old[order[i]];free(old);
}
