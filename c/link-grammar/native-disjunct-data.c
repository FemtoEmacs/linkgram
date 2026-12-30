/* L-2.14k: native connector/disjunct DAGs and retry snapshots. LGPL 2.1.
 * Original packed construction buffers are freed. Stable C views serve
 * counting/linkage consumers. Connector descriptors remain dictionary-owned. */
#include "native-disjunct-data.h"
#include "native-linkage-data.h"
#include "api-structures.h"
#include "native-sentence-data.h"
#include "dict-common/dict-common.h"
#include "disjunct-utils.h"
#include "tokenize/word-structures.h"
#include "tokenize/tok-structures.h"
#include "string-set.h"
#include <string.h>
#define API(t,n,a) link_public_api(t) n a;t n a
static int (*block_callback)(Sentence,Tracon_sharing *,uint64_t,int);
static void (*block_release)(uint64_t);
static uint64_t serial;
API(void,lg_kd_callbacks,(int (*b)(Sentence,Tracon_sharing *,uint64_t,int),void (*r)(uint64_t))) {block_callback=b;block_release=r;}
bool lg_kd_action(Sentence s,Tracon_sharing *t,int op)
{if(!t->native_id)return true;if(block_callback(s,t,t->native_id,op)==1)return true;if(s)s->lisp_power_prune_error=true;return false;}
void lg_kd_release(uint64_t id){if(id && block_release)block_release(id);}
/* L-2.15a: the block Lisp packed for parsing gets C copies only when a C
 * reader asks (src/disjunct-storage.lisp, operation 7); the sentence's
 * linkages made in Lisp then get pointers to them. Every C function that
 * reads the block, or a linkage's chosen disjuncts and link connectors,
 * calls this first. */
bool lg_kd_parse_views(Sentence s)
{
 if(!s || !s->lisp_parse_views_pending)return true;
 s->lisp_parse_views_pending=false;
 if(!block_callback || !s->native_dc_id)return true;
 /* On failure the copies stay missing: every later reader fails too. */
 if(block_callback(s,NULL,s->native_dc_id,7)!=1){s->lisp_parse_views_pending=true;s->lisp_power_prune_error=true;return false;}
 if(s->lnkages)
  for(size_t i=0;i<s->num_linkages_alloced;i++)
   if(s->lnkages[i].native_linkage_id && !lg_lk_action(&s->lnkages[i],1))return false;
 return true;
}
API(int,lg_kd_parse_views_now,(Sentence s)){return lg_kd_parse_views(s);}
API(void,lg_kd_set_parse_pending,(Sentence s,int v)){s->lisp_parse_views_pending=v;}
API(int,lg_kd_parse_pending,(Sentence s)){return s->lisp_parse_views_pending;}
bool lg_kd_adopt(Sentence s,Tracon_sharing *t)
{
 if(!s->native_tokens || !block_callback)return true;
 t->native_id=++serial;
 if(!t->is_pruning)s->native_dc_id=t->native_id;
 if(!lg_kd_action(s,t,0))return false;
 return true;
}
API(uint64_t,lg_kd_id,(Tracon_sharing *t)){return t->native_id;}
API(int,lg_kd_phase,(Tracon_sharing *t)){return t->is_pruning;}
API(unsigned int,lg_kd_count,(Tracon_sharing *t,int c)){return c?(unsigned int)(t->cblock-t->cblock_base):(unsigned int)(t->dblock-t->dblock_base);}
API(unsigned int,lg_kd_size,(int c)){return c?sizeof(Connector):sizeof(Disjunct);}
API(void *,lg_kd_record,(Tracon_sharing *t,int c,unsigned int i)){return c?(void *)&t->cblock_base[i]:(void *)&t->dblock_base[i];}
API(void *,lg_kd_pointer,(void *p,int con,int k))
{if(con){Connector *c=p;return k?(void *)c->desc:c->next;}Disjunct *d=p;switch(k){case 0:return d->next;case 1:return d->left;case 2:return d->right;default:return d->originating_gword;}}
API(int,lg_kd_cfield,(Connector *c,int k)){switch(k){case 0:return c->nearest_word;case 1:return c->farthest_word;case 2:return c->refcount;case 3:return c->prune_pass;case 4:return c->multi;case 5:return c->shallow;case 6:return c->tracon_id;default:return c->exp_pos;}}
API(float,lg_kd_cost,(Disjunct *d)){return d->cost;}
API(const char *,lg_kd_text,(Disjunct *d)){return d->word_string;}
API(gword_set *,lg_kd_origins,(void *p,int con)){return con?(gword_set *)((Connector *)p)->originating_gword:((Disjunct *)p)->originating_gword;}
API(gword_set *,lg_kd_gs_next,(gword_set *g)){return g->next;}
API(Gword *,lg_kd_gs_word,(gword_set *g)){return g->o_gword;}
API(Disjunct *,lg_kd_head,(Sentence s,unsigned int w)){return s->word[w].d;}
API(void,lg_kd_head_set,(Sentence s,unsigned int w,Disjunct *d)){s->word[w].d=d;}
API(unsigned int,lg_kd_tracon_count,(Tracon_sharing *t,int dir)){return t->tracon_list?t->tracon_list->entries[dir]:0;}
API(int,lg_kd_has_tracons,(Tracon_sharing *t)){return t->tracon_list!=NULL;}
API(unsigned int,lg_kd_tracon_index,(Tracon_sharing *t,int dir,unsigned int i)){return t->tracon_list->table[dir][i];}
API(unsigned int,lg_kd_ncu,(Tracon_sharing *t,int dir,unsigned int w)){return t->num_cnctrs_per_word[dir]?t->num_cnctrs_per_word[dir][w]:0;}
API(void,lg_kd_new_view,(Sentence s,Tracon_sharing *t))
{
 size_t co=(char *)t->cblock_base-(char *)t->memblock,du=t->dblock-t->dblock_base,cu=t->cblock-t->cblock_base;
 for(int i=0;i<2;i++){if(t->csid[i])tracon_set_delete(t->csid[i]);t->csid[i]=NULL;}
 free(t->memblock);for(size_t w=0;w<s->length;w++)s->word[w].d=NULL;t->memblock=calloc(1,t->memblock_sz?t->memblock_sz:1);
 t->cblock_base=(Connector *)((char *)t->memblock+co);t->dblock=t->dblock_base+du;t->cblock=t->cblock_base+cu;
 
 free(t->uc_seen[0]);t->uc_seen[0]=t->uc_seen[1]=NULL;
 if(!t->is_pruning)s->dc_memblock=t->memblock;
}
API(void,lg_kd_fill_d,(Sentence s,Disjunct *d,Disjunct *next,Connector *left,Connector *right,gword_set *gs,const char *text,float cost))
{d->next=next;d->left=left;d->right=right;d->originating_gword=gs;d->is_category=false;d->word_string=string_set_add(text,s->dict->string_set);d->cost=cost;}
API(void,lg_kd_fill_c,(Connector *c,Connector *next,condesc_t *desc,int nearest,int farthest,int refs,int pass,int multi,int shallow,int id,int pos))
{c->next=next;c->desc=desc;c->nearest_word=nearest;c->farthest_word=farthest;c->refcount=refs;c->prune_pass=pass;c->multi=multi;c->shallow=shallow;c->tracon_id=id;c->exp_pos=pos;}
API(void,lg_kd_fill_origin,(Connector *c,gword_set *g)){c->originating_gword=g;}
/* Origin views are immutable C wordgraph sets; newly changed sets join the
 * wordgraph's existing allocation chain and are freed with that graph. */
API(gword_set *,lg_kd_origin_add,(gword_set *tail,Gword *w))
{gword_set *g=calloc(1,sizeof(*g));g->o_gword=w;g->next=tail;g->chain_next=w->gword_set_head.chain_next;w->gword_set_head.chain_next=g;return g;}
API(void,lg_kd_meta_begin,(Sentence s,Tracon_sharing *t,int shared,unsigned int n0,unsigned int n1))
{
 if(t->tracon_list){free(t->tracon_list->table[0]);free(t->tracon_list->table[1]);free(t->tracon_list);t->tracon_list=NULL;}
 free(t->num_cnctrs_per_word[0]);t->num_cnctrs_per_word[0]=t->num_cnctrs_per_word[1]=NULL;
 if(shared){t->tracon_list=calloc(1,sizeof(Tracon_list));unsigned int n[2]={n0,n1};for(int d=0;d<2;d++){t->tracon_list->entries[d]=t->tracon_list->table_size[d]=n[d];t->tracon_list->table[d]=calloc(n[d],sizeof(uint32_t));}}
 if(t->is_pruning){t->num_cnctrs_per_word[0]=calloc(2*s->length,sizeof(unsigned int));t->num_cnctrs_per_word[1]=t->num_cnctrs_per_word[0]+s->length;}
}
API(void,lg_kd_meta_index,(Tracon_sharing *t,int dir,unsigned int i,unsigned int index)){t->tracon_list->table[dir][i]=index;}
API(void,lg_kd_meta_ncu,(Tracon_sharing *t,int dir,unsigned int w,unsigned int n)){t->num_cnctrs_per_word[dir][w]=n;}
API(void,lg_kd_encoding,(Sentence s,int n)){s->min_len_encoding=n;s->min_len_multi_pruning=0;lg_so_sentence_changed(s,8);lg_so_sentence_changed(s,9);}
/* L-2.14p: the native disjunct builder reads each X node's word origins
 * (the gword_set build_sentence_disjuncts() gives build_disjuncts_for_exp()). */
API(const gword_set *,lg_kd_x_origins,(X_node *x)){return &x->word->gword_set_head;}
/* L-2.15d: the origins of an X node of a word, from the word itself. */
API(const gword_set *,lg_kd_gword_origins,(Gword *w)){return &w->gword_set_head;}
/* L-2.14q: Lisp builds and packs the disjuncts for pruning
 * (src/native-disjuncts.lisp).  Its callback gets the sentence and options
 * and returns 1 with COUNTS = {disjuncts, connectors} of its packed block,
 * 0 when C must build them (an option it does not handle), -1 on error. */
static int (*native_build)(Sentence,Parse_Options,unsigned int *);
API(void,lg_kd_set_native_build,(int (*b)(Sentence,Parse_Options,unsigned int *))){native_build=b;}
int lg_kd_native_build(Sentence s,Parse_Options o,unsigned int *counts)
{
 if(!native_build || !s->native_tokens || IS_GENERATION(s->dict))return 0;
 return native_build(s,o,counts);
}
API(void,lg_kd_word_disjuncts,(Sentence s,unsigned int w,unsigned int n)){s->word[w].num_disjuncts=n;}
/* L-2.14r: Lisp packs the pruned disjuncts for parsing, from its records of
 * the block for pruning TS (src/native-disjuncts.lisp).  Its callback
 * returns 1 with COUNTS = {disjuncts, connectors} of its packed block,
 * 0 when C must pack them, -1 on error. */
static int (*native_parse_pack)(Sentence,Tracon_sharing *,unsigned int *);
API(void,lg_kd_set_native_parse_pack,(int (*p)(Sentence,Tracon_sharing *,unsigned int *))){native_parse_pack=p;}
API(unsigned int,lg_kd_next_id,(Tracon_sharing *t,int dir)){return t->next_id[dir];}
int lg_kd_native_parse_pack(Sentence s,Tracon_sharing *ts,unsigned int *counts)
{
 if(!native_parse_pack || !ts || !ts->native_id || IS_GENERATION(s->dict))return 0;
 return native_parse_pack(s,ts,counts);
}
