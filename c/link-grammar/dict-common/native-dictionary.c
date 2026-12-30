/* L-2.14i. Canonical dictionary import, then Lisp ownership. LGPL 2.1.
 * C retains an immutable matching index and connector descriptors. The
 * original expression pool is destroyed; later expressions are C views. */
#include "native-dictionary.h"
#include "dict-structures.h"
#include "dict-internals.h"
#include "dict-ram/dict-ram.h"
#include "dict-api.h"
#include "memory-pool.h"
#include "string-set.h"
#include "dict-file/read-dict.h"
#include <stdint.h>
#include <stdlib.h>
#include <string.h>
static int (*nd_import)(Dictionary);
static Exp *(*nd_read)(Dictionary, Dict_node *);
static int (*nd_publish)(Dictionary);
static void (*nd_release)(Dictionary);
link_public_api(void) lg_nd_callbacks(int (*a)(Dictionary), Exp *(*r)(Dictionary,Dict_node *), int (*p)(Dictionary), void (*f)(Dictionary));
void lg_nd_callbacks(int (*a)(Dictionary), Exp *(*r)(Dictionary,Dict_node *), int (*p)(Dictionary), void (*f)(Dictionary))
{ nd_import=a; nd_read=r; nd_publish=p; nd_release=f; }
static void clear_expressions(Dict_node *n)
{ if (!n) return; clear_expressions(n->left); clear_expressions(n->right); n->exp=NULL; }
/* L-2.17a. A dictionary whose words and expressions Lisp made as it read
 * the files (src/dictionary-records.lisp) has no tree in C: a C reader of
 * dict->root calls lg_nd_tree() first, and Lisp gives C a copy then. */
static int (*nd_tree)(Dictionary);
bool lg_nd_tree(Dictionary d)
{
 if (!d->lisp_tree_pending) return true;
 if (nd_tree && nd_tree(d)==1) { d->lisp_tree_pending=false; return true; }
 d->native_dictionary_error=true;
 prt_error("Error: Native dictionary tree failed.\n");
 return false;
}
bool lg_nd_adopt(Dictionary d)
{
 if (d->native_dictionary) return true; /* made in Lisp */
 /* Generation categories have additional expression owners, migrated later. */
 if (!nd_import || IS_GENERATION(d)) return true;
 if (nd_import(d) != 1) { if (nd_release) nd_release(d); prt_error("Error: Native dictionary import failed.\n"); return false; }
 clear_expressions(d->root);
 pool_delete(d->Exp_pool);
 d->Exp_pool=pool_new(__func__, "Exp views", 1024, sizeof(Exp), false, false, false);
 d->native_dictionary=true;
 lg_nd_index_install(d);
 return true;
}
void lg_nd_release(Dictionary d)
{ if (d->native_dictionary && nd_release) nd_release(d); d->native_dictionary=false; }
Dict_node *lg_nd_lookup(Dictionary d, Dict_node *list)
{
 if (!d->native_dictionary) return list;
 for (Dict_node *n=list; n; n=n->right) {
  n->exp=nd_read(d,n->left);
  if (!n->exp) { d->native_dictionary_error=true; prt_error("Error: Native dictionary expression read failed.\n"); dict_node_free_lookup(d,list); return NULL; }
 }
 return list;
}
bool lg_nd_publish(Dictionary d)
{ if (!lg_nd_tree(d)) return false; return !d->native_dictionary || (nd_publish && nd_publish(d)==1); }
#define ND_API(t,n,a) link_public_api(t) n a; t n a
ND_API(int,lg_nd_native,(Dictionary d)) { return d->native_dictionary; }
ND_API(Dict_node *,lg_nd_root,(Dictionary d)) { lg_nd_tree(d); return d->root; }
ND_API(Dict_node *,lg_nd_left,(Dict_node *n)) { return n->left; }
ND_API(Dict_node *,lg_nd_right,(Dict_node *n)) { return n->right; }
ND_API(const char *,lg_nd_word,(Dict_node *n)) { return n->string; }
ND_API(const char *,lg_nd_file,(Dict_node *n)) { return n->file; }
ND_API(Exp *,lg_nd_expression,(Dict_node *n)) { return n->exp; }
ND_API(void,lg_nd_attach,(Dict_node *n,Exp *e)) { n->exp=e; }
ND_API(unsigned int,lg_nd_field,(Exp *e,int field))
{
 switch(field) {
 case 0:return e->type; case 1:return e->pos;
 case 2:return e->type==CONNECTOR_type ? e->multi : e->tag_type;
 case 3:return e->type==CONNECTOR_type ? (unsigned char)e->dir : e->tag_id;
 case 4:return e->type==CONNECTOR_type ? e->farthest_word : 0;
 default:return 0;
 }
}
ND_API(float,lg_nd_cost,(Exp *e)) { return e->cost; }
ND_API(void *,lg_nd_edge,(Exp *e,int field))
{ return field==0 ? (void *) e->operand_next : field==1 ? (void *)e->operand_first : (void *)e->condesc; }
ND_API(Exp *,lg_nd_new_view,(Dictionary d)) { Exp *e=pool_alloc(d->Exp_pool); memset(e,0,sizeof(*e)); return e; }
ND_API(void,lg_nd_fill,(Exp *e,unsigned int type,unsigned int pos,unsigned int tag,unsigned int id,unsigned int farthest,float cost,void *first,Exp *next))
{
 e->type=type; e->pos=pos; e->cost=cost;
 if (type==CONNECTOR_type) { e->multi=tag; e->dir=id; e->farthest_word=farthest; e->condesc=first; }
 else { e->tag_type=tag; e->tag_id=id; e->operand_first=first; }
 e->operand_next=next;
}
/* Ownership diagnostics used by the native-storage regression. */
ND_API(uint64_t,lg_nd_view_records,(Dictionary d)) { return pool_num_elements_issued(d->Exp_pool); }

ND_API(Dict_node *,lg_nd_strict,(Dictionary d,const char *s)) {return strict_lookup_list(d,s);}

/* L-2.14x. The word index in Lisp. After the import, dictionary lookups
 * (bare, strict, wildcard, exists) are answered by Lisp's copy of the
 * dict-ram tree (src/word-index.lisp): it returns the matching tree nodes,
 * in the order of rdictionary_lookup(), and the lookup list is made from
 * them as dict-ram.c makes it. C's tree stays for reading and as oracle. */
typedef int (*nd_find_fn)(Dictionary, const char *, int, uintptr_t *, int);
static nd_find_fn nd_find;
static bool nd_index_enabled;
/* F answers the lookups of the dictionaries already indexed; ENABLED says
 * whether the next dictionaries imported are indexed. */
link_public_api(void) lg_nd_index_callback(nd_find_fn f, int enabled);
void lg_nd_index_callback(nd_find_fn f, int enabled) { nd_find=f; nd_index_enabled=(f!=NULL)&&enabled; }
/* KIND: 0 bare, 1 strict, 2 wildcard, 3 exists. */
static int nd_index_nodes(Dictionary d, const char *s, int kind, uintptr_t **out, uintptr_t *small, int cap)
{
 *out=small;
 int n=nd_find(d,s,kind,small,cap);
 if (n>cap) { *out=malloc(n*sizeof(uintptr_t)); int m=nd_find(d,s,kind,*out,n); if (m!=n) n=-1; }
 if (n<0) { d->native_dictionary_error=true; prt_error("Error: Native word index lookup failed.\n"); }
 return n;
}
static Dict_node *nd_index_list(Dictionary d, const char *s, int kind)
{
 uintptr_t small[64], *nodes;
 if (!lg_nd_tree(d)) return NULL;
 int n=nd_index_nodes(d,s,kind,&nodes,small,64);
 Dict_node *llist=NULL;
 for (int i=n-1; i>=0; i--) {
  Dict_node *dn=(Dict_node *)nodes[i], *copy=dict_node_new();
  dn->use_count++;
  *copy=*dn; copy->right=llist; copy->left=dn; llist=copy;
 }
 if (nodes!=small) free(nodes);
 return lg_nd_lookup(d,llist);
}
static Dict_node *nd_index_lookup(const Dictionary d, const char *s)
{ return nd_find ? nd_index_list(d,s,0) : dict_node_lookup(d,s); }
static Dict_node *nd_index_wild(Dictionary d, const char *s)
{ return nd_find ? nd_index_list(d,s,2) : dict_node_wild_lookup(d,s); }
static bool nd_index_exists(Dictionary d, const char *s)
{
 if (!nd_find) return dict_node_exists_lookup(d,s);
 uintptr_t small[1], *nodes;
 int n=nd_index_nodes(d,s,3,&nodes,small,1);
 if (n>0 && nodes[0]) ((Dict_node *)nodes[0])->use_count++;
 if (nodes!=small) free(nodes);
 return n>0;
}
bool lg_nd_index_install(Dictionary d)
{
 if (!d->native_dictionary || !nd_index_enabled) return false;
 d->lookup_list=nd_index_lookup; d->lookup_wild=nd_index_wild; d->exists_lookup=nd_index_exists;
 return true;
}
ND_API(int,lg_nd_indexed,(Dictionary d)) { return d->lookup_list==nd_index_lookup; }
ND_API(int,lg_nd_char_signed,(void)) { return ((char)-1)<0; }
ND_API(const char *,lg_nd_word_pointer,(Dict_node *n)) { return n->string; }
/* The oracle: dict-ram.c's own lookups, as node addresses. */
ND_API(int,lg_nd_c_find,(Dictionary d,const char *s,int kind,uintptr_t *buf,int cap))
{
 if (kind==3) { if (dict_node_exists_lookup(d,s)) { if (cap>0) buf[0]=1; return 1; } return 0; }
 Dict_node *l=(kind==0)?dict_node_lookup(d,s):(kind==1)?strict_lookup_list(d,s):dict_node_wild_lookup(d,s);
 int n=0;
 for (Dict_node *x=l; x; x=x->right) { if (n<cap) buf[n]=(uintptr_t)x->left; n++; }
 dict_node_free_lookup(d,l);
 return n;
}
ND_API(Dict_node *,lg_nd_lookup_list,(Dictionary d,const char *s)) { return dictionary_lookup_list(d,s); }
ND_API(Dict_node *,lg_nd_lookup_wild,(Dictionary d,const char *s)) { return dictionary_lookup_wild(d,s); }
ND_API(int,lg_nd_has_word,(Dictionary d,const char *s)) { return dict_has_word(d,s); }
ND_API(Dict_node *,lg_nd_list_next,(Dict_node *n)) { return n->right; }
ND_API(Dict_node *,lg_nd_list_node,(Dict_node *n)) { return n->left; }
ND_API(Exp *,lg_nd_list_exp,(Dict_node *n)) { return n->exp; }
ND_API(void,lg_nd_free_list,(Dictionary d,Dict_node *n)) { free_lookup_list(d,n); }
/* A failed expression read of a lookup made in Lisp, as lg_nd_lookup(). */
ND_API(void,lg_nd_fail,(Dictionary d)) { d->native_dictionary_error=true; prt_error("Error: Native dictionary expression read failed.\n"); }
/* L-2.17a: what src/dictionary-records.lisp calls. */
link_public_api(void) lg_nd_tree_callback(int (*f)(Dictionary));
void lg_nd_tree_callback(int (*f)(Dictionary)) { nd_tree=f; }
ND_API(int,lg_nd_tree_now,(Dictionary d)) { return lg_nd_tree(d); }
/* The files are read: the lookups are Lisp's from now on. */
ND_API(void,lg_nd_lisp_ready,(Dictionary d,int entries))
{ d->num_entries=entries; d->native_dictionary=true; d->lisp_tree_pending=true; lg_nd_index_install(d); }
ND_API(const char *,lg_nd_intern,(Dictionary d,const char *s)) { return string_set_add(s,d->string_set); }
ND_API(Dict_node *,lg_nd_new_node,(Dictionary d,const char *s,const char *file))
{
 Dict_node *n=dict_node_new();
 memset(n,0,sizeof(*n));
 n->string=string_set_add(s,d->string_set);
 n->file=file ? string_set_add(file,d->string_set) : NULL;
 return n;
}
ND_API(void,lg_nd_link,(Dict_node *n,Dict_node *left,Dict_node *right)) { n->left=left; n->right=right; }
ND_API(void,lg_nd_set_root,(Dictionary d,Dict_node *n)) { d->root=n; }
ND_API(void,lg_nd_macro_tag,(Dictionary d,const char *name)) { exptag_macro_add(d,string_set_add(name,d->string_set)); }
ND_API(void,lg_nd_idiom,(Dictionary d,const char *name)) { strncpy(d->current_idiom,name,IDIOM_LINK_SZ-1); }
ND_API(int,lg_nd_tree_pending,(Dictionary d)) { return d->lisp_tree_pending; }
/* The oracle of the costs (tests/dictionary-records-test.lisp). */
ND_API(int,lg_dict_strtof,(const char *s,float *r)) { return strtofC(s,r); }
