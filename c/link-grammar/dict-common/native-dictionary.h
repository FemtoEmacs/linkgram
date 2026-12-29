/* L-2.14i: explicit native dictionary / C expression view boundary. */
#ifndef LG_NATIVE_DICTIONARY_H
#define LG_NATIVE_DICTIONARY_H
#include "dict-common.h"
bool lg_nd_adopt(Dictionary);
void lg_nd_release(Dictionary);
Dict_node *lg_nd_lookup(Dictionary, Dict_node *);
bool lg_nd_publish(Dictionary);
bool lg_nd_tree(Dictionary); /* L-2.17a: call before reading dict->root */
bool lg_nd_index_install(Dictionary);
#endif
