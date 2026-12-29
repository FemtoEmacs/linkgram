/* L-2.14l native linkage ownership. LGPL 2.1. */
#ifndef LG_NATIVE_LINKAGE_DATA_H
#define LG_NATIVE_LINKAGE_DATA_H
#include <stdint.h>
#include "linkage/linkage.h"
#include <stdbool.h>
bool lg_lk_adopt(Linkage);
bool lg_lk_action(Linkage,int);
void lg_lk_release(Linkage);
/* L-2.14t: one linkage made in Lisp from the native records (extraction,
 * link names, morphology path, empty words); 1 adopted, 0 rejected by the
 * morphology check, 2 not handled (C does it), negative on error. */
int lg_lk_process(Sentence, void *, Linkage, Parse_Options);
/* L-2.14u: a linkage's displayed words made in Lisp (compute_chosen_words);
 * 1 done, 2 not handled (C does it), negative on error. */
int lg_lk_display(Linkage, Parse_Options);
#endif
