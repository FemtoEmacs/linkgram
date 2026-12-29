#ifndef LG_NATIVE_DISJUNCT_DATA_H
#define LG_NATIVE_DISJUNCT_DATA_H
#include "link-includes.h"
#include <stdint.h>
#include "api-types.h"
bool lg_kd_adopt(Sentence,Tracon_sharing *);
bool lg_kd_action(Sentence,Tracon_sharing *,int);
bool lg_kd_parse_views(Sentence);
void lg_kd_release(uint64_t);
int lg_kd_native_build(Sentence,Parse_Options,unsigned int *);
int lg_kd_native_parse_pack(Sentence,Tracon_sharing *,unsigned int *);
#endif
