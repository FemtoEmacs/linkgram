/* L-2.14n native options, resources and sentence ownership. LGPL 2.1. */
#ifndef LG_NATIVE_SENTENCE_DATA_H
#define LG_NATIVE_SENTENCE_DATA_H
#include "link-includes.h"
#include "api-types.h"
#include <stdint.h>
#include <stdbool.h>
bool lg_so_option_new(Parse_Options);
void lg_so_option_release(Parse_Options);
void lg_so_option_changed(Parse_Options,int);
int64_t lg_so_option_get(Parse_Options,int);
float lg_so_option_cost(Parse_Options);
bool lg_so_option_text(Parse_Options,int,const char *);
char *lg_so_option_text_get(Parse_Options,int);
bool lg_so_sentence_new(Sentence);
void lg_so_sentence_release(Sentence);
bool lg_so_sentence_action(Sentence,int);
int lg_so_parse(Sentence,Parse_Options);
int lg_so_split(Sentence,Parse_Options);
int64_t lg_so_sentence_get(Sentence,int);
int lg_so_resource(Resources,int);
void lg_so_sentence_changed(Sentence,int);
int64_t lg_so_linkage_value(Sentence,int,int);
float lg_so_linkage_cost(Sentence,int);
void lg_so_option_publish(Parse_Options);
int lg_so_rand_c(unsigned int *);
bool lg_so_rand_shadow(bool);
#endif
