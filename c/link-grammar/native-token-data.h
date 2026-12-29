/* L-2.14j: native tokenizer/dictionary data, explicit C parser views. */
#ifndef LG_NATIVE_TOKEN_DATA_H
#define LG_NATIVE_TOKEN_DATA_H
#include "link-includes.h"
#include <stdbool.h>
bool lg_md_adopt(Dictionary);
bool lg_md_publish(Dictionary);
void lg_md_release(Dictionary);
void lg_md_free_affix_classes(Dictionary);
bool lg_md_cost_restore(Dictionary, Parse_Options);
bool lg_md_cost_take(Dictionary, Parse_Options);
void lg_md_cost_release(Parse_Options);
float lg_md_cost(Parse_Options, unsigned int);
bool lg_nt_adopt(Sentence);
bool lg_nt_x_views(Sentence);
bool lg_nt_word_views(Sentence);
void lg_nt_release(Sentence);
int lg_ap_read(Dictionary, const char *regex_name, const char *affix_name);
#endif
