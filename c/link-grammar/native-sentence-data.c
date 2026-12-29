/* Explicit C handles/views; native objects own configuration and results. */
#include "api-structures.h"
#include "native-sentence-data.h"
#include "native-token-data.h"
#include "dict-common/dict-common.h"
#include "dict-common/dict-utils.h"
#include "linkage/linkage.h"
#include "disjunct-utils.h"
#include "parse/parse.h"
#include "prepare/exprune.h"
#include "tokenize/tokenize.h"
#include "tokenize/lookup-exprs.h"
#include "tokenize/wordgraph.h"
#include "resources.h"
#include <string.h>
#define API(t,n,a) link_public_api(t) n a;t n a
static bool enabled;
static int64_t (*option_cb)(Parse_Options,int,int,const char *);
static int64_t (*sentence_cb)(Sentence,int,int);
static int (*resource_cb)(Resources,int);
static int (*parse_cb)(Sentence,Parse_Options,int);
static void (*release_cb)(void *,int);
extern unsigned int global_rand_state;
extern int verbosity;extern char *debug,*test;
API(void,lg_so_callbacks,(int on,int64_t(*o)(Parse_Options,int,int,const char *),int64_t(*s)(Sentence,int,int),int(*r)(Resources,int),int(*p)(Sentence,Parse_Options,int),void(*f)(void *,int))){enabled=on;option_cb=o;sentence_cb=s;resource_cb=r;parse_cb=p;release_cb=f;}
bool lg_so_option_new(Parse_Options o){o->native_options=enabled;if(!enabled)return true;o->resources->native_option=o;return option_cb&&option_cb(o,0,0,NULL)>=0;}
void lg_so_option_release(Parse_Options o){if(o->native_options&&release_cb)release_cb(o,0);if(debug==o->so_debug)debug=(char *)"";if(test==o->so_test)test=(char *)"";free(o->so_debug);free(o->so_test);for(int i=0;i<3;i++)free(o->so_result[i]);}
void lg_so_option_changed(Parse_Options o,int f){if(o->native_options&&option_cb)o->native_option_error=option_cb(o,1,f,NULL)<0;}
int64_t lg_so_option_get(Parse_Options o,int f){return option_cb(o,2,f,NULL);}
float lg_so_option_cost(Parse_Options o){uint32_t bits=(uint32_t)lg_so_option_get(o,16);float cost;memcpy(&cost,&bits,sizeof(cost));return cost;}
bool lg_so_option_text(Parse_Options o,int f,const char *s){if(!o->native_options)return false;o->native_option_error=!option_cb||option_cb(o,5,f,s)<0;return true;}
char *lg_so_option_text_get(Parse_Options o,int f){if(option_cb(o,6,f,NULL)<0){o->native_option_error=true;return NULL;}return o->so_result[f-19];}
bool lg_so_sentence_new(Sentence s){s->native_sentence=enabled&&s->dict->native_dictionary&&!IS_GENERATION(s->dict);return !s->native_sentence||(sentence_cb&&sentence_cb(s,0,0)>=0);}
void lg_so_sentence_release(Sentence s){if(s->native_sentence&&release_cb)release_cb(s,1);}
bool lg_so_sentence_action(Sentence s,int op){if(!s->native_sentence)return true;if(sentence_cb&&sentence_cb(s,op,0)>=0)return true;s->lisp_post_process_error=true;return false;}
int64_t lg_so_sentence_get(Sentence s,int f){return sentence_cb(s,3,f);}
int lg_so_parse(Sentence s,Parse_Options o){return parse_cb?parse_cb(s,o,0):-3;}
int lg_so_split(Sentence s,Parse_Options o){return parse_cb?parse_cb(s,o,1):-1;}
int lg_so_resource(Resources r,int op){int value=resource_cb?resource_cb(r,op):-1;if(value<0){if(r->native_option)r->native_option->native_option_error=true;return 1;}return value;}
API(int,lg_so_native_option,(Parse_Options o)){return o->native_options;}
API(int,lg_so_native_sentence,(Sentence s)){return s->native_sentence;}
API(Resources,lg_so_resources,(Parse_Options o)){return o->resources;}
API(Parse_Options,lg_so_resource_option,(Resources r)){return r->native_option;}
API(int64_t,lg_so_option_raw,(Parse_Options o,int f)){
 switch(f){case 0:return o->verbosity;case 1:return o->max_disjuncts;case 2:return o->min_null_count;case 3:return o->max_null_count;case 4:return o->islands_ok;case 5:return o->short_length;case 6:return o->all_short;case 7:return o->repeatable_rand;case 8:return o->perform_pp_prune;case 9:return o->twopass_length;case 10:return o->linkage_limit;case 11:return o->display_morphology;case 12:return o->use_spell_guess;case 13:return o->cost_model.type;case 14:return o->resources->max_parse_time;case 15:return o->resources->max_memory;case 16:{uint32_t v;memcpy(&v,&o->disjunct_cost,sizeof(v));return v;}default:abort();}
}
API(void,lg_so_option_fill,(Parse_Options o,int f,int64_t v)){
 switch(f){case 0:o->verbosity=verbosity=v;break;case 1:o->max_disjuncts=v;break;case 2:o->min_null_count=v;break;case 3:o->max_null_count=v;break;case 4:o->islands_ok=v;break;case 5:o->short_length=v;break;case 6:o->all_short=v;break;case 7:o->repeatable_rand=v;break;case 8:o->perform_pp_prune=v;break;case 9:o->twopass_length=v;break;case 10:o->linkage_limit=v;break;case 11:o->display_morphology=v;break;case 12:o->use_spell_guess=v;break;case 13:o->cost_model.type=v;break;case 14:o->resources->max_parse_time=v;break;case 15:o->resources->max_memory=v;break;case 16:{uint32_t bits=v;memcpy(&o->disjunct_cost,&bits,sizeof(bits));break;}default:abort();}
}
API(const char *,lg_so_text_raw,(Parse_Options o,int f)){return f==19?o->debug:f==20?o->test:o->dialect.conf;}
API(void,lg_so_text_view,(Parse_Options o,int f,const char *bytes)){
 if(f>=22 && o->so_result[f-22] && !strcmp(o->so_result[f-22],bytes))return;
 char *copy=strdup(bytes);
 if(f==19){free(o->so_debug);o->so_debug=copy;o->debug=debug=copy;}
 else if(f==20){free(o->so_test);o->so_test=copy;o->test=test=copy;}
 else if(f==21){lg_md_cost_release(o);free(o->dialect.cost_table);o->dialect.cost_table=NULL;free((void *)o->dialect.conf);o->dialect.conf=copy;}
 else{int i=f-22;free(o->so_result[i]);o->so_result[i]=copy;}
}
API(Dictionary,lg_so_dictionary,(Sentence s)){return s->dict;}
API(const char *,lg_so_input,(Sentence s)){return s->orig_sentence;}
API(void,lg_so_input_view,(Sentence s,const char *text)){s->orig_sentence=string_set_add(text,s->string_set);}
/* L-2.15h: all the fields of lg_so_sentence_raw() and lg_so_sentence_fill(),
 * and of lg_so_option_fill(), in one call. */
API(void,lg_so_sentence_read,(Sentence s,int64_t *v)){
 v[0]=s->length;v[1]=s->num_linkages_found;v[2]=s->num_linkages_alloced;v[3]=s->num_linkages_post_processed; v[4]=s->num_valid_linkages;v[5]=s->null_count;v[6]=s->overflowed;v[7]=s->rand_state;v[8]=s->min_len_encoding; v[9]=s->min_len_multi_pruning;v[10]=s->lisp_tokenizer_error;v[11]=s->lisp_post_process_error; v[12]=s->lisp_extraction_error;v[13]=s->lisp_fast_match_error;v[14]=s->lisp_count_error;v[15]=s->lisp_power_prune_error;
}
API(void,lg_so_sentence_write,(Sentence s,const int64_t *v)){
 s->length=v[0];s->num_linkages_found=v[1];s->num_linkages_alloced=v[2];s->num_linkages_post_processed=v[3]; s->num_valid_linkages=v[4];s->null_count=v[5];s->overflowed=v[6];s->rand_state=v[7];s->min_len_encoding=v[8]; s->min_len_multi_pruning=v[9];s->lisp_tokenizer_error=v[10];s->lisp_post_process_error=v[11]; s->lisp_extraction_error=v[12];s->lisp_fast_match_error=v[13];s->lisp_count_error=v[14];s->lisp_power_prune_error=v[15];
}
API(void,lg_so_option_write,(Parse_Options o,const int64_t *v)){
 o->verbosity=verbosity=v[0];o->max_disjuncts=v[1];o->min_null_count=v[2];o->max_null_count=v[3];o->islands_ok=v[4]; o->short_length=v[5];o->all_short=v[6];o->repeatable_rand=v[7];o->perform_pp_prune=v[8];o->twopass_length=v[9]; o->linkage_limit=v[10];o->display_morphology=v[11];o->use_spell_guess=v[12];o->cost_model.type=v[13]; o->resources->max_parse_time=v[14];o->resources->max_memory=v[15]; {uint32_t bits=v[16];memcpy(&o->disjunct_cost,&bits,sizeof(bits));}
}
/* Where the linkages are, for Lisp to find linkage I without a call. */
API(int,lg_so_linkage_layout,(int k)){return k?(int)sizeof(struct Linkage_s):(int)offsetof(struct Sentence_s,lnkages);}
API(int64_t,lg_so_sentence_raw,(Sentence s,int f)){
 switch(f){case 0:return s->length;case 1:return s->num_linkages_found;case 2:return s->num_linkages_alloced;case 3:return s->num_linkages_post_processed;case 4:return s->num_valid_linkages;case 5:return s->null_count;case 6:return s->overflowed;case 7:return s->rand_state;case 8:return s->min_len_encoding;case 9:return s->min_len_multi_pruning;case 10:return s->lisp_tokenizer_error;case 11:return s->lisp_post_process_error;case 12:return s->lisp_extraction_error;case 13:return s->lisp_fast_match_error;case 14:return s->lisp_count_error;case 15:return s->lisp_power_prune_error;default:abort();}
}
API(void,lg_so_sentence_fill,(Sentence s,int f,int64_t v)){
 switch(f){case 0:s->length=v;break;case 1:s->num_linkages_found=v;break;case 2:s->num_linkages_alloced=v;break;case 3:s->num_linkages_post_processed=v;break;case 4:s->num_valid_linkages=v;break;case 5:s->null_count=v;break;case 6:s->overflowed=v;break;case 7:s->rand_state=v;break;case 8:s->min_len_encoding=v;break;case 9:s->min_len_multi_pruning=v;break;case 10:s->lisp_tokenizer_error=v;break;case 11:s->lisp_post_process_error=v;break;case 12:s->lisp_extraction_error=v;break;case 13:s->lisp_fast_match_error=v;break;case 14:s->lisp_count_error=v;break;case 15:s->lisp_power_prune_error=v;break;default:abort();}
}
API(int,lg_so_phase,(Sentence s,Parse_Options o,int phase)){
 switch(phase){case 0:s->dict->native_dictionary_error=false;return lg_md_publish(s->dict);case 1:return separate_sentence(s,o)&&!s->dict->native_dictionary_error;case 2:return setup_dialect(s->dict,o);case 3:flatten_wordgraph(s,o);return !s->lisp_tokenizer_error&&!s->dict->native_dictionary_error;case 4:return build_sentence_expressions(s,o)&&!s->dict->native_dictionary_error;case 5:return lg_nt_adopt(s);case 6:free_sentence_disjuncts(s,true);return 1;case 7:return expression_prune_prepare(s,o);case 8:classic_parse(s,o);return 1;case 9:free_linkages(s);return 1;default:abort();}
}
API(int,lg_so_dict_error,(Sentence s)){return s->dict->native_dictionary_error;}
API(int,lg_so_default,(Sentence s,int f)){return f?s->dict->default_max_disjuncts:0;}
API(float,lg_so_default_cost,(Sentence s)){return s->dict->default_max_disjunct_cost;}
API(unsigned int,lg_so_global_seed,(unsigned int v,int set)){if(set)global_rand_state=v;return global_rand_state;}
API(void,lg_so_option_activate,(Parse_Options o)){verbosity=o->verbosity;debug=o->debug;test=o->test;}
API(int,lg_so_option_error,(Parse_Options o)){return o->native_option_error;}
API(void,lg_so_option_mark_error,(Parse_Options o)){o->native_option_error=true;}
API(void,lg_so_sentence_changed,(Sentence s,int f)){if(s->native_sentence&&sentence_cb&&sentence_cb(s,5,f)<0)s->lisp_post_process_error=true;}
API(int,lg_so_resource_flag,(Resources r,int f)){return f?r->memory_exhausted:r->timer_expired;}
API(double,lg_so_resource_time,(Resources r,int f)){switch(f){case 0:return r->when_created;case 1:return r->when_last_called;case 2:return r->time_when_parse_started;default:return r->cumulative_time;}}
API(int64_t,lg_so_resource_space,(Resources r)){return r->space_when_parse_started;}
API(void,lg_so_resource_fill,(Resources r,double created,double last,double start,double cumulative,int64_t space,int expired,int exhausted)){r->when_created=created;r->when_last_called=last;r->time_when_parse_started=start;r->cumulative_time=cumulative;r->space_when_parse_started=space;r->timer_expired=expired;r->memory_exhausted=exhausted;}
API(int64_t,lg_so_space,(void)){return get_space_in_use();}
API(int,lg_so_length_limit,(void)){return MAX_SENTENCE;}
API(void,lg_so_message,(Sentence s,int message)){switch(message){case 0:{err_ctxt ec={s};err_msgc(&ec,lg_Error,"Cannot parse sentence with unknown words!\n");break;}case 1:prt_error("Error: sentence too long, contains more than %d words\n",MAX_SENTENCE);break;default:break;}}
API(int64_t,lg_so_linkage_value,(Sentence s,int index,int which)){return sentence_cb(s,6,index*3+which);}
API(float,lg_so_linkage_cost,(Sentence s,int index)){uint32_t bits=lg_so_linkage_value(s,index,1);float cost;memcpy(&cost,&bits,sizeof(cost));return cost;}
API(void,lg_so_print_stage,(Parse_Options o,int stage)){print_time(o,stage?"Finished parse":"Finished expression pruning");}

API(void,lg_so_option_error_view,(Parse_Options o,int failed)){o->native_option_error=failed;}

API(void,lg_so_option_publish,(Parse_Options o)){if(o->native_options&&option_cb)if(option_cb(o,3,0,NULL)<0)o->native_option_error=true;}
