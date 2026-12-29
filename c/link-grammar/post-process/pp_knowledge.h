/*************************************************************************/
/* Copyright (c) 2004                                                    */
/* Daniel Sleator, David Temperley, and John Lafferty                    */
/* All rights reserved                                                   */
/*                                                                       */
/* Use of the link grammar parsing system is subject to the terms of the */
/* license set forth in the LICENSE file included with this software.    */
/* This license allows free redistribution and use in source and binary  */
/* forms, with or without modification, subject to certain conditions.   */
/*                                                                       */
/*************************************************************************/

#include <stdbool.h>
#include "api-types.h"

pp_knowledge *pp_knowledge_open(const char *path);
void pp_knowledge_close(pp_knowledge *knowledge);

/* Rule-use storage: C decisions can consume either storage backend. */
void pp_rule_uses_init(pp_knowledge *);
void pp_rule_uses_release(pp_knowledge *);
int pp_rule_use_get(pp_knowledge *,int,int);
bool pp_rule_use_set(pp_knowledge *,int,int,int);
bool pp_rule_use_add(pp_knowledge *,int,int);
bool pp_rule_uses_shadow(bool);

int pp_start_count(pp_knowledge *);
const char *pp_start_name(pp_knowledge *,int);
int pp_start_type(pp_knowledge *,int);

/* Explicit C views of native rules. */
bool pp_rules_materialize(pp_knowledge *);
bool pp_rules_refresh(pp_knowledge *);
int pp_rules_domain(pp_knowledge *,int,int);
