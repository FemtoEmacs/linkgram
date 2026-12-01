/* lg-judge.c -- Link Grammar's verdict on each sentence: one per line on
   standard input; on standard output, a line per sentence: 1 when it has a
   complete linkage (no null words), 0 when it has none, 2 when the time ran
   out.  Usage: lg-judge [seconds [max-disjunct-cost]] */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <link-grammar/link-includes.h>

int main(int argc, char **argv)
{
    int seconds = argc > 1 ? atoi(argv[1]) : 10;
    Dictionary dict = dictionary_create_lang("en");
    if (!dict) { fprintf(stderr, "lg-judge: no English dictionary\n"); return 1; }
    Parse_Options opts = parse_options_create();
    parse_options_set_verbosity(opts, 0);
    parse_options_set_min_null_count(opts, 0);
    parse_options_set_max_null_count(opts, 0);
    parse_options_set_max_parse_time(opts, seconds);
    parse_options_set_islands_ok(opts, 0);
    if (argc > 2) parse_options_set_disjunct_cost(opts, atof(argv[2]));
    char line[4096];
    while (fgets(line, sizeof line, stdin)) {
        line[strcspn(line, "\r\n")] = 0;
        Sentence s = sentence_create(line, dict);
        int verdict = 0;
        if (s) {
            int n = sentence_parse(s, opts);
            if (parse_options_timer_expired(opts)) verdict = 2;
            else verdict = n > 0;
            sentence_delete(s);
        }
        printf("%d\n", verdict);
        fflush(stdout);
    }
    parse_options_delete(opts);
    dictionary_delete(dict);
    return 0;
}
