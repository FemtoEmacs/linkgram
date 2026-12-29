/* lg-oracle.c -- Link Grammar's whole result for each sentence, written out
   by C alone: one sentence a line on standard input; on standard output,
   for each, the counts of the parse with no word left out and, when it has
   no valid linkage, of the parse that leaves words out; for the first three
   linkages, their costs, words, links and constituent tree.
   tests/oracle-test.lisp writes the same records from linkgram (every Lisp
   module on) and compares them.  Usage: lg-oracle [seconds] */
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <link-grammar/link-includes.h>

static void dump(Sentence s, Parse_Options o, int pass)
{
    int found = sentence_num_linkages_found(s);
    int valid = sentence_num_valid_linkages(s);
    int post = sentence_num_linkages_post_processed(s);
    printf("P%d found=%d valid=%d post=%d null=%d\n", pass, found, valid, post, sentence_null_count(s));
    int n = post < 3 ? post : 3;
    for (int i = 0; i < n; i++) {
        Linkage l = linkage_create(i, s, o);
        if (!l) { printf(" L%d none\n", i); continue; }
        printf(" L%d unused=%d dis=%.3f link=%d viol=%s\n", i, linkage_unused_word_cost(l),
               linkage_disjunct_cost(l), linkage_link_cost(l),
               linkage_get_violation_name(l) ? linkage_get_violation_name(l) : "-");
        printf("  W");
        for (size_t w = 0; w < linkage_get_num_words(l); w++) printf(" %s", linkage_get_word(l, w));
        printf("\n  K");
        for (size_t k = 0; k < linkage_get_num_links(l); k++)
            printf(" %s:%zu-%zu", linkage_get_link_label(l, k), linkage_get_link_lword(l, k), linkage_get_link_rword(l, k));
        char *t = linkage_print_constituent_tree(l, SINGLE_LINE);
        printf("\n  T %s\n", t ? t : "-");
        if (t) linkage_free_constituent_tree_str(t);
        linkage_delete(l);
    }
}

int main(int argc, char **argv)
{
    Dictionary dict = dictionary_create_lang("en");
    if (!dict) { fprintf(stderr, "no dictionary\n"); return 1; }
    Parse_Options o = parse_options_create();
    parse_options_set_verbosity(o, 0);
    parse_options_set_max_parse_time(o, argc > 1 ? atoi(argv[1]) : 30);
    parse_options_set_islands_ok(o, 0);
    static char line[1 << 16];
    int i = 0;
    while (fgets(line, sizeof line, stdin)) {
        line[strcspn(line, "\r\n")] = 0;
        printf("S%d %s\n", i++, line);
        Sentence s = sentence_create(line, dict);
        if (!s) { printf("nosentence\n"); continue; }
        parse_options_set_min_null_count(o, 0);
        parse_options_set_max_null_count(o, 0);
        int r = sentence_parse(s, o);
        if (parse_options_timer_expired(o)) printf("TIMEOUT\n");
        else if (r < 0) printf("ERR %d\n", r);
        else {
            dump(s, o, 0);
            if (sentence_num_valid_linkages(s) == 0) {
                parse_options_set_min_null_count(o, 1);
                parse_options_set_max_null_count(o, sentence_length(s));
                r = sentence_parse(s, o);
                if (parse_options_timer_expired(o)) printf("TIMEOUT1\n");
                else if (r < 0) printf("ERR1 %d\n", r);
                else dump(s, o, 1);
            }
        }
        sentence_delete(s);
        fflush(stdout);
    }
    return 0;
}
