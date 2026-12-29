#!/bin/sh
# rasp-format.sh -- build/linkgram-rasp writes what Chezweb's grammar checker
# reads: run from the linkgram folder (make check runs it).
# Three sentences in, three analyses out, each with the parts RASP's own
# output has: (words) N ; (), tree-rasp:, gr-list:.  Then a sentence of
# words the dictionary lacks, guessed by its patterns (in Lisp since stage
# 3): its leaves are WORD:N_TAG too, without the marks of a guess; and one
# with parentheses, which the tree writes { }: its leaves are ( and ).
set -e
# not with the rules the user added (tests/added-rules.sh has its own)
LINKGRAM_RULES=/nonexistent/added-rules.lisp
export LINKGRAM_RULES
out=$(printf 'These tools help me write.\n\nThey destroys the cell, making this comparison impossible.\nThe cat is on the mat.\n' | build/linkgram-rasp | tr -d '\r')
n=$(printf '%s\n' "$out" | grep -c ' ; ()$')
trees=$(printf '%s\n' "$out" | grep -c '^tree-rasp: 1$')
grs=$(printf '%s\n' "$out" | grep -c '^gr-list: 1$')
accepted=$(printf '%s\n' "$out" | grep ' ; ()$' | grep -c ') [1-9][0-9]* ; ()$' || true)
subj=$(printf '%s\n' "$out" | grep -c '^(|ncsubj| |help:2_v| |tools:1_n| _)$' || true)
if [ "$n" = 3 ] && [ "$trees" = 3 ] && [ "$grs" = 3 ] && [ "$accepted" = 2 ] && [ "$subj" = 1 ]; then
    echo "linkgram-rasp: 3 sentences, 2 accepted, RASP's form: ok"
else
    echo "linkgram-rasp: FAIL (sentences $n, trees $trees, relations $grs, accepted $accepted, subject $subj)"
    printf '%s\n' "$out"
    exit 1
fi
out=$(printf 'The glycoproteins rapidly suppressed 2,500 proinflammatory BRCA1-positive cells.\nThe cats (2,500 of them) ran.\n' | build/linkgram-rasp | tr -d '\r')
leaves=$(printf '%s\n' "$out" | grep '^(|S|' | grep -c '|BRCA1-positive:6_x|.*|cells:7_n|\||(:2_x| .*|):6_x|' || true)
marks=$(printf '%s\n' "$out" | grep -c '[{}]\|[[]!' || true)
if [ "$leaves" = 2 ] && [ "$marks" = 0 ]; then
    echo "linkgram-rasp: words guessed by the patterns, parentheses: ok"
else
    echo "linkgram-rasp: FAIL (words guessed by the patterns: leaves $leaves, marks $marks)"
    printf '%s\n' "$out"
    exit 1
fi
out=$(printf 'The café cats ran.\n' | build/linkgram-rasp | tr -d '\r')
if printf '%s\n' "$out" | grep -qF '|café|'; then
    echo 'linkgram-rasp: UTF-8 stdin/stdout: ok'
else
    echo 'linkgram-rasp: FAIL UTF-8 stdin/stdout'
    printf '%s\n' "$out"
    exit 1
fi
version=$(build/linkgram-rasp --version | tr -d '\r')
if [ "$version" = "Link Grammar $(cat VERSION) (linkgram, from Link Grammar 5.13.2)" ]; then
    echo "linkgram-rasp --version: $version"
else
    echo "linkgram-rasp --version: FAIL ($version)"
    exit 1
fi
