#!/bin/sh
# added-rules.sh -- the rules the user adds with Chezweb's C-x a (add link):
# build/linkgram-rasp --suggest, --add-rule and --remove-rule
# (src/added-rules.lisp).  Run from the linkgram folder (make check runs it).
# LINKGRAM_RULES names a disposable file: the user's own is not touched.
set -u
work=$(mktemp -d "${TMPDIR:-/tmp}/linkgram-rules.XXXXXX")
trap 'rm -rf "$work"' EXIT HUP INT TERM
LINKGRAM_RULES="$work/my rules.lisp"
export LINKGRAM_RULES
program=${LINKGRAM_RASP:-build/linkgram-rasp}
failed=0
run() { "$program" "$@" 2>"$work/errors" | tr -d '\r'; }
parses() { printf '%s\n' "$1" | run | sed -n 's/^(.*) \([0-9][0-9]*\) ; ()$/\1/p'; }
is() { if [ "$2" = "$3" ]; then echo "added rules: $1: ok"; else echo "added rules: FAIL $1: wanted $2, got $3"; failed=1; fi; }
# is the rules file as it was copied?  In the shell: MSYS2 has no cmp
unchanged() { [ "$(cat "$work/before"; echo .)" = "$(cat "$LINKGRAM_RULES"; echo .)" ]; }
verdict() { n=$(parses "$1"); if [ "${n:-0}" -gt 0 ]; then echo accepted; else echo rejected; fi; }
# rule K offered for a sentence, as --add-rule reads it (bars and \ removed)
offered() { printf '%s\n' "$1" | run --suggest | grep '^(|link-rule| ' | sed -n "$2p" | sed 's/.* |\((.*)\)|)$/\1/; s/\\\\/\\/g'; }

s='The percentage reduces by 5%.'
is 'rejected before' rejected "$(verdict "$s")"
is 'the list says so' '(|link-rules| |rejected|)' "$(printf '%s\n' "$s" | run --suggest | grep link-rules)"
first=$(offered "$s" 1)
is 'the narrow rule comes first' '(like "a verb without an object" (("reduce" "fall") ("reduces" "falls") ("reduced" "fell") ("reduced" "fallen") ("reducing" "falling")) :before "by")' "$first"
wide=$(printf '%s\n' "$s" | run --suggest | grep '"reduce" like "fall"')
case $wide in *'(|The drug reduces.|'*) echo 'added rules: the wide rule shows the wrong sentence it lets in: ok' ;;
 *) echo "added rules: FAIL the wide rule's warning: $wide"; failed=1 ;; esac
if [ -e "$LINKGRAM_RULES" ]; then echo 'added rules: FAIL the list alone wrote a file'; failed=1; else echo 'added rules: the list alone adds nothing: ok'; fi

printf '%s\n' "$first" | run --add-rule > /dev/null
printf '%s\n' "$first" | run --add-rule > /dev/null
is 'added once, though chosen twice' 1 "$(grep -c '^(like' "$LINKGRAM_RULES")"
is 'accepted now' accepted "$(verdict "$s")"
is 'and its past' accepted "$(verdict 'The numbers reduced by half.')"
is 'agreement still counts' rejected "$(verdict 'The percentage reduce by 5%.')"
is 'other wrong sentences' rejected "$(verdict 'The drug reduces.')"
is 'a sentence with a capital' accepted "$(verdict 'Reducing by half is easy.')"
out=$(printf '%s\n' "$s" | run)
is "the user's own words" 1 "$(printf '%s\n' "$out" | grep -c '^(|The| |percentage| |reduces| |by| |5| |%| |\.|)')"
is 'and its subject' 1 "$(printf '%s\n' "$out" | grep -c '^(|ncsubj| |reduces:2_v| |percentage:1_n')"
is 'the rule is named' 1 "$(printf '%s\n' "$out" | grep -c 'added-rule')"
is 'none of falls' 0 "$(printf '%s\n' "$out" | grep -v 'added-rule' | grep -c falls)"
is 'C-x a again: the rule, to take away' "(|link-rules| |added|)" "$(printf '%s\n' "$s" | run --suggest | grep link-rules)"
is 'a sentence accepted without rules names none' 0 "$(printf 'These tools help me write.\n' | run | grep -c 'added-rule')"
is 'and has nothing to add' "(|link-rules| |accepted|)" "$(printf 'These tools help me write.\n' | run --suggest | grep link-rule)"

printf '%s\n' "$first" | run --remove-rule > /dev/null
is 'taken away' rejected "$(verdict "$s")"

# a pattern: other nouns and numbers, the verb as it is
p=$(printf '%s\n' "$s" | run --suggest | grep 'only in these words: percentage, 5|' | sed 's/.* |\((pattern.*)\)|)$/\1/')
printf '%s\n' "$p" | run --add-rule > /dev/null
is 'pattern: the sentence' accepted "$(verdict "$s")"
is 'pattern: other words' accepted "$(verdict 'The dose reduces by 30%.')"
is 'pattern: another verb' rejected "$(verdict 'The dose destroys by 30%.')"
is 'pattern: a plural in its place' rejected "$(verdict 'The doses reduces by 30%.')"
printf '%s\n' "$p" | run --remove-rule > /dev/null

# one sentence
printf '(sentence "The the cat sleep.")\n' | run --add-rule > /dev/null
is 'sentence: itself' accepted "$(verdict 'The the cat sleep.')"
is 'sentence: another' rejected "$(verdict 'The the dog sleep.')"

# faults: nothing is lost, and the checker goes on
cp "$LINKGRAM_RULES" "$work/before"
for bad in '(like "x")' '(sentence 5)' '(sentence #.(error "evaluated"))' 'nonsense' '(sentence "a" . "b")' ''; do
	printf '%s\n' "$bad" | run --add-rule > /dev/null
	unchanged || { echo "added rules: FAIL $bad changed the file"; failed=1; }
done
echo 'added rules: what is no rule is refused: ok'
printf '(sentence "unfinished\n' >> "$LINKGRAM_RULES"
cp "$LINKGRAM_RULES" "$work/before"
is 'a damaged file: checking goes on' accepted "$(verdict 'These tools help me write.')"
grep -q 'the added rules are not used' "$work/errors" || { echo 'added rules: FAIL a damaged file is not mentioned'; failed=1; }
printf '(sentence "One more.")\n' | run --add-rule > /dev/null
if unchanged; then echo 'added rules: a damaged file is not written over: ok'
else echo 'added rules: FAIL a damaged file was written over'; failed=1; fi
exit $failed
