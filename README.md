# linkgram: Link Grammar in Common Lisp

A translation, in progress, of Link Grammar 5.13.2
(https://github.com/opencog/link-grammar; Daniel Sleator, Davy Temperley,
John Lafferty, Linas Vepstas and others) from C to SBCL, as sbcl-rasp did
for RASP. Like Link Grammar, it is under the GNU Lesser General Public
License, version 2.1 (`COPYING`). To use it with Chezweb, download a package
from [Releases](https://github.com/FemtoEmacs/linkgram/releases/latest).
To build from source, install SBCL, a C compiler and make:

    make          compile what is needed (the C library, CL-PPCRE)
    make check    run the tests

## Install for Chezweb

Download a ready-to-run package from [Releases](https://github.com/FemtoEmacs/linkgram/releases/latest).
Unpack it into your home folder to create `~/linkgram`, then use
`M-x toggle-linkgrammar` in Chezweb. Keep the whole folder.
See [installation and use](INSTALL.md) for Windows, Linux and the checking keys.

## Add grammar rules from Chezweb

If Link Grammar rejects a sentence you know is correct, put the cursor
in that sentence in Chezweb and press **Ctrl-x a** (`C-x a`). Enable
Link Grammar first with `M-x toggle-linkgrammar`.

Chezweb shows rules that would make the sentence pass. Choose a rule
by its number, or leave without adding one. A general rule can also
make similar sentences pass; the page shows examples of its effect.
Rules are saved in your own `added-rules.lisp` file. No rebuild is
needed. Press `C-x a` again on an accepted sentence to remove an added
rule. This command requires LinkGram L-2.17j or later.

## Native Lisp storage: L-2.17j checkpoint

### Convergence

The port is finished when `build/linkgram-rasp` runs without the C
library, which stays only for the tests that compare with it. Until then,
each step is measured by how much of Link Grammar's C still runs when
linkgram parses: `sh tools/c-coverage.sh [N]` builds a copy of the C
library with line coverage (in `build/coverage/`), opens the dictionary,
parses the first N corpus sentences (300 by default), and prints the C
lines run by the parses beyond those run by opening the dictionary, file
by file, then the calls into C functions (from `gcov -b`), in total and
for the most called. A step that does not lower the totals (or remove C
from opening the dictionary) is not progress. Until L-2.15i the plan had
four steps: 1, the dictionary read in Lisp (done in L-2.15c); 2, the
sentence's data (its words, word graph and expressions) in Lisp; 3,
sentences and linkages as Lisp objects; 4, no C library when parsing.

From L-2.16a the plan is three milestones, because moving one piece at a
time while C still drives the parse removed about 35 lines of C a version
(1,302 to 1,053 from L-2.15c to L-2.15i), and opening the dictionary
still runs 1,812 more, which the table below does not count: some 2,870
lines in all. The algorithms are Lisp's already; what keeps C running is
its skeleton, the C sentence that `sentence_create()`, `sentence_split()`
and `sentence_parse()` make and drive, calling Lisp back for each phase.

- M1, a parse that Lisp drives with no C sentence (src/lisp-sentence.lisp):
  the split, the disjuncts and the pruning, the count and the extraction,
  the linkages, their post-processing and the result, each stage checked
  against C's and with no call into C; then `parse` uses it, and the C
  lines run by parsing fall from 1,053 to near zero;
- M2, the dictionary opened in Lisp (its files, affixes, patterns,
  post-processing knowledge and dialects): opening's 1,812 lines to none;
- M3, `build/linkgram-rasp` built and run without the C library, which
  stays for the tests that compare with C.

**The total.** M1 took C out of parsing, but part of it only moved: to
read once what the parses need, opening the dictionary went from 1,812
lines to 2,146. So from L-2.17a the measure is the sum of both columns,
which cannot be lowered by moving C from one to the other:

```lisp
((version  parsing  opening  total  calls-to-open  note)
 (L-2.15i  1053     1812     2865   nil            "C drives the parse")
 (L-2.16e  7        2146     2153   1314956        "M1 done")
 (L-2.17a  7        1858     1865   7369           "M2, stage 1: words and expressions")
 (L-2.17c  7        1876     1883   7369           "C's own sort added (a correction)")
 (L-2.17d  5        1439     1444   5249           "M2, stage 2: word patterns and affixes"))
```

(`tools/c-coverage.sh` prints the first column; the second is the sum of
`build/coverage/open.txt`; Linux, SBCL 2.2.9.) M2 and M3 are six stages,
and no other is added: 1, the words and their expressions; 2, the word
patterns and affixes; 3, the dialects; 4, the post-processing rules; 5,
the connectors and character classes; 6, C's support code, and the C
library out. Each stage is used by the version that makes it, must lower
the total, and must give C's results; if it does not, the plan is wrong
and the work stops there.

A second measure counts the C functions that linkgram's Lisp calls, and
from where: `sbcl --script tools/c-calls.lisp [N]` loads linkgram with
every call into C counted (each goes through `defc`, src/lg.lisp), parses
N corpus sentences (20 by default) and lists each C function called, its
calls and the Lisp functions that made them: 208 functions and 49,534
calls for 20 parses at L-2.16a, the map of what M1 has left. The stages
of M1 done so far:

```lisp
((stage          version  checked-against-c                    calls-into-c)
 (split          L-2.16a  "words, slots, X nodes, expressions"  0)
 (disjuncts      L-2.16b  "the block for pruning, as packed"     0)
 (pruning        L-2.16b  "nulls expected, counts, parse block"  0)
 (count          L-2.16c  "the loop over null counts, counts"   0)
 (extraction     L-2.16d  "the forest, each linkage's links"   0)
 (linkages       L-2.16d  "words, links, names, paths"          0)
 (post-process   L-2.16d  "violations, scores, order, dupes"    0)
 (result         L-2.16e  "PARSE's results, diagnostics"        0))
``` The time is measured too,
from one version to the next: `sbcl --script tools/time-parses.lisp [N]
[RUNS]` parses the first N corpus sentences (1,500 by default) as
linkgram's API does, RUNS times (3), and prints the best time; the times
below were taken one after the other on the same machine (each version
built in its own folder from its backup), a version beside the one before
it on the same day. The totals so far:

```lisp
((version  c-lines-run  c-calls     seconds  note)  ; lines, calls: 300 parses; seconds: 1,500
 (L-2.15b  1364         nil         nil      "before the measure")
 (L-2.15c  1302         68710932    10.4     "dictionary read in Lisp while parsing")
 (L-2.15d  1277         9210981     8.4      "sentence expressions kept in Lisp")
 (L-2.15e  1274         3630045     8.1      "linkage contents kept in Lisp")
 (L-2.15f  1148         2690764     7.9      "the tokenizer's words made as Lisp records")
 (L-2.15g  1092         2376263     10.2     "the words' C copies made on demand; L-2.15f: 10.2 that day")
 (L-2.15h  1089         1345035     8.8      "the parse's questions answered without a call; L-2.15g: 8.6 that day")
 (L-2.15i  1053         1299153     9.0      "the chains of patterns walked in Lisp; L-2.15h: 9.3 that day")
 (L-2.16a  1053         1299153     10.2     "M1 begun: the split with no C sentence, not yet used by parse; L-2.15i: 10.3 that day")
 (L-2.16b  1053         1299153     9.3      "M1: the disjuncts and the pruning with no C sentence; L-2.15i: 9.5 that day")
 (L-2.16c  1053         1299153     10.9     "M1: the count and the parse loop with no C sentence; L-2.15i: 11.2 that day")
 (L-2.16d  1053         1299153     10.8     "M1: the linkages and their post-processing with no C sentence; L-2.15i: 11.0 that day")
 (L-2.16e  7            284         10.2     "M1 done: parse with no C sentence; L-2.15i: 11.2 that day")
 (L-2.17a  7            284         9.4      "M2, stage 1: words and expressions; L-2.16e: 9.7 that day")
 (L-2.17d  5            215         7.2      "M2, stage 2: word patterns and affixes; SBCL 2.6.11; L-2.17c: 7.3 that day"))
```

The largest remaining users of C lines, in order: the parse loop's steps
(`parse.c`, 121 lines), the post-processing and pruning entry points
(`post-process.c`, `prune.c`, 109 and 105), the room and copies of the
packed blocks (`disjunct-utils.c`, 109), extraction (`extract-links.c`,
65), the tokenizer's helpers and the tokenizer's records' C copies
(`tokenize.c`, `native-token-data.c`: 61 and 54). Of the calls: the
post-processing's (`post-process.c`, 0.68 million, half of them
`lg_pp_verifying()` called by C itself), the counter's (`count.c`, 0.49
million: `lg_ct_get()` with `is_panic()`), the pruning's (`prune.c`, 0.26
million), the linkages' C copies (`native-linkage-data.c`, 0.24 million).

### The steps

Two faults that only one system showed (30 December 2026), checked first by
`make check-c-boundary`. Intel Macs: SBCL calls C with the processor's
floating-point traps on, and clang, not told so, converted unused parts of a
register and stopped the program; the C files are now compiled with
`-ftrapping-math`. Windows: `lg_mbrtowc()` accepted malformed UTF-8, which
Unix refuses; it now refuses it too.

L-2.17j (add link: rules the user adds). `build/linkgram-rasp --suggest`
lists the rules that would make a rejected sentence acceptable, and
`--add-rule` and `--remove-rule` change the user's own file,
`added-rules.lisp` in this folder (or the file `LINKGRAM_RULES` names).
Chezweb does it with `C-x a` on the sentence: the user chooses one rule of
the list, or none. The rules are read when the program starts, so no make is
needed after adding one. There are three kinds (`src/added-rules.lisp`):

- a word, or a phrase, behaves like another: "reduce by" like "fall by";
- the sentence, and others that differ from it only in some of its nouns,
  names, adjectives and numbers (the page lists them); its verbs stay;
- that sentence only.

Each rule of the first kind is shown with sentences it would also accept.
When it would let in a sentence known to be wrong (the `:reject` lists of
`rules/`, and `data/en/wrong-sentences.txt`, one a line, for your own), that
sentence is shown too. The added rules are tried only on a sentence that Link
Grammar rejects, and only by `build/linkgram-rasp`: the tests and the
comparisons with C do not use them. Test: `tests/added-rules.sh`.

L-2.17i (two more correct sentences of the paper). New rules in `rules/`:

- `reduce-to`: "the percentage reduces to less than 5%". Without an object,
  reduce needs "to": "The drug reduces." is still rejected;
- `correctly-so`: "ten sentences were rejected, most of them correctly so",
  "..., and rightly so". The adverb is needed.

BLiMP's 134,000 sentences, right and wrong, get the same verdicts as with
L-2.17h, every one. Of the 9,256 sentences of `tests/token-sentences.txt`
and `tests/judge-sentences.txt` one more is accepted, a correct one:
"Whenever he comes, she goes, and v.v."

L-2.17h (eight more correct sentences of the paper). New rules in `rules/`:

- `joined-passives`: "derived or proven", "it was broken and stolen".  Until
  now only participles that are also past tenses ("debugged and extended")
  could be joined; and a list, "seen, heard, and written";
- `if-not-all`: "many, if not all, requirements", "... of the requirements";
- `late-relative`: "machines appeared that don't obey", after appear, come,
  arise, emerge, exist and occur;
- `remark`: "it works safely (we hope) through a backdoor";
- `number-plus`: "10+ million lines";
- `missing-nouns` grew: transform, X-ray, endeavor (American), emails,
  phenotypes and others were verbs only; `ls`.

Of BLiMP's 134,000 sentences one more is accepted, a wrong one, for a
reading with the verb "jacket" ("Christina's French teachers appeared that
jacket"). The plural noun "forks" is still missing: adding it accepts 85
more correct sentences of BLiMP, and 57 wrong ones for other reasons, and
changes two of the recorded verdicts of `tests/judge-expected.txt`.

L-2.17g (nine more correct sentences of the paper). Eight rules, each with
its examples in `rules/`:

- `joined-participles`: "treated and untreated cells", "the treated and
  control cultures";
- `bare-type`: "they differ in cell type or state";
- `make-adjective`: "making this comparison impossible" (post-processing
  refused an adjective after most singular objects);
- `rather-than-participle`: "computed rather than established", "happy
  rather than sad";
- `joined-mass-nouns`: "the belief that opinion and thought must be
  checked";
- `than-to`: "it is faster to run calculations than to build an airplane",
  as "it is easier ..." already was;
- `final-colon`: "Systems must have the following properties:";
- `missing-nouns`: "outputs", and "assignment" as a mass noun.

BLiMP's 134,000 sentences, right and wrong, get the same verdicts as with
L-2.17f, every one. Of the 9,256 sentences of `tests/token-sentences.txt`
and `judge-sentences.txt`, four or five more are accepted (the limit on the
time and on the linkages examined decides for the longest ones).

L-2.17f (four rules, for correct sentences of a paper that were rejected).
Each has its examples in `rules/`, and a dictionary entry of its own: no
noun, verb or adjective has new connectors.

- `algorithm-order`: "many O(n) algorithms", "it runs in O(n log n)"; and
  a formula between dollars, "$O(n^2)$ algorithms";
- `letter-modifier`: "a C distribution", "the R package" (not A nor O);
- `however-concessive`: "However clever the scientists, they fail";
- `en-dash`: "tumor–immune interactions", as with a hyphen.

Of 9,256 sentences (`tests/token-sentences.txt`, `judge-sentences.txt`),
three more are accepted, all of them correct ("They are known as vitamins
A, the B group, C, D, E and K."), and none less.

L-2.17e (a rule: LaTeX's citations). "Their paper describes the original
parser \cite{briscoe2002}." was rejected: the tokenizer cuts the last `}`
off, as punctuation, and the rest was an unknown noun. `4.0.regex` now
recognizes `\cite{key}` without that `}`, and `4.0.dict` treats it as it
does the citation `[2]`: it modifies the noun or the verb before it (or
follows any other word, at a cost), and must be closed by its own `}`.
`\citep`, `\autocite*` and the like, several keys, and an optional `[p.~3]`
are covered; of an optional part with spaces, one space only, as in
`\cite[Book~VII, 527b]{plato1935}`: more need `~`. A citation as the
subject ("\citet{key} shows that ...") is not. No program changed.
`rules/latex-citation.lisp` has the examples.

L-2.17d (M2, stage 2: the word patterns and the affix file). The patterns
that guess the class of an unknown word (`4.0.regex`) and the file of what
is split off a word (`4.0.affix`: punctuation, units, prefixes, suffixes)
are read and prepared in Lisp (`src/word-patterns.lisp`), as C's
`read-regex.c`, `load_affix()` and `afdict_init()` do: ranges of characters
written out, patterns compiled and their names looked up, prefixes and
suffixes taken from the dictionary's words when the file names their mark,
units sorted the longest first, and what is split off checked to be a word.
C has neither file: a C reader goes through `lg_ap_views()`
(`dict-common.h`), and Lisp gives C a copy then; no parse asks for one. The
exception is a dictionary that splits words at random (`REGPARTS`), whose
copy is made at once for `anysplit.c`. Opening the dictionary runs 1,439
lines of C, 1,876 before: `read-regex.c`, `dict-affix-impl.c`,
`word-file.c`, `idiom.c` and `anysplit.c` do not run at all.
`*lisp-word-patterns*` NIL has C read both files.

`tests/word-patterns-test.lisp` compares the patterns, the 17 classes, the
pattern that each of 19,469 words gets, and the parses, with C's;
`tests/dict-cases.txt` has 20 new cases of the two files, their less usual
forms and their errors, with the same messages. Two things C does are not
copied: when a range it cannot write out follows one it did, C's pattern
may end in bytes left in its buffer (Lisp's ends there); and C's debugging
output of the classes and patterns, above verbosity 9, is not printed.

L-2.17c (a correction: C's sort on macOS). C sorted with the system's
`qsort()`. glibc's keeps the order of elements that compare equal; macOS's
does not, and post-processing sorts the domains by size, expecting it
does. So C's constituent tree on macOS could nest two phrases of the same
words the other way ("Janet, who is an expert on dogs, helped me choose
one": PP over NP, where C on Linux, and Lisp everywhere, have NP over PP).
C now uses a stable sort of its own, `lg_qsort()` (`utilities.c`), glibc's
merge sort, on every system: what is said below of ties that differ on
macOS is no longer so. `tests/stable-sort-test.lisp` checks it, and `make
check` was run on Linux with macOS's algorithm in place of `qsort()`,
where L-2.17b fails as it did on macOS.

L-2.17b (a correction: SBCL 2.6.11). SBCL 2.6.11 compiles the merge of
`ls-merge-sort` (L-2.16d) wrongly: the sort stopped after one element.
Since L-2.16e, `parse` then failed in Lisp and was done again by C, which
gives the same result: 297 of 300 sentences, with nothing printed. The
C lines and times measured above, with SBCL 2.2.9, did not show it. The
sort is now written so that both compilers take it, under every setting
of speed, safety and debug; no sentence falls back, and 1,500 parses with
2.6.11 take 8.0 s instead of 15.4 s. `tests/merge-sort-test.lisp` checks
the sort and that 1,340 sentences are not left to C;
`tools/time-parses.lisp` now says how many parses fell back. `make check`
is to be run with a recent SBCL as well as an old one.

L-2.17a (M2, stage 1: the dictionary's words and expressions made in
Lisp). The reader has been Lisp's since L-1.2 (`src/dict.lisp`), but it had
C make each node, and the import then read all of them back into Lisp
records, a call a field: 1.3 million calls to open the dictionary. Now
the reader makes the records at once (`src/dictionary-records.lisp`; the
structures are in `src/dictionary-types.lisp`), as `read-dict.c`,
`dict-ram.c`, `idiom.c` and `word-file.c` make C's: the expressions with
their sharing, the macros' tags, the idioms' words and connector names,
the word files, the duplicate words, the LENGTH-LIMIT definitions, the
balanced tree of words. C has no word and no expression of the
dictionary (`dict->lisp_tree_pending`); a C reader of `dict->root` calls
`lg_nd_tree()` first and gets a copy then, which no parse does.
`condesc_setup()` in Lisp takes the connectors from the same records, in
the order of C's hash table. What the reader still asks of C: each
connector's descriptor (once a name, 2,329 calls), the dialect tags, the
defines, the text of the dictionary file. The affix file and a
generation dictionary are still made of C's nodes, so `read-dict.c` and
`dict-ram.c` do not fall to zero until stage 2.
`*lisp-dictionary-records*` NIL has C make the nodes, as before.

`tests/dict-test.lisp` compares the whole dictionary (102,463 words,
their files, expressions, sharing, tags) and 43 cases with C's reader,
eight of them new (duplicate words, malformed idioms, length limits,
costs, word files). `tests/dictionary-records-test.lisp` checks that C
has no node after opening and 300 parses, 29,993 costs against
`strtofC()`, every entry and descriptor and 300 parses against the import
of C's nodes, and failures. Lines run by opening: 2,146 to 1,858; calls
into C: 1,314,956 to 7,369.

L-2.16e (M1, last stage: the result, and PARSE with no C sentence). The
best linkage's result is made from the Lisp sentence: `ls-display` does
what `compute_chosen_words()` does (the words shown, null words in
brackets, a null block's morphemes joined into a new word of the graph,
whose span runs from the first to the last, the guess marks, the links
renumbered), the spans come from the words' byte offsets in the text, and
`ls-tree-text` builds the constituent tree: the linkage's domains under
the constituent knowledge (`lg_ct_knowledge()` gives it once; a
post-processor state of its own, kept with the sentence, as C keeps
`constituent_pp`), then the phrases, as `constituent-flat` does for a C
linkage. `ls-parse` is `parse` with no C sentence: the parse with no null
words, then, for a partial result, the one with up to 1,000, the result,
the timeout and the diagnostics; `parse` uses it (`*lisp-sentence-parse*`)
and leaves a sentence to C only when the Lisp sentence cannot take it (a
dictionary that splits words at random or generates, text that is not
UTF-8, options that trim the disjuncts at random, a post-processing or
constituent knowledge in C) or fails (`*lisp-sentence-errors*`). What the
sentences with no C sentence read of the dictionary and the options is
read once, when the dictionary opens: those C lines now count as opening.
`tests/lisp-sentence-test.lisp` compares the results of `parse` (words,
spans, links, trees, diagnostics, timeouts) for the 2,009 texts with
those of C's sentence, and finds no call into C in them; `make
check-oracle` (the 1,340 sentences against the C programs) and the other
end-to-end tests run through it. The tests of the components through C's
entry points set `*lisp-sentence-parse*` to NIL: they test the parse that
a C sentence drives, which stays as the fallback. C lines run by 300
parses: 1,053 to 7 (the locale's classes of characters met for the first
time); calls into C: 1.3 million to 284; C functions called from Lisp by
20 parses: 208 to 10, 147 calls, each the first look at a pattern, a
character or an affix class. Opening the dictionary runs 2,146 lines (it
ran 1,812): M1 is done, M2 is next.

L-2.16d (M1, fifth to seventh stages: the extraction, the linkages and
their post-processing with no C sentence). After each count with
linkages, `ls-make-linkages` does what `setup_linkages()` and
`process_linkages()` do: the parse forest (`np-build-extraction`, on an
extractor state kept in Lisp), then the linkages, as many as the linkage
limit allows (picked at random, with the repeatable generator, when
there are more, or when the count overflowed), each extracted from the
forest, its links named, its path through the word graph found (the
linkages whose words follow none rejected, a rejected one's link cells
kept for the next try, as C keeps them) and its empty words removed;
`ls-post-process` does what `post_process_linkages()` does on them (the
two-pass scan of long sentences, each linkage's domains and rules on the
sentence's post-processor state, which lasts from one parse of the
sentence to the next, as C's post-processor does; the violations; the
scores), and `ls-sort` what `sort_linkages()` does: the linkages ordered
by the same comparison, which marks the duplicates, sorted as glibc's
`qsort()` sorts them (a merge sort, first half, second half, then the
merge, which decides which pairs are compared and so which linkages are
marked), and the duplicates removed when the options ask for it. The
post-processing's domains are sorted by size the same way, with no call
into C. The parse loop's hook now also gives each count's linkages and
the sorted ones (their words, links, names, paths, violations, scores,
duplicate marks and messages), and `tests/lisp-sentence-test.lisp` parses
each text with no help from C's loop: for the 2,009 texts, 18,799 steps,
67,016 linkages made, post-processed and sorted the same as C's, with no
call into C. On macOS, whose `qsort()` is not glibc's, the order of
linkages that compare equal may differ from C's there (C sorts with the
platform's `qsort()`). Two linkages compare equal only when they are the
same (duplicates) or when both break a post-processing rule and tie on
their counts and costs, so the first linkage can differ only in a
sentence with no valid linkage.

L-2.16c (M1, fourth stage: the count and the parse loop with no C
sentence). `ls-classic-parse` is `classic_parse()` (as
`lisp-classic-parse` translates it for a C sentence) for a sentence with
no C sentence: from the options' minimum to their maximum null count, it
prunes again when the null-count optimization asks for it (restoring the
disjuncts kept before the first pruning, `kd-snapshot` and `kd-restore`,
with no C copies), skips the null counts the pruning rules out, packs for
parsing, builds the fast matcher (`np-build-matcher` on the sentence's
own block and connector counts, the tables' sizes written back to them as
C writes them back to its `ncu`), and counts the linkages
(`ls-count-linkages`: `np-range` on a new memo, `is_short` and the
null count from the sentence), then asks for the linkages of a count
(the next stages; a function given to it meanwhile) and stops at the
first null count with a valid one. The resources are the sentence's: the
CPU time since its parse began against the options' `max_parse_time`,
checked by the count every 2^18 checks as `is_panic()` checks them, and
after the matcher, the count and the linkages as `classic_parse()` does.
The parse loop's hook now also tells where each run begins and each
count and its valid linkages, and `tests/lisp-sentence-test.lisp` parses
each text as `parse` does (with no null words, then, with no linkage, with
up to 1,000), giving the sentence with no C sentence as many valid
linkages at each null count as C found: for the 2,009 texts, 14,274
steps, 2,347 blocks packed for parsing and 2,422 counts the same as C's,
with no call into C.

L-2.16b (M1, second and third stages: the disjuncts and the pruning
with no C sentence). For a sentence split with no C sentence,
`ls-prepare-parse` does what `sentence_parse()` does before the parse
loop (the length check and the expressions' pruning), `ls-build` builds
and packs its disjuncts for pruning (the Lisp packing L-2.14q made for C's
room, here with no room), `ls-prune` prunes them at a level
(`pp_and_power_prune()`: power pruning, the mandatory links and their
crossings, the post-processing rules) on a pruning context made in Lisp,
with no C prune context, mlink table or power tables, and gives the null
count expected and each word's connector types (C's `ncu`), and
`ls-pack-parse` packs the pruned disjuncts for parsing. Where the pruning
asked C, it reads the sentence (its length and null count) or its
dictionary's facts, which now also hold the options' expression-pruning
lengths, disjunct cost, `max_disjuncts` and `islands_ok`, the
`no-mlink` test, whether the post-processing rules prune, the
post-processing knowledge, `min_len_encoding` and `MAX_SENTENCE`; C's
`mandatory_bad_connector` is a record that says `BAD_WORD`, one for all
sentences, as C's is. The parse loop of a C sentence tells a hook each of
its steps (`*parse-loop-hook*`: the counts and the result of each pruning,
the block packed for parsing), and `tests/lisp-sentence-test.lisp` now
takes the same steps on the sentence with no C sentence and compares them:
for the 2,009 texts, 5,735 steps, 1,864 blocks packed for parsing, the
same as C's, disjunct by disjunct and connector by connector, with no call
into C. The steps are those of a parse with no null words; the loop over
null counts (a pruning for each, the disjuncts saved and restored between
them) comes with the next stage, the count.

L-2.16a (M1, first stage: the split with no C sentence). A
LISP-SENTENCE stands for a sentence that has no C sentence: its handle (an
odd number below 4096, never a C object's address and never readable, so
a stray call into C with it fails at once) takes the C sentence's place
where the phases key their records by it, and while Lisp works on it
(`*ls*` bound) the tokenizer, the flattening and the lookup read what they
asked C about the sentence from the sentence itself and from its
dictionary's facts (the tokenizer's and the lookup's flags, the ZZZ
connector, the infix mark, the PRE/SUF classes, whether the word index is
Lisp's, each dialect tag's cost), read once when the dictionary is first
used this way: C splits one sentence then, which publishes the
dictionary's Lisp data and sets up the dialect, and that sentence is kept
for the one thing C is still asked during a split, the locale's class of
a character not met before. `ls-split` does what `sentence_split()` does
(the tokenizer, the slots, the expressions' lookup and the records'
import) with no call into C. `tests/lisp-sentence-test.lisp` loads
linkgram with every call into C counted and compares, for 2,009 texts
(2,000 corpus sentences and some made for it, empty ones included), the
codes and the records (every word, slot, X node and expression) with
those of C's split, and checks that splitting them all again calls C not
once. `parse` still goes through C, so the table's measures do not change
with this version; they will when M1's last stage is done.

L-2.15i (step 2 of the plan: the sentence's data in Lisp): the
tokenizer matches the dictionary's patterns without C. Until now each
pattern was Lisp's (a CL-PPCRE scanner, since L-2.14), but the chains of
them were walked by C's `match_regex()` and `matchspan_regex()`, which
called Lisp back for each pattern with the word in UTF-8 (25,000 calls
back and 10,000 calls into C for 300 parses). Now the tokenizer reads each
chain from C once for each revision of the dictionary's data (the regex
file's chain, and each affix class's patterns, `lg_rx_node()`: each
node's scanner, negation, capture group and name) and walks it itself, as
C does: the first pattern that matches gives the word's regex name (C's
string of it, kept as an address, is the name given to C's word); a
negated pattern that matches skips the patterns of the same name after
it; a capture group that did not match is no match. A chain with a
pattern C matches itself (the oracle's POSIX regex, `*lisp-regex*` NIL)
is left to C, as is every chain when `*lisp-pattern-chains*` is NIL.
`tests/pattern-chains-test.lisp` compares, with the switch on and off,
the name and C string each of 90 words gets, every affix class's span on
them, and the results of 392 parses; and checks that a chain with a
pattern Lisp does not have is left to C. C lines run by 300 parses:
1,089 before, 1,053 after (`regex-morph.c`: 42 to 6, `lg_rx_node()`);
calls into C: 1.35 to 1.30 million, besides the 25,000 calls back into
Lisp that are gone. The time is the same within the measure's noise:
1,500 parses took 9.3 to 10.0 s with L-2.15h, 9.0 to 10.8 s with
L-2.15i (best of five runs, four times each, one after the other).

L-2.15h (step 3 of the plan: what the parse asks C about the sentence and
its linkages): the questions the Lisp parse asked C again and again, a
call for each, are answered without one (`*lisp-parse-queries*` NIL asks
C each time, as before):

- the count's check of its resources (`is_panic()`, 0.49 million calls
  for 300 parses, with `lg_ct_get()`): its flag and work counter, and the
  sentence's error flags, are read and written where C keeps them (their
  places given once by `lg_ct_offset()`); C is asked only for the clock,
  every 2^18 checks, as C itself does; a test's work limit is read once
  for each count;
- the extractor's failure (`lg_ex_failed()`, 64,000), read where C keeps
  it;
- each linkage's post-processing: the Lisp loop calls Lisp's domains,
  scan and score itself, not through C's `do_post_process()`,
  `lg_pp_scan()` and `linkage_score()`, which called them back, nor C's
  cleaning of domain data that Lisp's results do not have; when C verifies
  the post-processing, its wrappers are used, as before;
- what the linkages made in Lisp read of the sentence and the options
  (`lg_lk_sent_info()`, `lg_ex_verifying()`, 68,000), read once for each
  parse forest;
- linkage I of the sentence (`lg_pp_linkage()`, 50,000), found from where
  the linkages start and the size of one;
- a linkage's fields, cost and message (`lg_pp_lget()` and others, 0.1
  million), the sentence's 16 fields and the options' 17 (`lg_so_*`,
  84,000), each read or written in one call;
- `BAD_WORD`, a constant (`lg_dp_bad_word()`, 58,000), read once.

`tests/parse-queries-test.lisp` compares, with the switch on and off, the
results of 806 parses (from the records and through C's linkage API), the
counts' memo traces, exhaustion and work under work limits of 50 to
50,000 checks (100 cases), and the results while C verifies the
post-processing; and injects failures into the domains and the score
called directly. Calls into C by 300 parses: 2.4 million before, 1.3
million after; C lines run: 1,092 to 1,089 (the new one-call readers and
writers run lines of their own). The time is the same within the
measure's noise: 1,500 parses took 8.6 and 9.1 s with L-2.15g, 8.8 and
8.8 s with L-2.15h (best of five runs, twice each, one after the other).

L-2.15g (step 2 of the plan: the sentence's data in Lisp): C gets copies
of a sentence's words (its Gwords, and each slot's unsplit word,
alternatives and words) only when a C reader asks for them
(`lg_nt_word_views()`: the token dump, the printing of the sentence's
words and of the word graph, C's morphology check, C's wildcard word
list, C's debugging prints of the expressions); the slots themselves,
with their optional flags, are C's from the start, for C's counter and
pruning. The sentence's `lisp_words_pending` flag says the copies are not
made yet; a failure to make them is a tokenizer error, leaving the flag
set. `*lisp-word-copies*` NIL makes them at once, as before. What Lisp
gives C that refers to the words makes their copies first: the X nodes'
copies (`td-publish-x`), a linkage's copies (`lk-publish`), the null
morphemes' joined node of a displayed linkage, and the disjuncts' and
connectors' sets of word origins when C gets copies of a block
(`kd-origin-view`). For that, the Lisp parser no longer refers to the
words through their C copies: a disjunct built from the records has its
word (its record) as its origin, the word's own C set of origins being
found only when C gets copies; the matcher compares the alternatives of
two words on their records' hierarchy positions (kept by the
flattening), not by reading and rewriting C's; and the slots' optional
flags are read once from the records (`sentence-optional`), not from C
for each question (`lg_dp_optional()`, 52,000 calls for 300 parses).
`tests/word-copies-test.lisp` checks that 600 ordinary parses make no
copies; compares, with the copies made on demand and at once, the
results of 1,509 parses (from the records and through C's linkage API),
the token dumps and pruned-expression dumps of 7,925 splits, C's words,
spans and diagrams of the first linkages of 200 sentences, and the
results with C's parse loop and C's matcher; and injects a failure to
make the copies. C lines run by 300 parses: 1,148 before, 1,092 after
(`tokenize.c` 83 to 61, `native-token-data.c` 63 to 54, `wordgraph.c` 40
to 19); calls into C: 2.7 million to 2.4 million. The time is the same: 1,500
parses took 10.2 s with L-2.15f and with L-2.15g, measured one after the
other (best of five runs, twice each), on a machine slower that day than
when the earlier versions were timed; only times taken the same day
compare.

L-2.15f (step 2 of the plan: the sentence's data in Lisp): the tokenizer,
the flattening and the lookup make a sentence's words (the Wordgraph's
Gwords: the sentence words, the alternatives they are split into, the
edges between them), its slots and its X nodes as Lisp records (`TD-WORD`,
`TD-SLOT`, `TD-X`; a `TG` holds them from one phase to the next,
`src/token-records.lisp`); C gets its copies of them once, when the phases
are over, as before. Until now the Lisp tokenizer built C's Gwords through
C calls, and the tokenizer's import read them back into the same records.
The tokenizer's operations on a word (`src/token-graph.lisp`) work on a
record or on C's Gword, so the C graph is still made when
`*lisp-token-records*` is NIL (the oracle), for a dictionary that splits
words at random (anysplit, which C does on its Gwords), for a generation
dictionary (whose categories are C's expressions), and for a sentence
whose records are not imported (C's own storage, text that is not UTF-8).
Three things the tokenizer read from C each time are now kept with the
dictionary's Lisp affix data (a `TOK-CACHE`): the affix classes' strings
as C's view of them gives them (for one revision of the view; they were
read again for each sentence, 0.18 million calls for 300 parses), and the
locale's white space, upper and lower case of each character, as C gives
them. The maps between the words' C copies and their records are made
with the copies instead of by walking C's graph for each linkage and
block (`kd-word-maps`). `tests/token-records-test.lisp` compares, with the
switch on and off, the result, the token dump and the pruned-expression
dump of the split of 7,929 sentences, and the parses of 1,513; checks that
no C word or slot exists before the import, the cases left to C's
Gwords, and failures injected into each phase. C lines run by 300
parses: 1,274 before, 1,148 after (`tokenize.c` 166 to 83,
`native-token-data.c` 77 to 63, `wordgraph.c` 54 to 40); calls into C:
3.6 million to 2.7 million. The time is the same: 1,500 parses took 7.9 s
with L-2.15e and with L-2.15f, measured one after the other (best of five
runs, twice each); the work the C calls did is now done in Lisp.

L-2.15e (step 3 of the plan begun: the linkage as a Lisp object): a
linkage made in Lisp keeps its links, words and display paths in its Lisp
record. C's linkage gets its sizes and scores, and copies of the rest only
when a C reader asks for them (`lg_lk_views()`, `linkage/linkage.h`:
`linkage_get_word()` and the other readers of the linkage API, the
diagram, the disjuncts, the links and domains, PostScript, C's
post-processing, scoring, sorting and morphology check, and the
constituent tree when C builds it); the linkage's `lisp_views_pending`
flag says they are not made yet, it moves with the linkage when C sorts
the linkages, and a failure to make them is a post-processing error,
leaving the flag set. `*lisp-linkage-contents*` NIL makes them at once, as
before. Lisp's own readers no longer ask C either: a linkage's record is
found from the id C keeps in the linkage, read from its memory instead of
by a call (`lg_lk_id()` was called 1.6 million times by 300 parses); the
link labels compared, scanned and put in the constituent tree are the
record's Lisp strings, not C's (each was copied into C's string set and
read back); the constituent tree reads the record's words; and the
accessors of a linkage make no list for each call.
`tests/linkage-contents-test.lisp` checks that 600 ordinary parses make
no copies; compares linkgram's results for 606 sentences with the copies
made at once and through C's linkage API; checks, for 156 sentences and
C's readers (words, links, diagram, disjuncts, links and domains,
PostScript, constituent tree), that the copies are made when asked for and
that the readers give what they give with the copies made at once; and
injects a failure to make them. Calls into C by 300 parses: 9.2 million
before, 3.6 million after; C lines run: 1,277 to 1,274; 1,500 parses: 8.4
s to 8.1 s. (`tests/native-linkage-test.lisp` and
`tests/linkage-storage-test.lisp` follow `lk-publish`'s new argument.)

L-2.15d (step 2 of the plan, the sentence's data in Lisp; first part):
the sentence's expressions stay in Lisp. Looking up a word now copies the
dictionary's records into new Lisp records of the sentence's own
(`se-copy`, `src/sentence-expressions.lisp`: the dialect cost added to a
tagged node, as `copy_Exp()` does), held by the X nodes of the token
records, instead of into C expressions read back node by node. The quote
rule (`add_empty_word()`: `({ZZZ+}) & E`), expression pruning
(`expression_prune()`: purging, the connector tables, the distance bounds,
the passes) and the building of disjuncts read the records. C gets copies
of the X nodes and expressions only when a C reader asks for them
(`lg_nt_x_views()`, called by C's disjunct building, C's expression
pruning, `lg_ep_dump()` and `lg_tok_dump()`): the sentence's
`lisp_x_pending` flag says they are not made yet, and a failure to make
them is a tokenizer error, leaving the flag set. `*lisp-sentence-expressions*`
NIL makes C's copies at once, as before. `tests/sentence-expressions-test.lisp`
compares, with both settings, the parse results of 1,500 corpus sentences
and the token dump and pruned expressions' dump of 7,918, checks that the
copies are made only on demand, and injects failures (making the copies,
pruning the records). The tests that build or read C's expressions
themselves (`exprune-test`, `pruning-test`) ask for the copies first; the
dictionary failure tests (`word-index-test`, `dictionary-storage-test`)
also make the copy into the sentence's records (`se-copy`) fail. Calls into C by 300 parses: 68.7
million before, 9.2 million after (the expression round trip:
`lg_nd_field` 14 million, `lg_dj_exp_*` 18 million, `lg_cd_get` and
`lg_nd_fill` 3.7 million each); C lines run: 1,302 to 1,277. The first 1,500
corpus sentences parse in 8.9 s instead of 11.2 s.

L-2.15c: while parsing, the dictionary is read in Lisp only. A word's
expressions are copied into the sentence from the dictionary's Lisp
records (`wi-copy-expression`, `src/word-index.lisp`: each node, the
dialect cost added to a tagged node, the operands in order, as
`copy_Exp()` does), not from C copies of the dictionary made for each
lookup and copied again. `word_contains()` (`dict-utils.c`), which the
tokenizer uses to recognize entities, is translated on the records
(`exp_contains()`, `exp_compare()`). `tests/word-index-test.lisp` now also
compares 13,694 copies of words' expressions, node by node, with those
made from C's copies, and 46,575 `word_contains()` answers with C's; a
failed copy fails the parse. C lines run by 300 parses: 1,364 before,
1,302 after (`dict-utils.c` 38 to 0, `native-dictionary.c` 29 to 7).

L-2.15b: `parse`, linkgram's own API, reads the best linkage from its Lisp
record instead of through C's linkage API (`linkage_get_word()`,
`linkage_get_word_char_start()`, `linkage_get_link_label()`,
`linkage_print_constituent_tree()` and the others): the displayed words
and the links as the record holds them; each word's characters, from the
display path's word-graph nodes (their byte offsets, counted as C counts
them, in UTF-8 characters); the constituent tree, made by the Lisp builder
(`src/constituents.lisp`) without the round trip through C (C gave the
tree's bytes as a C string). C still makes the linkage (`linkage_create()`,
which has Lisp show its words). `*lisp-result*` NIL reads C's API, the
oracle; so does a linkage without a record of its words, and the
constituent tree while C compares it with its own.
`tests/lisp-result-test.lisp` compares every result (text, verdict,
words, spans, null count, links, tree, diagnostics), complete and partial,
for 2,848 sentences (BLiMP, 1,500 corpus sentences, words beyond ASCII),
with the linkages made and shown by Lisp and by C, and a failed tree.

L-2.15a: the block Lisp packs for parsing has no C copies unless a C
reader asks for them, as L-2.14v did for the block packed for pruning.
In Lisp's parse loop, the native matcher, counter, forest and linkages
read the records; post-processing now scores and compares linkages on
their records too (the chosen disjuncts' costs and words, the link
connectors' descriptors, names and multi flags), and a linkage's record
gives C null pointers for its chosen disjuncts and link connectors until
the copies exist. An ordinary parse makes none. When a C reader comes
(`lg_kd_parse_views()`, `native-disjunct-data.c`), C's copies are made
from the records (operation 7) and the sentence's linkages are given to
C again with pointers to them: C's matcher, Lisp's matcher on C's copies
(`*lisp-native-parse*` NIL), C's forest and linkages, C's post-processing,
scoring and sorting (or Lisp's while they compare with C's), C's
constituents, and the readers of a linkage: the diagram, PostScript, the
disjuncts, the links and domains, a link's connector names, a word's
disjunct and its cost. Since C may have freed its tracon sharing by then,
the block keeps where C's room starts (`kd-block-dbase`, `cbase`). C's own
parse loop, the oracle, still gives the copies at once.
`tests/parse-views-test.lisp` checks that 153 ordinary parses make no
copies; compares what each of C's linkage readers gives (diagram,
disjuncts, links and domains, PostScript, connector names, disjunct
strings and costs) after Lisp's loop, copies made on demand, and after
C's loop; parses with C's matcher and with the matcher on C's copies; and
a failure to make the copies, which fails the reader and not the parse.

L-2.14z: the linkage loop is Lisp's. After a count, `classic_parse()`
calls `setup_linkages()` and `process_linkages()` (`parse/parse.c`);
`lisp-linkages` and `lisp-process-linkages` (`src/parse-loop.lisp`) now
do what they do: build the parse set, make the linkage array (as many
linkages as were found, up to the linkage limit), then try linkages, the
first ones, or at random when there are more than the limit (a negative
index seeds the choice, up to 250,000 tries more than the limit), keep
those whose morphology is acceptable, count the rejected ones, cut the
array to the linkages made and free the one left ready, also when a step
fails. Lisp makes each linkage from the native records (`nl-process`,
L-2.14t) directly, without a C callback; C, from its copies, when Lisp
cannot (`lg_cp_c_linkage`). What stays in C are the steps that make and
free C's structures (the extractor, the linkage array, a linkage) and the
messages. `tests/parse-loop-test.lisp` now also compares 403 sentences
with the linkage limit at 3, 1 and 100, complete and with null words,
with C's loop, with the linkage loop in C (`*lisp-linkage-loop*` NIL) and
with the linkages made by C (`*lisp-native-linkages*` NIL).

L-2.14y: the connector descriptors are Lisp's. Each connector name of the
dictionary (S, Ss*s, hMVp, ID3k5...) has a descriptor, which the reader
makes and numbers (`condesc_add()`, still C's). `src/condesc.lisp`
translates `condesc_setup()` (`connectors.c`), which finishes them when
the dictionary is read: the head/dependent mark (a leading h or d), the
upper-case part, its number (the descriptors sorted by it, equal parts
numbered alike), the lower-case part packed into a number and a wildcard
mask, 7 bits a letter, and how far each connector may reach (the
`LENGTH-LIMIT-n` definitions in their order, then 255 unless
`UNLIMITED-CONNECTORS` is defined). The results go into C's descriptors,
which the C code still reads, and into one Lisp record per descriptor
(`condesc`), in a vector by number. The parser's records now refer to
these records: the dictionary's expressions, the disjuncts' connectors
built and packed in Lisp, the matcher, the counter, pruning (expressions,
power, post-processing rules) and link names. The caches each of them kept
of C's descriptors, by address, are gone; a C copy's descriptor is found
by its number, and a C copy made from a record gets the C descriptor's
address from it. `tests/condesc-test.lisp` compares every descriptor,
field by field, with C's `condesc_setup()` (`*lisp-condesc*` NIL) on the
dictionary, on a copy without `UNLIMITED-CONNECTORS` and on one with
definitions that override one another, wildcard ones, h and d connectors
and a lower-case part too long; the match of 34,000 pairs of descriptors
with C's `easy_match_desc()`; 800 parses with both setups; and a failed
setup.

One case where C's result is not defined by the code: a `LENGTH-LIMIT-n`
definition with a `*` (`ID*`, any upper-case part starting with ID) is
applied by `set_condesc_length_limit()` to the descriptors sorted by
upper-case part, from the first with that part on, while their whole name
starts with the prefix. A name with the head/dependent mark (`hWa`) has
the same upper-case part as `Wa` but does not start with W, so the scan
stops there, and which descriptors of that upper-case part come before it
depends on how `qsort()` orders equal elements, which C does not fix.
Lisp keeps them in the order of C's hash table, which is the order
glibc's `qsort()` gave in our tests; macOS's may give another. The English
dictionary has no such definition, and the test avoids it.

L-2.14x: words are looked up in Lisp. C reads the dictionary into a
binary tree of words (`dict-ram/dict-ram.c`); when the dictionary is
imported into Lisp, `src/word-index.lisp` copies the tree into arrays
(each node's word as bytes, its children, its entry) and translates
`rdictionary_lookup()` with its three orders: bare (`run` finds `run`,
`run.v`, `run.n`), strict (the same word, subscript included) and
wildcard (`run*`, `run*.v`; the `!!` command and generation mode), and
`dict_node_exists_lookup()`. The matches come in the order of C's lookup
list, which is the order of a word's expressions. The tokenizer
(`dict-has-word-p`, `word-is-known-p`) and the expression lookup
(`lx-word-expressions`) ask the index directly; C's own lookups
(`dictionary_lookup_list()`, `dictionary_lookup_wild()`,
`dict_has_word()`, for the C helpers still called at parse time) call it
too and make their lists from the nodes it returns
(`native-dictionary.c`). C's tree stays: the reader builds it, and it is
the oracle (`*lisp-word-index*` NIL). Copying it takes about 20 ms when
the dictionary opens. `tests/word-index-test.lisp` compares 1.9 million
lookups node by node with C's (every one of the 102,463 words, strings
made from them, wildcards, words with bytes above 127, random bytes),
C's entry points through the index, 1,800 parses with the index and with
C's tree, and failures.

L-2.14w: the parse loop is Lisp's. `src/parse-loop.lisp` translates
`classic_parse()` (`parse/parse.c`): which null counts to try, from the
options' minimum to their maximum; when to prune again and for which null
count (the null-count optimization, off with islands and for sentences
shorter than 30 words); when to save the disjuncts and restore them before
pruning again (the one-step parse); when to skip a null count that pruning
showed impossible; when to pack for parsing, build the matcher, count,
make the linkages, post-process them and stop; what to free, also when a
step fails. Lisp's sentence controller (`so-parse`,
`src/sentence-storage.lisp`) calls it in place of C's. Each step is a C
function doing one statement or block of `classic_parse()` (`lg_cp_*`,
`parse/parse.c`), most of which call Lisp in turn; `classic_parse()`
stays as the oracle (`*lisp-parse-loop*` NIL). `tests/parse-loop-test.lisp`
compares the parser's code, counts, null count and the first 25 linkages
(words, links, cost) of every sentence with C's loop, in four settings
(complete; one or two null words; with islands; zero to three null words),
on 1,340 BLiMP and 2,000 corpus sentences, then long sentences that prune
again and restore, partial parses, and failures in a step or in the loop.

L-2.14v: pruning works on the native records, and the block Lisp packs for
pruning has no C copies. The power tables are built in Lisp from the
records (`kd-power-tables`, as `power_table_init()` does; C no longer
builds them when Lisp prunes), and the mandatory-link, crossing and
post-processing-rule pruning run on the records
(`src/native-prune.lisp`: `nr-build-mandatory-links`,
`nr-mark-mandatory-crossings`, `nr-prune-postprocessing-rules`), with
connector names read from their descriptors. Power pruning no longer asks
C for a word's disjuncts. So no C address of that block is kept or looked
up, and nothing is written to C's room for it, unless a C reader asks
(operation 6, `kd-ensure-views`): C's own pruning (`*lisp-pruning*` or
`*lisp-power-prune*` NIL), C's packing for parsing, and C's pruning traces
and snapshots (the tests that compare pruning with C). In an ordinary parse
none is made. `tests/native-prune-test.lisp` compares the first 25
linkages of every BLiMP sentence, complete, with null words and with
islands, with copies made and without, checks that none is made, that each
C reader gets them, and failures; `pruning-test.lisp`,
`power-prune-test.lisp` and `count-test.lisp` compare the pruning and the
counts with C; `make check-oracle`: 1,340 of 1,340 whole parses the same as
C.

L-2.14u: a linkage's displayed words are made in Lisp. `linkage_create()`
asks Lisp (`lg_lk_display`, `src/native-linkage.lisp`), which does what
`compute_chosen_words()` does on the linkage's record when the morphology
is shown (always in English, which has no infix mark): the displayed words
and the display path; null words in brackets, a single one, a whole null
alternative shown as its sentence word, or several null morphemes joined
into one word-graph node (C makes the node, `lg_lk_null_join`); the `.I`
of idioms dropped; subscript marks printed as dots; guess marks (`[!]`,
`[~]`, `[&]`, `[?]`); then the inner words of null blocks dropped and the
links renumbered as `remap_linkages()` does. C still does it when the
morphology is hidden, with the `removeZZZ` test option, and for linkages
without a native record. `tests/native-linkage-test.lisp` now also
compares each linkage's record after its words are made (words, display
path, chosen disjuncts, all link cells) with C's, on the same sentences,
and on sentences whose forced null counts give whole null alternatives and
joined null morphemes (the corpus gives the latter only so). Time: the
same. Measured: making the C copies of the block for parsing takes 0.01 to
0.03 s of the 6 to 11 s (the pruned block is small); those of the block for
pruning take 0.68 s. The gain expected from removing C copies is there, in
pruning, not in the parsing block, as earlier notes here supposed.

L-2.14t: linkages are made in Lisp from the native records. For each
linkage, `process_linkages()` (`parse/parse.c`) asks Lisp
(`lg_lk_process`, `src/native-linkage.lisp`), which extracts it from the
native forest into a draft (the chosen disjunct records and C's link
array, 2N cells), names the links from the connectors' descriptors
(`compute_link_names()`, `intersect_strings()`), finds its path through
the native word graph (`sane_linkage_morphism()`, with the island count
of `num_islands()`), drops the optional words the path skips
(`remove_empty_words()`, `remap_linkages()`), and makes the linkage's
record, which it then gives to C as a view. C no longer extracts, names
or checks these linkages, and Lisp no longer reads them back from C
through the address table. The spare cells of C's link array are kept as C
keeps them (the leftovers of a rejected attempt, the connectors
`remap_linkages()` swaps), because the duplicate comparator can read them.
C still does it all for forests on its copies, dictionaries with a
SANEMORPHISM rule, generation, and while C compares forests.
`tests/native-linkage-test.lisp` compares every linkage's record as first
given to C (fields, chosen disjuncts, links with their connectors and
names, path) and the first 25 displayed linkages with C's own: 1,340
BLiMP sentences and 2,000 corpus sentences, complete, with null words and
with islands (448,453 linkages, 12,003 rejected by the morphology check,
8,894 with optional words dropped in 2,000 sentences); `make check-oracle`:
1,340 of 1,340 whole parses the same as C. The time is unchanged; the
displayed words (`compute_chosen_words()`) are still made in C.

L-2.14s: fast matching, counting and the parse forest read the native
records. `src/native-parse.lisp` translates `fast-match.c`, `count.c` and
the forest of `extract-links.c` again, as `src/fast-match.lisp`,
`count.lisp` and `extract-links.lisp` do, but on the typed records of the
block packed for parsing: a connector's nearest and farthest words, multi
and tracon id come from its record (`kd-c-fields`), the matcher's flags and
the cached counts live in the disjunct's record (`kd-d`), the matcher's
buckets are vectors of records, the expectations of each connector are
typed records in vectors indexed by tracon id, and the memo maps a fixnum
key to a fixnum count. No C address is kept and none is looked up in a
table; C is called only for the time limit and at the end, when a linkage
names its disjuncts and connectors (their C copies). The earlier
translations stay for C storage and for C's own comparisons
(`tests/fast-match-test.lisp`, `extract-links-test.lisp`,
`storage-test.lisp` run them with `*lisp-native-parse*` NIL).
`tests/count-test.lisp` compares the native memo with C's, entry by entry
(7,916 corpus sentences, complete, with nulls, with islands);
`tests/native-parse-test.lisp` compares the first 25 linkages of every
BLiMP sentence in the three settings with the earlier translation, and
checks the ownership, collection and failures; `make check-oracle`: 1,340
of 1,340 whole parses the same as C. Counting fell from about 9% to about
3% of the time on long sentences; the whole is within the machine's noise.

L-2.14r: Lisp also packs the block for parsing. After power pruning,
`classic_parse()` asks Lisp (`lg_kd_native_parse_pack`,
`src/native-disjuncts.lisp`) to pack the pruned records as
`pack_sentence_for_parsing()` does: tracon ids from 256 in each
direction, shared tails only among connectors with the same nearest and
farthest words, the token change that resets the sharing, and each
connector's word origins (C's `gword_record_in_connector()`, last
disjunct wins). C makes room (`pack_sentence_for_parsing_native`, zeroed
so that a failed import leaves no stray pointers) and the import installs
the Lisp records. `tests/native-pack-test.lisp` compares every parsing
block with C's too: 1,202 of 1,202 BLiMP blocks and 6,495 of 6,495 corpus
blocks the same; `make check-oracle`: 1,340 of 1,340 whole parses the
same as C. The time is unchanged (C's copies remain, as below).

L-2.14q: the parser takes the disjuncts Lisp builds. `classic_parse()`
asks Lisp (`lg_kd_native_build`, `src/native-disjuncts.lisp`) for the
packed block for pruning; C makes room for it
(`pack_sentence_for_pruning_native`) and no longer builds disjuncts,
removes duplicates, sets up connectors or packs them; the import installs
the Lisp records instead of reading C's, and writes C's copy from them.
C still builds them when Lisp cannot (`max_disjuncts`, C's random
trimming; generation dictionaries) and when `*lisp-native-pack*` is NIL,
which `tests/native-pack-test.lisp` uses to compare every block with C's.
Each connector record is made once per shared clause tail, as C's
Connector is (`tcon-nx`); duplicates and shared tails are found by
32-bit hashes and compared in full. Measured in one session, the same
code with the switch on and off: about the same time (short sentences
11.0-11.8 s against 11.2-12.0 s; long ones 6.3-6.7 s against 6.0-6.3 s).
The gain waits for C's copies of the records (`kd-register-views`,
`kd-publish`, about 10%), which the next steps remove.


L-2.14p begins building the disjuncts in Lisp, straight into the native
records: `src/native-disjuncts.lisp` translates what C does between the
pruned expressions and the block power pruning reads --
`build_sentence_disjuncts()`, `eliminate_duplicate_disjuncts()`,
`setup_connectors()` and `pack_sentence_for_pruning()` -- into typed
records (`kd-d`, `kd-c`) and vectors. For now it runs beside C:
`tests/native-pack-test.lisp` (in `make check`) compares the Lisp block,
field by field, with the one C packs for each sentence. Next, the parser
will take the Lisp block, and C will no longer build its own.

One C detail it keeps: `nearest_word` is a byte, and `set_dist_fields()`
counts each connector's nearest word from the next one's stored byte. A
left connector that would reach before word 0 wraps to 255 (`BAD_WORD`)
instead of going negative, so `setup_connectors()`'s test for it never
fires; power pruning removes such disjuncts later.

L-2.14o is L-2.14n with the fixes of the audit of 6 December 2026 (see
"Audit" below): two memory faults, the collection checks of the tests,
the compiler warnings, `make check-oracle`, and post-processing and
pruning made faster (33 s to 12 s on the 1,340 BLiMP sentences).

L-2.14n adds Lisp owners for sentences, parse options and resource state.
Sentence splitting and the top-level parse controller now run in Lisp,
calling explicit construction/algorithm boundaries. Original input bytes,
result counts, status and native token/linkage roots belong to the sentence.
Option defaults, feature/configuration bytes and resource limits belong to
independent Lisp objects. C API readers use the native owners; remaining C
algorithms receive views. Timeout/reset decisions run in Lisp. C sampling
support shares the existing Lisp random step; independent C arithmetic and
sentence controllers remain available for verification.

This is **not yet the end of L-2.14**. C still supplies dictionary matching
and connector metadata, construction/morphology/display helpers and the
classic parse-loop scaffold. See [the remaining work](NATIVE-STORAGE.md#remaining-storage-work).
The dictionary file format and grammar rules are unchanged.
The build and test commands allow SBCL up to 4 GiB of Lisp heap, allocated
as needed, for unusually long corpus sentences. Override this with
`make SBCL_FLAGS="--dynamic-space-size 8192"` if a workload needs more.
It extends L-2.14a through L-2.14m. Subsequent checkpoints use L-2.14r,
and so on; L-2.14 marks the finished migration.

Native options keep separate debug/test/configuration byte vectors and
separate C getter views. Unlike the original C static feature buffers,
setting one native option no longer changes another. Formatting, truncation
and byte values still match C for a single option. Native retries release
previous linkage views before allocating the next result set.

The storage passes move counting memo entries, word-skip vectors,
cached candidates, matcher buckets/nodes/stacks and extraction forests to
ordinary Lisp hash tables, vectors and structures. Their ownership ends
with the corresponding parser context; SBCL collects them, including
cycles in the forest. In ordinary all-Lisp runs, these workspaces allocate
no C memo, word-vector, cached-list, matcher-node or forest-node records.
The post-processing link graph, ignored links, visited vector, domains,
member lists and parent/child forest also remain in Lisp. The Lisp
constituent builder reads these objects directly. Ordinary parsing allocates
no C graph/domain arrays or list nodes. C algorithms and verification
receive temporary compatibility views when needed. The verifier reads the
authoritative Lisp memo entries directly. Sentence link names, active-rule
selectors and selected-rule indices now also stay in Lisp hash tables and
lists. Ordinary parsing allocates no C link sets or selected-rule arrays
for these collections. The C oracle receives fresh views before and after
each comparison, so changes to the Lisp collections are visible to it.

Linkage domain names now live in Lisp vectors, lists and owned strings.
They survive cleanup of the temporary domain graph. A stable integer ID
travels with each linkage when C sorts or moves it; C never holds a pointer
to a movable Lisp object. C output functions receive a string-array view
on request. Freeing the linkage releases both the native names and any
C view. The original C output API and name ordering are preserved.

The pruning flag, global/local firing counts and current rejection message
now belong to the Lisp sentence context. They survive temporary graph
cleanup. C scalar readers use callbacks; C controllers and the oracle
receive field copies at their boundaries. A rejection message attached to
a C linkage gets its own C string copy, which survives replacement of the
current Lisp message.

Dictionary-level rule-use counters now live in shared Lisp vectors. Both
C and Lisp pruning/post-processing read and update the same owner. The
counters survive sentence cleanup and are collected when the dictionary
closes. Ordinary native runs leave the C counter fields unused. The C
reference uses temporary counter values and restores them afterward;
verification does not count the same rule use twice. Rule definitions and
their link sets now share the Lisp dictionary owner.

Knowledge-file token tables are now Lisp vectors and structures. They
preserve token order, quotes, comma groups and earlier `@SET` references;
UTF-8 bytes pass through unchanged. Native rules are built directly from
these tokens. The retained C rule builder can request token views for
comparison. Once construction finishes, the native lexer and its views
are released. The original C lexer remains
available for comparison and for `*lisp-storage* = nil`. Run
`sbcl --script tests/pp-lexer-test.lisp` to compare both English knowledge
files and synthetic cases, including complete rule definitions, collection
and partial-reader failures. A nonempty self-reference is rejected before
expansion; the original C scanner loops indefinitely on that input.

Starting-link/domain pairs now come directly from the native token table.
Their order and duplicates are preserved. Lisp sentence contexts share
the native entries; C readers use callbacks and receive owned string
views. Native parsing allocates no C starting-link array or derived
bounded-start set. Run `sbcl --script tests/pp-starts-test.lisp` to compare
the maps with C and check sharing, collection, mutations and reader errors.

Dictionary lookups use the retained C word-matching index. The entry values
and expression DAGs are Lisp-owned; C never holds pointers into moving
Lisp memory. Lookup and dictionary-dump boundaries refresh C views from
the native expressions. Connector descriptors and sentence-generation
categories remain C-owned. Generation dictionaries
continue to use C storage in this checkpoint. Run
`sbcl --script tests/dictionary-storage-test.lisp` to compare every entry
and shared expression with C, both dictionary readers, sentence results,
collection, native mutations, stale C views and failed callbacks.

The canonical tokenizer result now owns its nodes, edge/hierarchy vectors,
byte offsets, alternative identities, flattened slots and slot-expression
DAGs in Lisp. Import releases the original C graph, slot array and
expression/list pools. C parsing uses fresh, mutable workspace views;
its pruning and linkage changes leave the canonical native result intact.
Sentence destruction releases both. Malformed UTF-8 retains the existing
raw-byte C backend, selected before native graph ownership begins.

Affix classes preserve their ordered strings, regex specifications and
morphology settings. Dialect data preserves tag IDs, table/section order
and exact costs. Dictionary readers request cached C views; changes in
native data invalidate them and the dependent dialect cost caches.
A partially written view is invalidated before construction starts, so
failure recovery rebuilds it even when the old native values are restored.
Computed dialect costs and accepted option configurations are Lisp-owned;
temporary C cost arrays are released immediately after setup. Independent
option sets retain separate native cost vectors. C expression readers
query these vectors. Closing dictionaries or options releases their owners.

Run `sbcl --script tests/token-data-test.lisp` for independent C/native
comparisons over all 7,916 corpus sentences, moving collection, graph
cycles, exact reconstruction,
affix/cost/configuration mutations, raw-byte input and partial-write failures.
The full tokenizer suite compares 7,916 sentences in five stage configurations.

`*lisp-storage*` defaults to `t`; setting it to `nil` before opening the
dictionary selects the previous C storage for these workspaces. Algorithm
switches remain independent. Run `sbcl --script tests/storage-test.lisp`
to check ownership, collection during callbacks, mixed backends and cleanup
following errors. The existing counting, matcher, extraction,
post-processing and constituent suites also exercise the new backend. See [the migration plan](NATIVE-STORAGE.md)
for the remaining work. The C dictionary matching index, connector descriptors,
construction helpers, morphology/display helpers and classic parse-loop scaffold
remain. Canonical connectors, disjuncts, linkage records, post-processing rules,
sentences and options are now Lisp-owned. L-2.14 is not yet a completed release milestone.

## Done

- **Stage 1: the C library, built by make alone.** `c/` holds the C files of
  Link Grammar's core (`c/README.md` says which and what changed); `make`
  compiles them into `build/liblinkgram.so` (`.dylib` on macOS), without
  autotools, PCRE2 or SQLite. `data/en` is Link Grammar's English dictionary,
  with a few rules added (see "The English dictionary" below).
- **Stage 2: parsing from SBCL.** `src/lg.lisp` calls the library through
  sb-alien, SBCL's own interface to C: `(linkgram:parse "What did you read?")`
  gives the number of complete linkages and, for the best one, its words,
  links and constituent tree as Lisp data. `scripts/lg-judge.lisp` prints a
  verdict a sentence (1 accepted, 0 rejected), like Link Grammar's C.
  On BLiMP's 134,000 sentences and two papers (134,390), its verdicts are
  identical to Link Grammar's own build.
- **Stage 3: the patterns in Lisp.** Link Grammar guesses the class of a
  word its dictionary lacks ("proinflammatory", "BRCA1-positive",
  "2,500") with the patterns of `data/en/4.0.regex`, and splits off
  punctuation with those of `data/en/4.0.affix`. They are now matched in
  Lisp: as `src/lg.lisp` opens the dictionary, it gives C three Lisp
  functions (SBCL callbacks, `lg_set_regex_callbacks` in
  `c/link-grammar/dict-common/regex-morph.c`), and C calls them to compile
  each pattern and to match it, with CL-PPCRE (`src/regex-file.lisp`).
  `(setf linkgram:*lisp-regex* nil)` before the dictionary opens gives
  them back to C. On BLiMP's and the two papers' 134,390 sentences, the
  verdicts are the same as C's (30 November 2026).
- **L-1.2: the dictionary files, read in Lisp.** `src/dict.lisp` is a
  translation of C's `read-dict.c`: it reads `data/en/4.0.dict` and
  `4.0.affix` (their tokens, comments, quoted words, connectors,
  expressions with their costs and dialect tags, macros, word files,
  `#define` and `#include`) and reports the same errors in the same words.
  The structures it builds are still C's (the parser is C's): at each step
  it calls a small C function that does what the C reader does there
  (`lg_dict_*` in `c/link-grammar/dict-file/read-dict.c`).
  `tests/dict-test.lisp` writes out the whole dictionary as each reader
  built it (102,457 words) and finds them identical; it does the same for
  35 cases of `tests/dict-cases.txt`, the features `4.0.dict` does not use
  (`^`, `$`, `#include`) and the errors. In two of them, C's own reader
  is wrong (it writes a word it never ended: `buffer overflow detected` on
  a word longer than 250 bytes; stale bytes after a quoted word that never
  ends); there only the Lisp reader is checked. On the 134,390 sentences,
  the verdicts are the same as C's. `(setf linkgram:*lisp-dictionary*
  nil)` before the dictionary opens gives the reading back to C.
- **L-1.3: the disjuncts, built in Lisp.** A word's expression says
  which links it can make; a disjunct is one way of making them: a list
  of connectors to the left, one to the right, and a cost. Before parsing
  a sentence, each word's expression is multiplied out into its disjuncts
  ("or" puts lists of alternatives one after the other, "and" combines
  every alternative of one side with every one of the other).
  `src/disjuncts.lisp` translates C's `build_clause` and `build_disjunct`
  (`prepare/build-disjuncts.c`) and does this for every word of every
  sentence, in C's order, sharing the tails of the connector lists as C
  does (its "tracons"); the disjuncts are still C structures, made by
  small C functions (`lg_dj_*`). `tests/disjunct-test.lisp` writes out
  the disjuncts of the dictionary's expressions as C builds them and as
  Lisp builds them and finds them identical: all 3,435 expressions, 27.3
  million disjuncts, with `FULL=1`; the 2,975 that make up to 20,000
  clauses (5.9 million disjuncts) in `make check`. On the 134,390
  sentences, the verdicts are the same as C's. `(setf
  linkgram:*lisp-disjuncts* nil)` before the dictionary opens gives the
  building back to C.
- **L-1.4: sentences split into words in Lisp.** `src/tokenize.lisp`
  translates the word splitting of C's `tokenize.c`: `separate_sentence`
  (the sentence cut at white space) and `separate_word` with what it calls:
  punctuation off the left and the right of a word, units off a number
  ("12ft" -> "12" "ft"), punctuation in its middle, contractions and
  suffixes ("didn't" -> "did" "n't"), the lower-case version of a
  capitalized word where a sentence starts, and the dictionary's patterns
  for words it lacks. Each split is an alternative in the Wordgraph. At L-1.4, its
  construction and flattening were C's; L-1.5 below moves those decisions
  into Lisp. The character classes are the C library's, in the dictionary's
  locale, as in C. A sentence that is not valid UTF-8 is left to C, and
  the spelling guesses are left out, as in linkgram's C build (no Hunspell
  or Aspell). `tests/token-test.lisp` splits 7,916 sentences (Link
  Grammar's English test corpora and twenty more) both ways and compares
  the whole Wordgraph and the words the parser gets: all the same; on the
  134,390 sentences, the same, and the same verdicts. `(setf
  linkgram:*lisp-tokenizer* nil)` before the dictionary opens gives the
  splitting back to C.
- **L-1.5: the tokenizer completed in Lisp (plan stage 2).**
  `src/wordgraph.lisp` creates the graph's sentence words and alternative
  paths, reconnects unsplit words, computes their hierarchy, and lines
  the paths up into the parser's word slots. Shorter paths get optional
  slots, in the same order as C's `flatten_wordgraph` and its helpers.
  `src/lookup-exprs.lisp` selects each alternative's dictionary rules,
  regex guess or `<UNKNOWN-WORD>` entry, copies its expression tree with
  dialect costs, and adds the optional `ZZZ+` rules needed around quotes.
  At L-1.5, graph/slot/expression storage used C objects. L-2.14j now owns
  their canonical values in Lisp and supplies explicit C parser views.
  Temporary construction helpers still allocate/read/write C buffers.
  The tokenization algorithms are Lisp's.
  Pruning, counting, linkage extraction and post-processing remain C's.
  The original algorithms remain the oracle, selected by setting
  `*lisp-tokenizer*` to `nil` before opening the dictionary. The new parts
  can also be tested independently with `*lisp-wordgraph*`,
  `*lisp-flatten*` and `*lisp-lookup*` (all default to `t`).
  `tests/token-test.lisp` compares all 7,916 corpus sentences in five
  configurations: L-1.4's C-backed graph stages, each new Lisp module
  separately, and all three together. It compares every graph field,
  hierarchy, parser slot and alternative, plus a 64-bit digest of each
  rule's ordered expression tree, connectors, costs and meaningful tags.
  The digest excludes workspace assigned by later stages (`pos` and
  `farthest_word`) and unused tag bits that C leaves unspecified here.
  All 39,580 comparisons agree. A deliberately changed rule cost is
  detected even when entry names stay the same. Boundary cases cover
  empty input, nested punctuation, unequal paths at the sentence end and
  UTF-8. Invalid byte input uses C for the whole tokenizer, not a mixture
  of the two. An injected Lisp error fails the sentence without retrying
  C on a partly built graph. The 1,340 recorded parsing verdicts also
  agree with the C oracle; these tests do not claim a new run of the
  separate 134,390-sentence benchmark.
- **L-1.6: expression pruning in Lisp.** `src/exprune.lisp` initializes
  each connector's farthest word from its length limit and the parser's
  short-connector options, then alternates left-to-right and right-to-left
  passes. A connector survives only if a compatible connector was found
  in an earlier word within reach. Lisp maintains that table, matches
  encoded connector descriptors (including wildcards and head/dependent
  markers), removes impossible alternatives, and simplifies AND/OR trees
  while preserving operand order and single-float costs. It stops at the
  same fixed point as C. Pruning uses C sentence-pool workspace views;
  L-2.14j keeps their canonical input expression DAGs in Lisp.
  `*lisp-expression-prune*` defaults to `t`; set it to `nil` before opening
  the dictionary to select C's original pruning independently of the
  tokenizer and disjunct builder. Disjunct pruning, linkage counting,
  extraction and post-processing remain C's; plan stage 3 is not yet
  complete. A failed Lisp callback rejects the parse without retrying C
  on a partly modified tree.
  `tests/exprune-test.lisp` compares the exact surviving expression trees,
  connector bounds, entry order, costs and meaningful tags, plus pass and
  deletion counts: all 15,832 comparisons (7,916 sentences in each of two
  distance configurations) agree with C. It also tests 40 synthetic
  tree/distance cases, 253,009 encoded matcher pairs against C, a bound
  mutation that the comparison must detect, complete-linkage counts on the 1,340
  regression sentences, and injected callback failure. Run another corpus
  with `sbcl --script tests/exprune-test.lisp SENTENCES` (one sentence per
  line). The separate 134,390-sentence benchmark has not been rerun here.
- **L-2.7: power pruning in Lisp.** `src/power-prune.lisp` translates
  the alternating disjunct-pruning passes from `parse/prune.c`. It matches
  connectors, tightens their nearest and farthest words, removes impossible
  disjuncts, updates shared connector references, and accounts for optional
  and null-linked words. It also checks proposed links against C's
  mandatory-link table. The passes stop at C's fixed point, in C's order.
  C retains the packed memory and hash-table storage. The separate
  mandatory-link marking and post-processing pruning passes remain in C,
  along with linkage counting, extraction and post-processing.
  `*lisp-power-prune*` defaults to `t`; set it to `nil` before opening the
  dictionary to select the original C power-pruning algorithm.
  Callback errors stop parsing with code -3 after cleanup; there is no
  retry on the partly modified disjuncts.
  `tests/power-prune-test.lisp` compares the exact ordered surviving
  disjuncts, costs, connector bounds, sharing IDs and reference counts,
  together with every pass's changes, deletions, search cost and null-word
  counts. It covers complete, null-word and island configurations, short
  distance limits, optional splits and UTF-8, a changed-bound control, and
  failure after a native mutation. It also compares complete linkage counts
  on the 1,340 regression sentences.
- **L-2.8: pruning completed in Lisp.** `src/pruning.lisp` builds the
  mandatory-link table, marks crossing links, applies the early
  post-processing contains-one rules, and coordinates these stages with
  power pruning. C still owns packed storage and hash tables. Linkage
  counting, extraction and final linkage post-processing remain in C.
  `*lisp-pruning*` defaults to `t`; set it to `nil` before opening the
  dictionary to select C's coordinator and auxiliary pruning algorithms.
  This switch is independent of `*lisp-power-prune*`.
  Comparisons check intermediate marking states, every mandatory-table
  field and per-rule usage counts, as well as the final ordered disjuncts
  and power-pass statistics. Wildcard primitives are checked directly
  against C. Tests also mix C and Lisp stages, detect a deliberately
  changed mandatory-table entry, and inject failures after each new stage.
  Errors stop parsing with code -3 and cleanup, without retrying C.
- **L-2.9: linkage counting in Lisp.** `src/count.lisp` translates the
  recursive counting algorithm from `parse/count.c`. It splits a word
  interval at each possible middle word, counts the left and right parts,
  and combines their counts. It handles optional and null-linked words,
  islands, multi-connectors and the same 2,147,483,647 count limit as C.
  Repeated subproblems use C's memo tables. Lisp makes the word-skipping
  and zero-count cache decisions; C stores the cached lists, supplies the
  fast matcher and checks resource exhaustion. Connector fields are cached
  in Lisp only for the lifetime of one counting invocation.
  `*lisp-count*` defaults to `t`; set it to `nil` before opening the
  dictionary to select the retained C counter independently of pruning.
  The vendored C build disables the pseudocount shortcut; Lisp uses the
  same configuration. Linkage extraction and final post-processing remain
  in C and consume the counts produced by Lisp.
  `tests/count-test.lisp` compares every memoized count, not just the
  sentence's total, in complete, null-word and island configurations. It
  also compares final linkage counts, trees, relations and diagnostics,
  checks arithmetic and cache boundaries directly against C, detects an
  altered native memo entry, and tests failure after native table writes.
  Memo dumps are compared byte for byte in fixed-size file blocks. Very
  expensive sentences use an identical 50,000-call work bound in C and Lisp;
  the test reports these as bounded comparisons of the work completed.
  Set `LINKGRAM_COUNT_WORK_LIMIT=0` to remove this test-only bound.
  The 1,340 final-linkage regression sentences run without this bound.
  A callback error returns code -3 after cleanup, without C or partial retry.
- **L-2.10: fast matching in Lisp.** `src/fast-match.lisp` builds the
  candidate tables and selects matching disjuncts during both counting and
  extraction. Lisp sizes the tables, probes uppercase-connector buckets,
  orders candidates by distance, matches connector subscripts and checks
  that Wordgraph origins belong to compatible alternatives. It preserves
  C's candidate order, match flags and cached right-list indices.
  C retains the pooled nodes, table memory, cached lists and list stack.
  `*lisp-fast-match*` defaults to `t`; set it to `nil` before opening the
  dictionary to select the C table builder and matcher. Matcher-local Lisp
  caches are released whenever the native matcher is freed.
  `tests/fast-match-test.lisp` compares table sizes, buckets and complete
  candidate order against C. For every verified query it saves the starting
  flags, runs C, restores those flags, runs Lisp and compares the complete
  returned list plus every disjunct's match flags and cached right index.
  The 1,340 regression sentences run in complete, null-word and island
  configurations, comparing raw counts, accepted counts, words, trees and
  relations. Tests cover all four cache combinations, nested and merged
  Wordgraph origins, independent C/Lisp construction and lookup, deliberate
  table and flag mutations, and failures during construction, counting and
  extraction. Errors return code -3 after cleanup, without a C or partial
  retry. Linkage extraction and final post-processing still run in C.
- **L-2.11: linkage extraction in Lisp.** `src/extract-links.lisp` builds
  the shared forest of parse choices from the counted intervals, checks
  overflow, selects numbered linkages or seeded samples, and writes their
  ordered links and chosen disjuncts. It also marks used disjuncts for
  generation. Choice order and the portable 32-bit random generator agree
  with C, including repeatable samples and advancing random state.
  C retains the hash tables, pooled forest nodes and linkage arrays.
  `*lisp-extraction*` defaults to `t`; set it to `nil` before opening the
  dictionary to select C's forest construction and linkage extraction.
  Extractor-local Lisp caches are released when the native extractor is
  freed. Errors return code -3 after cleanup, without a C or partial retry.
  `tests/extract-links-test.lisp` compares every forest node and ordered
  choice against C, then every raw linkage's endpoints, connector pointers,
  chosen disjuncts and random state before morphology or post-processing.
  It also compares complete, null-word and island parses, mixes C and Lisp
  forest builders and selectors, and tests three linkage limits and seeds.
  Small forests test overflow at and above the boundary, cumulative linkage
  indices and disjunct marking. Tests detect changed forest counts and raw
  endpoints, and inject failures after native writes, including nested
  construction and later linkage extraction. Final post-processing,
  ranking and constituent-tree construction remain in C.
- **L-2.12: final post-processing in Lisp.** `src/post-process.lisp` builds
  domains and their forest, applies contains-one, contains-none, cycle and
  bounded rules, selects relevant rules for two-pass processing, and assigns
  domain names. Lisp also computes linkage scores, compares and ranks
  linkages, and decides which duplicates to remove. `*lisp-post-process*`
  defaults to `t`; set it to `nil` before opening the dictionary to use C.
  The unchanged knowledge files are still read by C. C retains physical
  storage, memory management and `qsort`; Lisp supplies its comparisons.
  This preserves the platform's ordering of equal-sized domains, including
  the original C comparator's asymmetric address tie-break. Verification
  compares domains, their ordered links and children, parents, visited
  words, rule decisions and messages, relevant rules, rule-use counters,
  scores, comparator decisions and linkage ordering with C.
  Per-sentence Lisp state is released with its native postprocessor.
  Callback failures stop parsing with code -3; constituent-tree failures
  raise an error after cleanup. Constituent-tree algorithms and native
  Lisp storage remain for later steps. Dictionary `data/en` is unchanged.
- **L-2.13: constituent trees in Lisp.** `src/constituents.lisp` turns
  domains into phrases, generates complements, adjusts subordinate clauses
  and punctuation, repairs nesting, merges phrase records and adds the
  sentence boundary. Lisp builds the nodes, assigns word spans and prints
  all three formats: indented Treebank, flat brackets and single-line
  Treebank. Phrase records and tree nodes are Lisp objects. C owns only
  the result string required by the existing public API and its caller.
  `*lisp-constituents*` defaults to `t`; set it to `nil` before opening the
  dictionary to select C. The original C algorithms remain the oracle.
  Verification checks ordered intermediate word types and phrase records,
  including bounds, labels, start links, domain types, canonical indices
  and validity flags. Node spans and final output bytes are compared too.
  The original assignment order, byte-based indentation, bracket/parenthesis
  escaping and 1,023-byte word limit are preserved. Callback errors free
  checkpoints, domains and any allocated output before returning no tree.
  Native storage is progressing through the L-2.14 checkpoints above;
  remaining C support/readers are still being replaced. The format of
  `data/en` is unchanged.
- **Stage 4: RASP's output form, for Chezweb.** `make` also saves
  `build/linkgram-rasp`, an SBCL program (no SBCL needed to run it): it
  reads sentences from standard input, one a line, and writes each as
  RASP's `rasp.sh -o gt` writes its own (`src/rasp-format.lisp`): the words,
  the number of complete linkages (0: rejected), the constituent tree with
  leaves `WORD:N_TAG` (TAG Link Grammar's subscript: `v-d`, `n`; `x` for a
  word without one; `null` for a word a rejected sentence leaves out), and
  the links as relations, named as RASP names them where one matches
  (`S` ncsubj, `O` dobj, `D` det, `A` ncmod ...). A rejected sentence gets
  the tree of its best partial linkage, as RASP gives the parts it found.
- **Stage 5: Chezweb.** In Chezweb (chezmoi), `M-x toggle-linkgrammar`
  finds this folder (`~/.chezemax/linkgram-folder`, `~/linkgram` or
  `~/csand/c2s-cover/linkgram`) and runs `build/linkgram-rasp` for
  `C-x g` and `C-x r`; `M-x toggle-rasp` goes back to RASP.
- **Regular expressions, in Lisp.** Link Grammar guesses the class of a word its
  dictionary lacks with the patterns of `data/en/4.0.regex`, which C matches
  with PCRE2. Here CL-PPCRE 2.1.2 (Edmund Weitz, BSD licence) does, vendored
  in `vendor/cl-ppcre` (byte for byte the release; see its `VENDORED.md`)
  and loaded by `src/load-ppcre.lisp` without ASDF or Quicklisp.
  `src/regex-file.lisp` reads the patterns as C's `read-regex.c` does;
  CL-PPCRE has no POSIX classes (`[[:alnum:]]`, `[[:punct:]]`), so they
  become properties defined as PCRE2 defines them with Unicode on.

## Dictionary compatibility

Keeping the same `data/en` usable without conversion is a requirement of
this port, including the final native Lisp storage step. That step changes
how objects are held in memory; it does not change the dictionary files.
The compatibility target is the vendored Link Grammar 5.13.2 format:
`4.0.dict`, its word lists and includes, `4.0.affix`, `4.0.regex`, dialect
files and post-processing rules. The Lisp dictionary reader already reads
this format and is tested against C on the same files.

Our `data/en` contains added English rules, described below. To compare
verdicts with an original Link Grammar installation, give both parsers the
same dictionary files and parser settings.

## The English dictionary

`data/en` is Link Grammar 5.13.2's, with rules added in `4.0.dict` and
`4.0.affix` (the originals are in `data/en/bkp/`; each change has a comment
in the file) for sentences Chezweb's `C-x l` recorded in
`~/.chezemax/lnkgram-correct.scm`, correct but rejected:

- curly quotes (“ ” ‘ ’ « ») may stand next to any word, as straight
  quotes already could: `there is no “intelligence principle.”`;
- `*` around words (Markdown's emphasis) is split off and may stand next
  to any word: `a simple *deus ex machina* does not imply`; and *deus ex
  machina* joins *tour de force* and the other foreign idioms;
- a numbered citation after a name: `Warren McCulloch [2] made famous`;
- LaTeX's citations: `the original parser \cite{briscoe2002}` (L-2.17e);
- `O(n)`, `a C distribution`, `however clever the scientists`, and
  `tumor–immune` (L-2.17f);
- a relative clause in the first of two joined nouns: `the man who came
  and the woman left`, `a tool that works, and a book`.

The same 134,390 BLiMP sentences give the same verdicts as before: no
wrong sentence of BLiMP is let in. Of 8,306 other sentences (Link Grammar's
corpora and papers), 30 more are accepted. `build/linkgram-rasp` also
samples 10,000 linkages, not 100 (`linkgram:*linkage-limit*`): a long
sentence can have billions, and a sample of 100 may hold no valid one.
McCulloch's question (`What is a number, that a man may know it ...`) is
accepted only with that larger sample.

The rhetorical question `What is intelligence that it may use a symbol?`
needs a complete clause after `that`, rather than a relative clause with
an argument missing. The dictionary now links interrogative `what` to
`is` with `Srtw`, and that copula to the complete `that` clause with `CRT`.
These dedicated connectors also accept the coordinated question and the
full sentence with Warren McCulloch's citation recorded by Chezweb. They
do not give ordinary verbs a new clause-taking alternative.
`tests/rhetorical-that.lisp` checks 15 positive and negative cases through
both the C and Lisp dictionary/tokenizer/disjunct paths, including six
BLiMP errors that an unrestricted `MVs-` rule would admit. It runs in
`make check`; all 1,340 recorded BLiMP verdicts remain unchanged. The
larger 134,390-sentence benchmark above was not rerun for this addition.

## Rule tests and Chezweb diagnostics (L-2.6)

`make check-rules` runs named rule specifications in `rules/*.lisp`, both
with and without each dictionary extension. `:accept` examples must work
in both configurations; `:requires-rule` examples must work only with the
rule; `:reject` examples must fail in both. Timeouts and parser errors are
test failures. The first specification covers the rhetorical `that` rule:
15 examples in each configuration, 30 checks. Dictionaries are copied to
a temporary folder; the working dictionary is never modified. See
[rules/README.md](rules/README.md) for the format and commands.

L-2.6 also sends structured diagnostics to Chezweb's `C-x r`: timeouts
and parser failures are inconclusive, dictionary fallback/regex candidates
are listed, and words omitted by the best partial parse are shown.
Diagnostic lines start with a hyphen. A foldable connector-link section shows the
selected linkage. The existing RASP-compatible tree and relations remain.
The updated Chezweb scripts and matching browser bundle are required for
this display; an older Chezweb does not have the new display features.

## Version

`VERSION` holds linkgram's version. The right-hand number records C-to-Lisp
translation progress: 1 regular expressions, 2 dictionary reading, 3 disjunct
building, 4 word splitting, 5 the complete tokenizer, 6 expression pruning,
7 power pruning, 8 the remaining pruning stages and their coordination,
9 linkage counting, 10 fast matching, 11 linkage extraction, 12 final post-processing, and 13 constituent trees. The left-hand number advances for other parser
improvements.
**L-2.14a** moves parser workspaces into native Lisp storage. Letter suffixes
identify tested checkpoints; the completed milestone will be **L-2.14**.
`build/linkgram-rasp --version` prints the version; Chezweb shows it when
`M-x toggle-linkgrammar` turns the checker on.

## Whole parses against C (`make check-oracle`)

The module tests compare one stage at a time with C. `make check-oracle`
compares the end: `build/lg-oracle` (`tests/c/lg-oracle.c`, the C library
alone, no Lisp installed) and linkgram with every Lisp module on parse the
same sentences, and `tests/oracle-test.lisp` compares, sentence by sentence,
the linkage counts of the parse with no word left out and, when it has no
valid linkage, of the parse that leaves words out; for the first three
linkages, their costs, violation, words, links and constituent tree.
`tests/judge-sentences.txt` by default (1,340 BLiMP sentences);
`make check-oracle ORACLE_SENTENCES=tests/token-sentences.txt` for the
7,916 corpus sentences (slow: hours, for the long ones). It is not part of
`make check`.

On 6 December 2026 (audit of L-2.14n): the 1,340 BLiMP sentences, all the
same as C. The 7,916 corpus sentences were compared with an unmodified
Link Grammar 5.13.2 build (linkgram's own C, with no Lisp installed, gave
the same records as that build): see "Audit" below.

Sentences where either side ran out of time are counted apart, not as
differences, since the two do not take the same time. On the corpus, with a
60-second limit, linkgram ran out of time on 20 sentences that C parsed: C
took between 3.5 and 28 seconds on most of them, so linkgram is the slower
by more than the limit allows. Twice C itself ran past its limit (72
seconds, and about ten minutes on "She thought again what a point of
defence the tower was, ..."): C checks the limit only in some stages,
linkgram in every one.

## Audit (6 December 2026): L-2.14o

Whole parses against an unmodified Link Grammar 5.13.2 (C), same
`data/en`, 60-second limit, on the corpus sentences of
`tests/token-sentences.txt`: 6,323 of the 7,916 compared, 6,303 the same
in every field, 20 run out of time in linkgram only (above), none
different. The other 1,593, the corpus's longest sentences, were not
finished: in linkgram they take hours. The 1,340 BLiMP sentences: all the
same. `make check` passes.

Typed representation, first step (7 December 2026; `AGENTS.md`, "Data
representation"). Measured CPU time, best of three, dictionary open:

```
((sentences            c       before   after    ratio-before ratio-after)
 ("1,340 BLiMP, short" "1.97s" "14.45s" "11.26s" 7.3          5.7)
 ("60 corpus, long"    "0.93s" "7.65s"  "5.15s"  8.2          5.5))
```

- Power pruning works on the native records themselves: each connector
  (`kd-c`) keeps its pruning record (`dp-con`, typed slots) for the
  callback, and the record its connector; the passes walk the disjuncts
  (`kd-d`) and the bucket lists directly (`dp-pass-native`), with no C
  address looked up and no list built per query. With C storage
  (`*lisp-storage*` NIL) the earlier path is kept. Power pruning went from
  38% of the time on long sentences to 18%.
- `kd-c` slots are typed (its fields an `(simple-array (signed-byte 32) (8))`
  filled in place); `kd-d`, `kd-c`, `kd-block` and `kd-prune` are defined in
  `src/prune-access.lisp`, before their first users.
- The regex callback writes C's match offsets with `signed-sap-ref-32`: its
  `(* int)` alien was written through SBCL's interpreter (80% of the
  callback's time).
- The tokenizer reads each affix class from C once a sentence
  (`*afclasses*`), not once a word.

What still costs most, measured on the long sentences: importing C's
disjuncts into Lisp and publishing them back (`kd-capture`, `kd-publish`,
about 18%); the disjunct builder reading C's expression views one field
at a time (12%); counting and fast matching, still on C pointers and an
address table (`ct-con`); copying tokens and expressions between C and
Lisp. These are the next steps, with the rest of the port.

Bugs found and fixed:

- Reading uninitialized memory when the dictionary opens.
  `read_dialect()` sets only the index of the dialect's section 0, never its
  name, and `td-import-metadata` read that name (`lg_md_dialect_name`):
  a memory fault or not, depending on what `realloc` left there (Linux
  crashed in `tests/dict-test.lisp`; the Mac happened not to).
  `lg_md_dialect_name` now gives NULL for section 0, which has no name.
- A failed token view parsed anyway. `lg_nt_refresh` sets the sentence's
  tokenizer error and length in C, outside the Lisp parse controller; the
  next `sentence_parse` republished the Lisp owner's stale copies, erased
  the error and parsed a NULL slot (a memory fault in `lg_lx_slot`, then in
  `free_words`). `lg_nt_refresh` now tells the owner
  (`lg_so_sentence_changed`, fields 0 and 10).
- Collection checks in the tests failed on x86-64: SBCL scans the C stack
  conservatively there, and a stale stack slot kept retired objects alive
  (`sb-ext:search-roots` finds no root; they are collected once the stack
  is cleared). `scrub-control-stack` alone clears only below the current
  frame; `collect-retired-objects` (`src/storage.lisp`) overwrites that
  area first, and every collection check uses it.

Warnings: `make` with SBCL 2.2.9 and 2.6.11 gives none from linkgram (no
undefined function; `pd-rule` and `pr-knowledge` are now defined in
`src/rule-access.lisp`, before `src/pruning.lisp` inlines their
accessors). CL-PPCRE is compiled in one compilation unit, so
`parse-tree-synonym`, defined after its first use, is no longer reported
undefined; its six remaining style warnings (`&optional` with `&key` in
its own API) are CL-PPCRE's, left as vendored. Every function the sources
declare ahead (`declaim ftype function`) is defined once loading ends.

Speed: the 1,340 BLiMP sentences (verdicts only, dictionary already open)
took 2.7 s in C and 33 s in linkgram L-2.14n. SBCL's statistical profiler
(sb-sprof) found 23% of the time in post-processing's link-set tests:
`pr-in-set` tried every member of a set and built a key string for each
one on every call, where C hashes the set by key; and the connector-name
matcher `pp-match-p` read untyped strings. L-2.14o indexes each set by key
(`pr-set-key-index`, rebuilt when the member list is replaced) and declares
the matcher's types (inlined `pp-char`, `pp-upper-p`, `pp-lower-p`). Power
pruning's field access (`kd-access`) no longer makes a list per call, and
looks up its record only when the operation reads it. Now: 12 s, the same
verdicts, about 4.5 times C's time.

The rest is spread thin, no function above 7%: hash tables keyed by C
addresses, each sentence's tokens and expressions copied from C into Lisp
and back as C views (about 18%), power pruning reading and writing C
records through `kd-access` (about 19%). Type declarations do not remove
these; the double storage that L-2.14 still keeps does, when the C views
go. Larger hash tables were tried and gave nothing. On the corpus's long
sentences linkgram is slower still, and Chezweb's `build/linkgram-rasp`
stops a sentence after 30 seconds: some that C judges in a few seconds
come back as timeouts (inconclusive).

## Tests (`make check`)

- `tests/lisp-result-test.lisp`: `parse` reading the linkage's record,
  against C's linkage API; complete and partial parses; a failed tree.

- `tests/parse-views-test.lisp`: no C copies of the block for parsing in
  ordinary parses; C's linkage readers, the copies made on demand, against
  C's loop; a failure to make them.

- `tests/condesc-test.lisp`: every connector descriptor field against C's
  `condesc_setup()`, in three dictionaries; matches; parses; a failed
  setup.

- `tests/parse-queries-test.lisp`: parses, bounded counts and verified
  post-processing with the parse's questions answered in Lisp and asked of
  C; failures in the post-processing called directly.

- `tests/word-copies-test.lisp`: no C copies of the words in ordinary
  parses; splits, parses and C's readers the same with the copies made at
  once; C's parse loop and matcher; a failed copy.

- `tests/token-records-test.lisp`: splits, dumps and parses with the
  tokenizer's words as Lisp records and as C's Gwords; no C word before
  the import; the cases left to C; a failure in each phase.

- `tests/linkage-contents-test.lisp`: no C copies of a linkage's contents
  in ordinary parses; results and C's linkage readers the same with the
  copies made at once; a failed copy.

- `tests/sentence-expressions-test.lisp`: parses, token dumps and pruned
  expression dumps with the sentence's expressions in Lisp and in C; C
  copies made on demand; failed copies and prunes.

- `tests/word-index-test.lisp`: every dictionary lookup kind against C's
  word tree, node by node; C's lookups through the Lisp index; parses with
  the index and with C's tree; failed reads and lookups.

- `tests/storage-test.lisp`: native object ownership, zero C workspace
  records in ordinary Lisp runs, weak-reference collection, moving GC
  during callbacks, mixed C/Lisp consumers and error cleanup.

- `tests/constituents-test.lisp`: 4,020 corpus parses, comparing up to three
  linkages per sentence in all three tree formats, ordered intermediate
  phrases and node spans against C. Boundary examples cover relative
  clauses, questions, openers, possessives, conjunctions, punctuation,
  UTF-8 and long words. Tests also exercise sampled linkages, C/Lisp
  post-processors, corrupted phrase metadata/spans/output and errors after
  every stage, including native output allocation. Run another corpus with
  `sbcl --script tests/constituents-test.lisp SENTENCES`.
- `tests/post-process-test.lisp`: exact C/Lisp domain and rule checks plus
  8,040 paired full parses: 1,340 sentences, complete/null-word/island
  configurations and forced one-pass/two-pass processing. Compares all
  retained linkages, scores, violations, ordering and the best tree.
  Small graph fixtures cover all four domain searches and rule families;
  mutation and error controls check detection and cleanup. Run another
  corpus with `sbcl --script tests/post-process-test.lisp SENTENCES`.
- `tests/extract-links-test.lisp`: exact C/Lisp forests and raw linkages
  during 4,020 paired parse comparisons; chosen disjuncts, random state,
  10,000 RNG comparisons, small overflow/index fixtures, mixed backends,
  mutation detection and error cleanup. Run another corpus with
  `sbcl --script tests/extract-links-test.lisp SENTENCES`.
- `tests/fast-match-test.lisp`: exact table and candidate-list comparisons
  in 4,020 C/Lisp parse comparisons (1,340 sentences in three configurations), with
  raw and accepted counts, trees and relations checked against C; cache
  modes, nested origins, mutations, error cleanup and released Lisp state.
  Run another corpus with
  `sbcl --script tests/fast-match-test.lisp SENTENCES`.
- `tests/count-test.lisp`: exact C/Lisp memo-table comparisons on 7,916
  sentences in three configurations; 1,340 final linkage counts; overflow,
  multi-connectors, cache boundaries, native mutation detection and failure
  cleanup. Run another corpus with
  `sbcl --script tests/count-test.lisp SENTENCES`.
- `tests/pruning-test.lisp`: 304,470 wildcard comparisons against C, mixed
  C/Lisp stages, 1,072 connector-intersection comparisons, mandatory-table
  mutation detection and failure cleanup.
- `tests/power-prune-test.lisp`: C/Lisp pruning state and per-pass statistics
  across 7,916 corpus sentences in three configurations; distance and UTF-8
  cases, native-bound mutation detection, 1,340 complete-linkage counts,
  and safe callback-failure cleanup. Run another corpus with
  `sbcl --script tests/power-prune-test.lisp SENTENCES`.
- `tests/exprune-test.lisp`: exact pruned trees and connector bounds
  against C for 7,916 sentences with two distance configurations; synthetic
  AND/OR trees, matcher pairs, mutation and error controls, and complete
  linkage counts on 1,340 regression sentences.
- `tests/token-test.lisp`: five independent C/Lisp configurations over
  7,916 sentences, comparing graph metadata, hierarchy, word slots and
  semantic expression digests; boundary cases, malformed UTF-8,
  a rule-cost mutation and injected callback failure. Run another corpus
  with `sbcl --script tests/token-test.lisp SENTENCES` (one sentence a line).
- `tests/disjunct-test.lisp`: the disjuncts of the dictionary's
  expressions, built by C and by Lisp, written out and compared (each in a
  process of its own, `tests/disjunct-one.lisp`; `FULL=1` for every
  expression).
- `tests/dict-test.lisp`: the dictionary read by Lisp against the one C
  reads, written out whole and compared, for `data/en` and the 35 cases
  of `tests/dict-cases.txt` (each opened in a process of its own,
  `tests/dict-one.lisp`, since Link Grammar remembers where it found the
  first dictionary of a process).

- `tests/rasp-format.sh`: three sentences through `build/linkgram-rasp`:
  RASP's form, two accepted, the subject found; and a sentence of words
  the patterns guess, whose leaves keep the form WORD:N_TAG.

- `tests/judge-test.lisp`: 1,340 BLiMP sentences (CC BY 4.0) parsed through
  SBCL, with the patterns in Lisp, against the verdicts Link Grammar's C
  recorded (`tests/judge-expected.txt`, from `tests/c/lg-judge.c`): no
  difference; and Lisp did match the patterns (about 255,000 times).
- CL-PPCRE's own suite (`vendor/cl-ppcre/test`, about 1,600 cases).
- `tests/regex-vs-pcre2.lisp`: the 60 patterns against 31,698 words (from
  BLiMP, DepBank, Link Grammar's test corpora and two papers), compared
  with PCRE2's answers recorded in `tests/regex-expected.txt`. On
  30 November 2026: no disagreement in 1,901,880 matches.

## Plan

Next, the C parts move to Lisp one
by one, each agreeing exactly with the C program before the next starts:

1. the dictionary: `4.0.dict` and its word lists read (done: L-1.2), and
   every word's rules expanded into the same lists of connectors
   (disjuncts) as C (done: L-1.3);
2. the tokenizer: the same words, splits and guesses for unknown words
   (done: L-1.5, including the Wordgraph, flattening and rule lookup);
3. pruning and counting: expression pruning done in L-1.6 and power pruning
   in L-2.7; mandatory-link marking, early post-processing pruning and
   coordination done in L-2.8; linkage counting done in L-2.9. The same
   linkage counts are preserved. Fast matching moved in L-2.10;
4. linkage extraction done in L-2.11; final post-processing done in L-2.12,
   preserving the same linkages and verdicts;
5. constituent trees and all three printers done in L-2.13; RASP's format
   remains the output consumed by Chezweb. Native storage and support
   readers still to move.

The comparisons use BLiMP's 134,000 sentences, Link Grammar's own test
corpora and real texts.
