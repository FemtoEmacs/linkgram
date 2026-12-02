# linkgram: Link Grammar in Common Lisp

A translation, in progress, of Link Grammar 5.13.2
(https://github.com/opencog/link-grammar; Daniel Sleator, Davy Temperley,
John Lafferty, Linas Vepstas and others) from C to SBCL, as sbcl-rasp did
for RASP. Like Link Grammar, it is under the GNU Lesser General Public
License, version 2.1 (`COPYING`). To use it with Chezweb, download a package
from [Releases](https://github.com/FemtoEmacs/linkgram/releases/latest).
To build from source, install SBCL, a C compiler and make:

    make                     compile what is needed (the C library, CL-PPCRE)
    make check               run the tests
    make dist                build/dist/linkgram: what Chezweb needs, nothing else
    make install-chezemax    copy it to ~/.chezemax/linkgram (see "Stage 5: Chezweb")

## Install for Chezweb

Download a ready-to-run package from [Releases](https://github.com/FemtoEmacs/linkgram/releases/latest).
Unpack it into your home folder to create `~/linkgram`, then use
`M-x toggle-linkgrammar` in Chezweb. Keep the whole folder.
See [installation and use](INSTALL.md) for Windows, Linux and the checking keys.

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
  The graph, word slots and expression nodes still occupy C-owned memory
  for the remaining C parser; small C helpers allocate objects and
  read/write their fields. The tokenization algorithms are Lisp's.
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
  same fixed point as C. The trees remain in C-owned sentence pools.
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
  runs `build/linkgram-rasp` for `C-x g` and `C-x r`; `M-x toggle-rasp`
  goes back to RASP. It looks for it in the folder named in
  `~/.chezemax/linkgram-folder` (a file of one line), then in
  `~/.chezemax/linkgram`, `~/linkgram` and `~/csand/c2s-cover/linkgram`.
  `build/linkgram-rasp` finds its library and `data/` beside itself, so it
  needs only `make dist`'s folder, not the whole project: `linkgram/build/`
  (the program and the library; on Windows, `linkgram-rasp.exe` and the
  MSYS2 DLLs they load) and `linkgram/data/en/`. A release is that folder,
  `.tar.gz` for Linux and `.zip` for Windows, unpacked into `~/.chezemax`
  (on Windows, `C:\Users\NAME\.chezemax`); `make install-chezemax` copies
  it there from a build.
- **Regular expressions, in Lisp.** Link Grammar guesses the class of a word its
  dictionary lacks with the patterns of `data/en/4.0.regex`, which C matches
  with PCRE2. Here CL-PPCRE 2.1.2 (Edmund Weitz, BSD licence) does, vendored
  in `vendor/cl-ppcre` (byte for byte the release; see its `VENDORED.md`)
  and loaded by `src/load-ppcre.lisp` without ASDF or Quicklisp.
  `src/regex-file.lisp` reads the patterns as C's `read-regex.c` does;
  CL-PPCRE has no POSIX classes (`[[:alnum:]]`, `[[:punct:]]`), so they
  become properties defined as PCRE2 defines them with Unicode on.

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
building, 4 word splitting, 5 the complete tokenizer, and 6 expression
pruning. The left-hand number advances for other parser improvements.
**L-2.6** adds diagnostics and rule tests at translation milestone 6. A
future translation step advances the right-hand number to L-2.7.
`build/linkgram-rasp --version` prints the version; Chezweb shows it when
`M-x toggle-linkgrammar` turns the checker on.

Releases follow `VERSION`. A push to `main` whose `VERSION` has no release
yet, once the tests pass, makes the tag `v` + `VERSION` (`vL-2.6`) and the
release "linkgram L-2.6": `linkgram-linux-x86_64.tar.gz`,
`linkgram-windows-x86_64.zip` (each `make dist`'s folder, run unpacked
during the build), the source and `SHA256SUMS`, with the text of
`.github/release-notes.md`. To release, change `VERSION` (and this
section) and push; tags are not made by hand.

## Tests (`make check`)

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
3. pruning and counting: expression pruning done in L-1.6; disjunct
   pruning and linkage counting still to move; the same linkage counts
   must be preserved;
4. linkage extraction and post-processing: the same linkages and verdicts;
5. output: a verdict, a constituent tree, and RASP's format, for Chezweb.

The comparisons use BLiMP's 134,000 sentences, Link Grammar's own test
corpora and real texts.
