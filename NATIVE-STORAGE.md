# L-2.14: native Lisp storage

This milestone is in progress. VERSION is L-2.14w: L-2.14o (L-2.14n, sentence/
options ownership and top-level control, with the fixes of the 6 December
2026 audit), the disjuncts built and packed in Lisp (L-2.14p,
`src/native-disjuncts.lisp`), and the parser using them: C makes room for
the block and no longer builds it (L-2.14q), and the block for parsing
packed in Lisp from the pruned records (L-2.14r), matched, counted and
made into the parse forest on the native records (L-2.14s,
`src/native-parse.lisp`), and linkages made in Lisp from those records
(L-2.14t, `src/native-linkage.lisp`), with their displayed words
(L-2.14u), and pruning on the native records, with no C copies of the
block for pruning unless a C reader asks (L-2.14v, `src/native-prune.lisp`),
and the parse loop in Lisp (L-2.14w, `src/parse-loop.lisp`).
Subsequent checkpoints use L-2.14r, L-2.14s, and so on.
Settle at L-2.14 when the whole storage migration is complete. Test
reports should state the exact checkpoint printed by
`build/linkgram-rasp --version`.

## Implemented storage passes

- Counting memo entries are `native-count-entry` objects indexed by a
  Lisp hash table. Word-skip vectors and cached disjunct/count lists are
  Lisp vectors and structures.
- Matcher buckets contain Lisp nodes. Its candidate stack is a Lisp
  adjustable vector; popped cells are cleared.
- Parse sets and choices are Lisp structures. Choices preserve their
  prepended order, counts, index selection and seeded sampling.
- Post-processing graph adjacency lists, ignored links, visited vectors,
  domains, member lists and the parent/child forest remain Lisp objects.
  The Lisp constituent builder and domain-name builder read them directly.
  C graph/domain arrays and list nodes are created only for a C consumer
  or oracle comparison. Clearing linkage data releases the Lisp result;
  sentence destruction releases its rule context.
- Sentence-wide seen link names and active-rule selectors are Lisp hash
  tables. The two selected-rule lists are Lisp lists, preserving dictionary
  order. They survive individual linkage cleanup and are collected with
  their sentence context. Normal parsing allocates no C link-set tables,
  link-set nodes or selected-rule arrays. The C oracle receives fresh
  compatibility views before cloning its starting state and after Lisp
  computes the result. Mutating any of the three collections is detected.
- Linkage domain-name lists are Lisp vectors, lists and owned strings,
  independent of the temporary domain graph. Their registry uses stable
  integer IDs carried by the linkage, preserving ownership when C moves
  linkage records. C output readers request string-array views lazily;
  the oracle receives a fresh view of the authoritative names. Freeing
  linkage names removes the registry entry and releases the C view.
- Pruning completion, global/local rule-firing counts and the current
  rejection message belong to the Lisp sentence context. Result cleanup
  leaves them intact. C scalar readers query the native fields through a
  callback; the C controller and oracle receive explicit field copies.
  Ordinary native runs leave the C scalar mirrors unused. Attaching a
  rejection message to a C linkage interns a separate C string, so it
  survives replacement and collection of the current Lisp message.
- Dictionary-level rule-use totals live in four shared Lisp vectors. C
  and Lisp pruning/post-processing use the same owner. The vectors survive
  sentence destruction and are released with knowledge at dictionary
  close. C counter slots remain unused during ordinary native parsing.
  The independent C post-processing reference seeds temporary C values
  from the native totals and restores the old C slots afterward. Constituent
  verification also restores its counter changes, preventing double counts.
- Knowledge-file labels, token sequences, `@SET` expansion and read cursors
  belong to Lisp. The byte-oriented lexer preserves UTF-8 and the C token
  rules, including quotation marks and comma delimiters. C readers request
  token/group views; ordinary native lexing allocates no C label-list nodes
  or flex scanner. After rule construction, native lexer ownership and
  all its views end immediately. The retained C lexer is the comparison
  oracle. Nonempty self-references are rejected instead of expanding forever.
- Starting-link/domain entries are built directly from native lexer tokens
  and owned by the dictionary knowledge. Their order, duplicates and first-
  match behavior are preserved. The derived set of starting links for
  bounded domains is also native. Sentence contexts share the entry objects;
  C consumers query callbacks and receive owned C string views. Native
  runs allocate neither a C starting array nor a C derived link set.
  Knowledge destruction releases the maps and their strings.
- Ordinary dictionary entries own their word/file strings and expression
  DAGs in Lisp. Canonical import preserves C idiom and word-file expansion;
  then the original expression pool is freed and its entry pointers cleared.
  The retained C tree is an immutable word-matching index. Lookup/dump
  consumers receive C expression views refreshed from the native objects,
  preserving shared macros, costs, tags, connector fields and operand order.
  Views are dictionary-scoped, reused and freed on close; the Lisp registry
  is released at the same boundary. Connector descriptors remain C-owned.
  Generation dictionaries keep their C category/expression storage until
  those additional owners are migrated.
- Canonical tokenizer graphs contain native word objects, strings, byte
  offsets, alternative/parent references and ordered edge/hierarchy vectors.
  Native slots own optional flags, alternatives, originating words and
  expression lists/DAGs. Import follows the existing C/Lisp construction
  algorithms, then frees the original C graph, Word array, X-node pool and
  sentence expression pool. Remaining parser algorithms receive new C
  workspace views. Their disjunct, pruning and post-linkage changes are
  derived state; they do not overwrite the canonical native result.
  Explicit view refresh is allowed before parsing starts. Incomplete views
  reject parsing; rebuilding a valid view clears the failure. Sentence
  destruction releases native graph cycles and both sets of views.
- Affix classes, ordered strings, regex specifications, morphology flags,
  dialect tag names/IDs, definition tables and section maps are native.
  Original C tables are freed at dictionary import. C tokenizer/dialect
  algorithms receive views only at explicit dictionary/sentence boundaries.
  Caches compare case-sensitive text and exact single-float bits. Changes
  invalidate dependent cost tables; failed publication invalidates the old
  cache before writing anything. Partial regex arrays are safely freed
  on retry or close. Compiled regexes and random-morphology workspaces are
  derived C consumers of these views.
- Per-option dialect costs and accepted configuration strings live in
  native records. C setup computes through temporary arrays, which are
  immediately transferred and freed. C/Lisp expression copying reads
  native costs through the same accessor. Independent options keep their
  own vectors; changing an option or closing its dictionary/options releases
  the record. Native configuration changes trigger recomputation.
- Malformed UTF-8 preserves the original raw-byte C storage backend, chosen
  before importing a graph. Generation dictionaries keep their previous C
  storage until their additional owners are migrated.
- Connectors and disjuncts are native objects with shared-tail identity.
  Pruning owns its ordered power-table groups, null-word/minimum-length
  maps and mutable scalar fields in Lisp. Retry snapshots preserve native
  edges and values rather than copying packed C memory. Temporary C
  construction blocks are freed after import; stable C views are generated
  for existing parser readers. Explicit C pruning updates are imported at
  the algorithm boundary. Callback failures reject the parse and release
  partial views; they do not silently switch storage backends.
- Linkage records own link vectors (including spare comparator cells),
  labels, chosen native disjunct references, native word paths, displayed
  strings, status fields, costs and rejection messages. An integer ID travels
  with each C view when records move. Native ranking vectors and duplicate
  markers decide which records remain. Temporary scalar handles passed to
  the platform qsort preserve its original ordering, including ties; it no
  longer sorts the linkage records. C extraction/morphology and display
  helpers are explicit import boundaries, followed by replacement of their
  arrays with views. Paths retain native tokenizer words where available;
  derived morphology/display nodes still use foreign handles until their
  construction helpers are migrated. Explicit C scoring/controller/ranking choices similarly
  import their changes; ordinary Lisp access reads the native records.
- All four rule families (contains-one, contains-none, cycle and bounded)
  and eight named dictionary link sets are built directly from native lexer
  tokens. They are shared dictionary-owned Lisp vectors, structures, lists
  and strings. Native pruning also reads the same criterion sets directly.
  No original C rule arrays, pattern arrays, set hash tables or list nodes
  are allocated during ordinary native parsing. The native set traversal
  recreates C's 32-bit bucket/chain order for the pruning criterion cache.
  Explicit C algorithms and verification export temporary compatibility
  views; legacy readers may retain those views until dictionary close.
  Failed construction/export rejects the operation and frees partial views.
- Sentences own original input bytes (including malformed byte sequences),
  result/status fields and native token/linkage roots in Lisp. C handles
  retain construction views. The split and top-level parse controllers are
  Lisp functions; each foreign construction phase imports its resulting
  metadata at a named boundary. Public sentence counters and linkage-score
  readers access the owners. Repeated parsing releases old linkage views
  before replacing them; destruction releases the sentence registry last.
- Parse options have independent Lisp scalar, feature/configuration-byte
  and resource owners. Defaults are defined in Lisp and compared with C.
  C setter conversions are imported per field; getters read native values.
  This preserves C widths, float bits and feature-buffer truncation while
  removing static debug/test-buffer aliasing between native option objects.
  Separate borrowed getter views preserve independent return values.
- Native resources own deadlines, CPU-time/reset state, cumulative timing,
  memory-limit state and expiry flags. Timeout/reset decisions are Lisp;
  CPU-time and legacy C-space probes plus diagnostic formatting remain C
  interoperability primitives. Legacy memory limits still measure the
  existing C-space counter, not total process RSS or the Lisp heap.
- C random-support calls use the existing Lisp extraction random step.
  Independent retained C arithmetic is always used by the numeric oracle
  and the C verification path. Support callback failures reject parsing
  without retry; option/resource errors remain native state until a valid
  setting clears them. The original C sentence controller is an explicit
  oracle boundary with separate C resource decisions, never a failure fallback.
- C holds context handles and interoperability fields. It never holds an
  address into a movable Lisp object. C callers use callbacks or temporary
  C views. Counting, matching, extraction and native pruning bypass their
  original C workspace allocations. Packed connector/disjunct views remain
  for existing C readers; canonical records and retry snapshots are Lisp-owned.
- Native ownership ends at context destruction. Tests use weak pointers
  and moving collection to verify that objects and forest cycles disappear.

`src/sentence-storage.lisp` owns sentence/options/resource state and the
split/parse controllers; `native-sentence-data.c` supplies C compatibility
handles, phase calls, OS probes and scalar/string views.
`src/pp-rules.lisp` owns dictionary post-processing rules and sets;
`src/rule-access.lisp` defines their shared native set representation.
`src/linkage-storage.lisp` owns linkage records and ranking vectors;
`src/linkage-access.lisp` routes their readers to native data.
`src/disjunct-storage.lisp` owns connectors, disjuncts and pruning data;
`src/prune-access.lisp` routes pruning readers to those objects.
`src/token-data.lisp` owns tokenizer, affix, dialect and option-cost data.
`src/dictionary-storage.lisp` owns dictionary entries and expression DAGs.
`src/storage.lisp` holds counting ownership and the C-view boundary.
`src/count.lisp`, `src/fast-match.lisp` and `src/extract-links.lisp` use the
same algorithms with either storage backend; `src/native-parse.lisp` runs
them on the native records of the block packed for parsing (L-2.14s). `*lisp-storage*` selects the
backend before the dictionary opens. It defaults to `t`.

## Remaining storage work

1. The C word-matching index and lookup statistics, connector descriptors,
   and sentence-generation categories/expressions. Ordinary entry values
   and expression DAGs are now Lisp-owned.
2. Remaining primitive C construction helpers and end-to-end native
   construction. Canonical tokenizer graphs, slots, affix/dialect definitions
   and computed dialect costs are now Lisp-owned.
3. The C copies of the block packed for parsing, which linkages and the
   earlier translations still read; since L-2.14v the block for pruning has
   none unless a C reader (C's pruning, packing or comparisons) asks. Disjuncts are
   built and packed in Lisp (L-2.14p to L-2.14r), and matching, counting
   and the parse forest read the native records (L-2.14s); canonical
   connectors, disjuncts, shared tails, pruning tables/maps and retry
   snapshots are Lisp-owned.
4. The C readers of a linkage's chosen disjuncts and link connectors:
   the public linkage API (`linkage_get_disjunct_str`, link labels,
   disjunct cost and categories), the diagram printer, `score.c`,
   `lisjuncts.c` and C's constituent code; and the linkage helpers C
   still uses for forests on its copies or hidden morphology. Since
   L-2.14t/u extraction, link names, the morphology path, empty-word
   removal and the displayed words are done in Lisp on the native records. Canonical linkage words, links, status/scores, ranking vectors and
   duplicate-removal decisions are now Lisp-owned; existing C output readers
   receive explicit views. Persistent sentence linkage counts are now native;
   the classic C scaffold still produces temporary counts during its phase.
5. The steps of the parse loop (`lg_cp_*`, `parse/parse.c`): since L-2.14w
   the loop itself, null-count attempts and pruning levels are Lisp's
   (`src/parse-loop.lisp`); C still allocates the blocks and contexts. Top-level sentence
   splitting/parsing, options, resource decisions, sampling arithmetic and
   persistent result/status ownership are now Lisp. Keep C as the oracle.

The audit therefore does not justify removing the checkpoint suffix yet:

| Remaining C runtime dependency | Main location |
| --- | --- |
| Dictionary word index, connector descriptors and generation data | `dict-ram/dict-ram.c`, `connectors.c` |
| Construction/packing and derived matching/counting scratch | `disjunct-utils.c`, `prepare/`, parser readers |
| Morphology-path validation and displayed-word construction | `linkage/sane.c`, `linkage/linkage.c` |
| Classic null-count/retry controller | `parse/parse.c:classic_parse` |
| Allocation, clock, C-space and formatting primitives | Compatibility boundary; C oracle retained |

Preserve the current `data/en` file format and rule behavior throughout.
Do not replace these dictionaries with a separate Lisp-only grammar.
Keep C compatibility copies confined to explicit boundaries; a Lisp copy
of a still-authoritative C object does not constitute native ownership.

## Repeat the checks

From `~/linkgram`:

```sh
make
sbcl --dynamic-space-size 4096 --script tests/dictionary-storage-test.lisp
sbcl --dynamic-space-size 4096 --script tests/token-data-test.lisp
sbcl --dynamic-space-size 4096 --script tests/disjunct-storage-test.lisp
sbcl --dynamic-space-size 4096 --script tests/linkage-storage-test.lisp
sbcl --dynamic-space-size 4096 --script tests/sentence-storage-test.lisp
sbcl --dynamic-space-size 4096 --script tests/pp-lexer-test.lisp
sbcl --dynamic-space-size 4096 --script tests/pp-starts-test.lisp
sbcl --dynamic-space-size 4096 --script tests/pp-rules-test.lisp
sbcl --dynamic-space-size 4096 --script tests/storage-test.lisp
sbcl --dynamic-space-size 4096 --script tests/pruning-test.lisp
sbcl --dynamic-space-size 4096 --script tests/power-prune-test.lisp
sbcl --dynamic-space-size 4096 --script tests/count-test.lisp
sbcl --dynamic-space-size 4096 --script tests/fast-match-test.lisp
sbcl --dynamic-space-size 4096 --script tests/extract-links-test.lisp
sbcl --dynamic-space-size 4096 --script tests/post-process-test.lisp
sbcl --dynamic-space-size 4096 --script tests/constituents-test.lisp
make check
```

The counting suite compares every memo entry on 7,916 sentences in three
configurations. Its default deterministic 50,000-call bound applies to
expensive comparison cases; `LINKGRAM_COUNT_WORK_LIMIT=0` removes it.
Final linkage regressions remain unbounded. Matcher and forest tests
compare full intermediate state against C and include mutation controls.
The ownership test requires zero C records for migrated workspaces in
ordinary native runs, then verifies collection and failures after writes
and C-view allocation. Post-processing ownership tests also force moving
collection inside callbacks, require zero C graph/domain capacity, and
inject failures after compatibility views have allocated their nodes or
context collections. They also check native sentence-set ownership,
collection after forced GC, alternating native/C contexts, and mutations
to seen names, active selectors and selected-rule indices. Tests may
allocate C views while running the oracle. Domain-name tests also check
relocation to another address, output after graph cleanup, exact C API
ordering, native-name mutations, alternating storage backends and failures
after native registration or C-array allocation. The lifetime probe clears
retired foreign-call stack slots before checking collection, so stale
conservative roots do not produce a false leak report. Scalar-state tests
check accumulating local/global counts, persistence after graph cleanup,
unused C mirrors, callback errors and mutation detection for all four
native fields. They also collect a replaced Lisp message while its UTF-8
C linkage copy remains readable. Dictionary-counter tests check sharing
across sentences, dictionary-close collection, unchanged C fields, all
four C/Lisp algorithm/storage combinations, reference-run accounting,
mutation detection and failed native/C reads or updates. Pruning trace
comparisons include each rule-use delta. Integer-boundary tests reject
negative/out-of-range assignments and exhausted native or C reference
counters without changing the count or retrying the failed reference.

Knowledge-lexer checks compare both English files and generated label/set
compositions with C, then compare complete constructed rule definitions.
They verify moving GC, collection, mutable native tokens, cursor behavior,
malformed rule files and errors after partial C-reader writes. Safe cleanup
required zero-initialized C rule records, count-based destruction, rejection
of empty mandatory fields, correct restricted-set error checking and safe
handling of error sentinels. C lexer setup now initializes its active label
and cursor, making a token before the first label deterministic. Valid rule
behavior and the `data/en` format are preserved. Both pp_lexer.l and its
checked-in C file carry the same storage bridge; building needs no flex.

Back up existing files in their sibling `bkp/` folders. Do not commit or
push until requested; use the repository's `git/` scripts when authorized.

The starting-map suite compares both English knowledge files and generated
ordered/duplicate maps against C, including bounded-domain membership.
It checks shared sentence entries, moving GC, collection at knowledge
close, mutations visible through C readers, invalid/empty tables and errors
after partial construction. Ordinary Lisp parsing is required to bypass
the C map reader. An explicit C postprocessor must reject a failed map
callback and allow a later parse to recover.

The token-data suite compares unmodified C storage with native storage
over all 7,916 corpus sentences, including exact graph/slot/expression
dumps and final parses on selected cases. It checks
original-table release, moving GC, collection of graph cycles and dictionary/
option data, native label/optional/expression edits, case-sensitive affix
changes, independent option vectors, configuration changes and raw-byte
input. Failures are injected after import, regex allocation and incomplete
node writes. A failed view must reject parsing and be safely rebuilt.
The existing tokenizer suite also compares five independently selected
algorithm configurations over 7,916 sentences. Dictionary regressions
compare all English entries plus synthetic affix/dialect cases.

The disjunct-storage suite checks shared-tail identity, native mutations,
regenerated C views, retry snapshots, moving GC and collection. It compares
ordered pruning traces and final results with independent C storage, with
sharing enabled/disabled and all C/Lisp pruning combinations. Failure tests
cover import, partial view writes and pruning callbacks. Ordinary native
pruning frees the original C power-table lists after importing them.

Native connector imports resolve packed edges by index rather than a second
per-record hash table; connector field vectors use signed 32-bit elements.
An empty address index releases its backing arrays. Full-corpus tests include
a long sentence whose native DAG exceeds SBCL's default 1 GiB heap. Make
uses `SBCL_FLAGS=--dynamic-space-size 4096` for builds and tests, so the saved
executable has the same ceiling. This permits growth; it does not allocate
4 GiB at startup. For direct SBCL runs of that corpus, pass the same flag
before `--script`. Ownership counters return to zero between sentences.

The linkage-storage suite checks native record/word/disjunct identity,
mutable endpoints, output strings and scores, signed score widths, moving
GC and collection. It compares every retained candidate with independent C
storage using C/Lisp controllers, scoring and ranking, fixed random seeds,
and forced/enabled duplicate removal. Null-word fixtures retain the spare
link cells that the original equivalence comparator can read beyond the
other candidate's active link count. Error injection before registration,
after capture and midway through view construction must reject parsing,
release both linkage/ranking registries and permit the next parse to work.
The post-processing suite also verifies complete score/order traces against
C and detects deliberate mutations; generation and malformed-byte storage
keep their previous C backend.

The rule-storage suite compares every field, pattern, set capacity and
bucket traversal against the original C reader on both English knowledge
files and generated cases. It covers duplicate patterns, empty criterion
sets, UTF-8 messages and bounded-domain byte semantics; both forward and
backward matching; shared sentence identities; moving GC and collection;
mutations visible to native readers and C views; malformed files and errors
before/after registration or during C-view construction. Actual parsing and
constituent output must leave C rule/set record counts at zero. The retained
C-builder switch is test-only: the lexer suite uses it to preserve its C
consumer failure tests. Ordinary native construction never uses that reader.

Sentence/options tests compare Lisp defaults and public setter widths with
C, option strings and truncation bytes, resource queries/resets, 6,000
independent random steps, and native/C sentence-controller results with
complete/null parses, sampled limits, fixed seeds, empty and malformed-byte
input. They poison C scalar/score fields to require native reads and view
regeneration, exercise repeated parses, force moving GC/collection, and
inject controller, option, resource, sampling and constructor errors. Native
feature buffers are intentionally independent across options; the original
C static-buffer alias remains only in the retained C backend. Ordinary
controller parity uses fresh sentences; repeated native parsing separately
checks the earlier release of previous linkage views.
