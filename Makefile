# linkgram: Link Grammar 5.13.2 (https://github.com/opencog/link-grammar,
# LGPL 2.1), being translated from C to Common Lisp (SBCL), a part at a time.
#
#   make         the C library (build/liblinkgram.so, or .dylib on macOS),
#                CL-PPCRE compiled, and build/linkgram-rasp, the program
#                Chezweb runs: sentences in, analyses out in RASP's form
#   make check   the tests
#
# rand_r is lg-rand.c's, glibc's algorithm on every system: Link Grammar
# samples the linkages of a long sentence at random (seeded), and the C
# libraries' rand_r differ, so macOS and Linux gave different verdicts.
#
# Needs only SBCL, a C compiler (cc) and make. Link Grammar's own build
# (autotools, PCRE2, SQLite) is not used: c/ holds the C files of its core,
# compiled here with the definitions its configure script would give. Its
# regular expressions are matched in Lisp (src/lg.lisp, src/regex-file.lisp,
# the vendored CL-PPCRE), its dictionary files read in Lisp (src/dict.lisp),
# its words' disjuncts built in Lisp (src/disjuncts.lisp) and its sentences
# split into words in Lisp (src/tokenize.lisp), with graph construction,
# flattening and rule lookup in src/wordgraph.lisp and src/lookup-exprs.lisp.
# C's own algorithms for these serve the C programs of tests/c,
# the oracle.

SBCL ?= sbcl
# Native connector DAGs for the largest corpus sentences can exceed 1 GiB.
# This is an address-space ceiling, not an up-front allocation.
SBCL_FLAGS ?= --dynamic-space-size 4096
CC ?= cc
UNAME := $(shell uname -s)

ifneq ($(filter MINGW% MSYS%,$(UNAME)),)
  LIB = build/liblinkgram.dll
  SHARED = -shared -Wl,--export-all-symbols
  LOCALE =
  REGEX_FLAGS = -DHAVE_TRE_REGEX_H=1
  PLATFORM_LIBS = -ltre
  ALLOCATION_FLAGS = -DHAVE_ALLOCA=1
else ifeq ($(UNAME),Darwin)
  LIB = build/liblinkgram.dylib
  SHARED = -dynamiclib -install_name @rpath/liblinkgram.dylib
  LOCALE = -DHAVE_LOCALE_T_IN_XLOCALE_H=1 -DHAVE_XLOCALE_H=1
else
  LIB = build/liblinkgram.so
  SHARED = -shared
  LOCALE = -DHAVE_LOCALE_T_IN_LOCALE_H=1
endif

REGEX_FLAGS ?= -DHAVE_REGEX_H=1
ALLOCATION_FLAGS ?= -DHAVE_ALIGNED_ALLOC=1 -DHAVE_POSIX_MEMALIGN=1 -DHAVE_ALLOCA_H=1 -DHAVE_ALLOCA=1
CFLAGS ?= -O2
# SBCL calls C with the processor's floating-point traps on. -ftrapping-math
# tells the compiler so: without it clang converts four numbers at once where
# one is wanted, and what an unused one holds may stop the program ("invalid
# operation", Intel Macs). It is GCC's default.
LG_CFLAGS = -fPIC -std=c11 -ftrapping-math -D_DEFAULT_SOURCE -D_GNU_SOURCE $(LOCALE) \
  $(REGEX_FLAGS) -DHAVE_STRNDUP=1 -DHAVE_STRTOK_R=1 -DHAVE_ASPRINTF=1 \
  $(ALLOCATION_FLAGS) \
  -Drand_r=lg_rand_r -DTLS=_Thread_local -DHAVE_PTHREAD=1 -DDICTIONARY_DIR=\"/nonexistent\" \
  -DPACKAGE_VERSION=\"5.13.2\" -DVERSION=\"5.13.2\" -Ic/link-grammar -Ic

SRCS = c/link-grammar/native-sentence-data.c \
	c/link-grammar/native-linkage-data.c \
	c/link-grammar/native-disjunct-data.c \
	c/link-grammar/native-token-data.c \
	c/link-grammar/dict-common/native-dictionary.c \
	c/link-grammar/config.c \
	c/link-grammar/connectors.c \
	c/link-grammar/dict-common/dialect.c \
	c/link-grammar/dict-common/dict-affix-impl.c \
	c/link-grammar/dict-common/dict-common.c \
	c/link-grammar/dict-common/dict-internals.c \
	c/link-grammar/dict-common/dict-locale.c \
	c/link-grammar/dict-common/dict-utils.c \
	c/link-grammar/dict-common/file-utils.c \
	c/link-grammar/dict-common/idiom.c \
	c/link-grammar/dict-common/print-dict.c \
	c/link-grammar/dict-common/regex-morph.c \
	c/link-grammar/dict-file/dictionary.c \
	c/link-grammar/dict-file/read-dialect.c \
	c/link-grammar/dict-file/read-dict.c \
	c/link-grammar/dict-file/read-regex.c \
	c/link-grammar/dict-file/word-file.c \
	c/link-grammar/dict-ram/dict-ram.c \
	c/link-grammar/disjunct-utils.c \
	c/link-grammar/error.c \
	c/link-grammar/lg-dict-dump.c \
	c/link-grammar/lg-rand.c \
	c/link-grammar/lg-token-dump.c \
	c/link-grammar/linkage/analyze-linkage.c \
	c/link-grammar/linkage/freeli.c \
	c/link-grammar/linkage/linkage.c \
	c/link-grammar/linkage/lisjuncts.c \
	c/link-grammar/linkage/sane.c \
	c/link-grammar/linkage/score.c \
	c/link-grammar/memory-pool.c \
	c/link-grammar/options.c \
	c/link-grammar/parse/count.c \
	c/link-grammar/parse/extract-links.c \
	c/link-grammar/parse/fast-match.c \
	c/link-grammar/parse/histogram.c \
	c/link-grammar/parse/parse.c \
	c/link-grammar/parse/preparation.c \
	c/link-grammar/parse/prune.c \
	c/link-grammar/post-process/constituents.c \
	c/link-grammar/post-process/post-process.c \
	c/link-grammar/post-process/pp_knowledge.c \
	c/link-grammar/post-process/pp_lexer.c \
	c/link-grammar/post-process/pp_linkset.c \
	c/link-grammar/prepare/build-disjuncts.c \
	c/link-grammar/prepare/exprune.c \
	c/link-grammar/print/print-util.c \
	c/link-grammar/print/print.c \
	c/link-grammar/print/wcwidth.c \
	c/link-grammar/resources.c \
	c/link-grammar/sentence.c \
	c/link-grammar/string-id.c \
	c/link-grammar/string-set.c \
	c/link-grammar/tokenize/anysplit.c \
	c/link-grammar/tokenize/lookup-exprs.c \
	c/link-grammar/tokenize/spellcheck-aspell.c \
	c/link-grammar/tokenize/spellcheck-hun.c \
	c/link-grammar/tokenize/tokenize.c \
	c/link-grammar/tokenize/wg-display.c \
	c/link-grammar/tokenize/wordgraph.c \
	c/link-grammar/tracon-set.c \
	c/link-grammar/utilities.c

OBJS = $(patsubst c/%.c,build/obj/%.o,$(SRCS))

.PHONY: all check check-rules check-oracle clean

# No built-in rules: pp_lexer.c is already generated, and make must not try
# to run lex on pp_lexer.l when the .l looks newer (after a copy or a clone).
.SUFFIXES:
%.c: %.l
all: $(LIB) build/cl-ppcre.stamp build/linkgram-rasp

build/obj/%.o: c/%.c
	@mkdir -p $(dir $@)
	$(CC) $(CFLAGS) $(LG_CFLAGS) -c $< -o $@

# Private structure changes must rebuild every C user of those structures.
# So must a change of the flags above.
$(OBJS): Makefile $(wildcard c/*.h c/link-grammar/*.h c/link-grammar/*/*.h)

$(LIB): $(OBJS)
	$(CC) $(SHARED) -o $@ $(OBJS) -lpthread -lm $(PLATFORM_LIBS)

build/cl-ppcre.stamp: src/load-ppcre.lisp $(wildcard vendor/cl-ppcre/*.lisp)
	$(SBCL) $(SBCL_FLAGS) --non-interactive --load src/load-ppcre.lisp
	@touch $@

# An SBCL program with the library and the parser loaded: Chezweb runs it
# without needing sbcl on its PATH.  It finds the library and data/ where
# make built them: move the folder, run make again.
build/linkgram-rasp: Makefile VERSION $(LIB) build/cl-ppcre.stamp src/load-ppcre.lisp src/regex-file.lisp src/lg.lisp src/sentence-storage.lisp src/dictionary-types.lisp src/dict.lisp src/disjuncts.lisp src/tokenize.lisp src/wordgraph.lisp src/lookup-exprs.lisp src/condesc.lisp src/exprune.lisp src/prune-access.lisp src/disjunct-storage.lisp src/power-prune.lisp src/rule-access.lisp src/pp-rules.lisp src/pruning.lisp src/storage.lisp src/dictionary-storage.lisp src/word-index.lisp src/dictionary-records.lisp src/token-data.lisp src/count.lisp src/fast-match.lisp src/extract-links.lisp src/linkage-access.lisp src/linkage-storage.lisp src/post-process.lisp src/pp-lexer.lisp src/pp-starts.lisp src/constituents.lisp src/native-disjuncts.lisp src/native-prune.lisp src/native-parse.lisp src/native-linkage.lisp src/word-patterns.lisp src/parse-loop.lisp src/lisp-sentence.lisp src/rasp-format.lisp src/added-rules.lisp
	rm -f $@
	$(SBCL) $(SBCL_FLAGS) --non-interactive --load src/lg.lisp --load src/rasp-format.lisp \
	  --eval '(sb-ext:save-lisp-and-die "build/linkgram-rasp" :executable t :save-runtime-options t :toplevel (function linkgram::rasp-main))'

# Whole parses against Link Grammar's C (tests/oracle-test.lisp): the C
# library alone, no Lisp installed, writes each sentence's counts, costs,
# links and trees; linkgram, with every Lisp module on, must write the same.
# Slow on long sentences, hence not part of check:
#   make check-oracle ORACLE_SENTENCES=tests/token-sentences.txt
ORACLE_SENTENCES ?= tests/judge-sentences.txt
build/lg-oracle: tests/c/lg-oracle.c $(LIB)
	$(CC) $(CFLAGS) -Ic tests/c/lg-oracle.c -o $@ -Lbuild -llinkgram -Wl,-rpath,$(CURDIR)/build

check-oracle: all build/lg-oracle
	$(SBCL) $(SBCL_FLAGS) --script tests/oracle-test.lisp $(ORACLE_SENTENCES)

check-rules: all
	$(SBCL) $(SBCL_FLAGS) --script scripts/check-rules.lisp

# Windows headers define near and far as empty compatibility macros.
# Compile all C sources with the same macros on every platform.
.PHONY: check-windows-macros
check-windows-macros:
	$(CC) $(CFLAGS) $(LG_CFLAGS) -Dnear= -Dfar= -fsyntax-only $(SRCS)

# C called with the traps on, and malformed UTF-8: two faults that only one
# system showed, after half an hour of parser tests. Checked here first.
.PHONY: check-c-boundary
check-c-boundary: all
	@mkdir -p build/tests
	$(CC) $(CFLAGS) $(LG_CFLAGS) tests/c/boundary.c $(OBJS) -o build/tests/boundary -lpthread -lm $(PLATFORM_LIBS)
	build/tests/boundary
	$(SBCL) $(SBCL_FLAGS) --script tests/c-boundary-test.lisp

.PHONY: check-ffi-symbols
check-ffi-symbols: all
	$(SBCL) $(SBCL_FLAGS) --script tests/ffi-symbols-test.lisp

.PHONY: check-dictionary-paths
check-dictionary-paths: all
	$(SBCL) $(SBCL_FLAGS) --script tests/dictionary-paths-test.lisp

.PHONY: check-pp-rules
check-pp-rules: all
	$(SBCL) $(SBCL_FLAGS) --script tests/pp-rules-test.lisp

# The tests that only a release reaches (they were the last) come first: a
# fault of one system shows in minutes, not after the hour of comparisons.
check: all check-windows-macros check-c-boundary check-ffi-symbols check-dictionary-paths check-pp-rules check-rules
	$(SBCL) $(SBCL_FLAGS) --script tests/post-process-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/constituents-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/storage-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/judge-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/rhetorical-that.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/diagnostics.lisp
	sh tests/rasp-format.sh
	sh tests/added-rules.sh
	$(SBCL) $(SBCL_FLAGS) --script tests/ppcre-tests.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/regex-vs-pcre2.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/dict-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/merge-sort-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/stable-sort-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/dictionary-records-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/word-patterns-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/dictionary-storage-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/word-index-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/condesc-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/token-data-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/sentence-expressions-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/linkage-contents-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/token-records-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/word-copies-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/parse-queries-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/pattern-chains-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/lisp-sentence-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/disjunct-storage-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/native-pack-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/native-prune-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/native-parse-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/native-linkage-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/parse-loop-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/parse-views-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/lisp-result-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/linkage-storage-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/sentence-storage-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/disjunct-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/token-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/exprune-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/pruning-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/power-prune-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/count-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/fast-match-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/extract-links-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/pp-lexer-test.lisp
	$(SBCL) $(SBCL_FLAGS) --script tests/pp-starts-test.lisp

clean:
	rm -rf build

# A release contains the executable, its library, dictionary and licence.
.PHONY: dist
dist: all
	sh tools/package.sh
