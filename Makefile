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
CC ?= cc
UNAME := $(shell uname -s)

ifneq ($(filter MINGW% MSYS%,$(UNAME)),)
  LIB = build/liblinkgram.dll
  SHARED = -shared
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
LG_CFLAGS = -fPIC -std=c11 -D_DEFAULT_SOURCE -D_GNU_SOURCE $(LOCALE) \
  $(REGEX_FLAGS) -DHAVE_STRNDUP=1 -DHAVE_STRTOK_R=1 -DHAVE_ASPRINTF=1 \
  $(ALLOCATION_FLAGS) \
  -Drand_r=lg_rand_r -DTLS=_Thread_local -DHAVE_PTHREAD=1 -DDICTIONARY_DIR=\"/nonexistent\" \
  -DPACKAGE_VERSION=\"5.13.2\" -DVERSION=\"5.13.2\" -Ic/link-grammar -Ic

SRCS = c/link-grammar/config.c \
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

# What Chezweb needs to run build/linkgram-rasp, wherever it is unpacked:
# the program, the library (on Windows, with the DLLs they load), the
# dictionary and COPYING. A release is this folder, tarred or zipped.
DIST = build/dist/linkgram

# Chezweb's ~/.chezemax: on Windows its launcher sets HOME from
# USERPROFILE, not MSYS2's own home.
ifneq ($(filter MINGW% MSYS%,$(UNAME)),)
  CHEZEMAX ?= $(shell cygpath -u "$$USERPROFILE")/.chezemax
else
  CHEZEMAX ?= $(HOME)/.chezemax
endif

.PHONY: all check check-rules clean dist install-chezemax

# No built-in rules: pp_lexer.c is already generated, and make must not try
# to run lex on pp_lexer.l when the .l looks newer (after a copy or a clone).
.SUFFIXES:
%.c: %.l
all: $(LIB) build/cl-ppcre.stamp build/linkgram-rasp

build/obj/%.o: c/%.c
	@mkdir -p $(dir $@)
	$(CC) $(CFLAGS) $(LG_CFLAGS) -c $< -o $@

# Private structure changes must rebuild every C user of those structures.
$(OBJS): $(wildcard c/*.h c/link-grammar/*.h c/link-grammar/*/*.h)

$(LIB): $(OBJS)
	$(CC) $(SHARED) -o $@ $(OBJS) -lpthread -lm $(PLATFORM_LIBS)

build/cl-ppcre.stamp: src/load-ppcre.lisp $(wildcard vendor/cl-ppcre/*.lisp)
	$(SBCL) --non-interactive --load src/load-ppcre.lisp
	@touch $@

# An SBCL program with the library and the parser loaded: Chezweb runs it
# without needing sbcl on its PATH.  It finds the library and data/ beside
# itself (../build, ../data), wherever the folder is moved or unpacked.
build/linkgram-rasp: Makefile VERSION $(LIB) build/cl-ppcre.stamp src/load-ppcre.lisp src/regex-file.lisp src/lg.lisp src/dict.lisp src/disjuncts.lisp src/tokenize.lisp src/wordgraph.lisp src/lookup-exprs.lisp src/exprune.lisp src/rasp-format.lisp
	rm -f $@
	$(SBCL) --non-interactive --load src/lg.lisp --load src/rasp-format.lisp \
	  --eval '(sb-ext:save-lisp-and-die "build/linkgram-rasp" :executable t :save-runtime-options t :toplevel (function linkgram::rasp-main))'

check-rules: all
	$(SBCL) --script scripts/check-rules.lisp

check: all check-rules
	$(SBCL) --script tests/ppcre-tests.lisp
	$(SBCL) --script tests/regex-vs-pcre2.lisp
	$(SBCL) --script tests/dict-test.lisp
	$(SBCL) --script tests/disjunct-test.lisp
	$(SBCL) --script tests/token-test.lisp
	$(SBCL) --script tests/exprune-test.lisp
	$(SBCL) --script tests/judge-test.lisp
	$(SBCL) --script tests/rhetorical-that.lisp
	$(SBCL) --script tests/diagnostics.lisp
	sh tests/rasp-format.sh

clean:
	rm -rf build

# The Windows program keeps its .exe: CreateProcess adds .exe to a name
# without one, so Chezweb's build/linkgram-rasp finds build/linkgram-rasp.exe.
# The DLLs it and the library load from MSYS2 go beside them.
dist: all
	rm -rf $(DIST)
	mkdir -p $(DIST)/build $(DIST)/data
	cp $(LIB) $(DIST)/build/
	cp COPYING $(DIST)/
	cp -R data/en $(DIST)/data/
	rm -rf $(DIST)/data/en/bkp
ifneq ($(filter MINGW% MSYS%,$(UNAME)),)
	if [ -f build/linkgram-rasp.exe ]; then cp build/linkgram-rasp.exe $(DIST)/build/; \
	else cp build/linkgram-rasp $(DIST)/build/linkgram-rasp.exe; fi
	ldd $(DIST)/build/linkgram-rasp.exe $(DIST)/build/*.dll | awk '$$3 ~ /^\/ucrt64\// {print $$3}' | sort -u | xargs -r cp -t $(DIST)/build/
else
	cp build/linkgram-rasp $(DIST)/build/
endif

# Chezweb looks in ~/.chezemax/linkgram: the same folder a release unpacks.
install-chezemax: dist
	@if [ -d "$(CHEZEMAX)/linkgram/.git" ]; then \
	  echo "install-chezemax: $(CHEZEMAX)/linkgram is a git checkout, not an install; move it aside first." >&2; exit 1; \
	fi
	rm -rf "$(CHEZEMAX)/linkgram"
	mkdir -p "$(CHEZEMAX)"
	cp -R $(DIST) "$(CHEZEMAX)/"
	@echo "Installed $(CHEZEMAX)/linkgram"
	@if [ -f "$(CHEZEMAX)/linkgram-folder" ]; then \
	  echo "Note: $(CHEZEMAX)/linkgram-folder names $$(cat "$(CHEZEMAX)/linkgram-folder"); Chezweb tries that first." ; \
	fi
# A release contains the executable, its library, dictionary and licence.
.PHONY: dist
dist: all
	sh tools/package.sh
