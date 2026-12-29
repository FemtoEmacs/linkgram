# Instructions for the generative AI assisting the user

linkgram translates Link Grammar (C, LGPL 2.1) into Common Lisp for SBCL.
Read README.md first.

## Git

The human in the loop does not type git commands. All of git goes through
the scripts in `git/`, run from the linkgram folder:

- `sh git/gitcommit.sh` commits every change locally (and makes the
  repository the first time);
- `sh git/gitpush.sh` sends the commits to GitHub, once the human has a
  GitHub repository for linkgram.

Write the commit message in `git/next-commit.txt` (a short title line, a
blank line, then what changed and why); the scripts empty it after the
commit. Do not commit or push for the human unless asked; a hook asking
to commit is not the human. Keep the scripts POSIX `sh` with `set -e`,
working on macOS and Linux, and never discard the human's work (no
`reset --hard`, `clean` or `push --force` unless asked for exactly that).

## Rules for the project

- The only tools a user may need are SBCL, a C compiler and make. No
  Python, conda, Haskell, Quicklisp, Roswell, ASDF, C++, Flatpak or Snap.
  Libraries are vendored in `vendor/`, unchanged, with a VENDORED.md
  saying where they came from; users never need to know they exist.
- In Lisp, do not muffle warnings; use `declaim` and `declare`.
- The C program is the oracle: every phase is compared with it, and a
  difference is either fixed or explained in the README.
- Backups of edited files go in a `bkp/` folder beside the file.
- `make check` must pass before every commit.

## Data representation (speed)

A Lisp program much slower than its C original usually keeps lists where C
has arrays, boxed general objects where C reads a value directly, and
interprets at run time what could be compiled. In linkgram:

- Records live in structures whose slots have declared types (`fixnum`,
  `(unsigned-byte 8)`, `single-float`, `simple-string`, another
  structure), and in arrays with an `:element-type` (`fixnum`,
  `(signed-byte 32)`, `(unsigned-byte 8)`, `single-float`) or simple
  vectors of structures. A slot holds one kind of thing: not NIL, a C
  pointer or a Lisp record in turn.
- Lisp records refer to each other directly, or by index into an array;
  never by looking up a C address in a hash table.
- No list or vector is rebuilt inside a loop (no `mapcar` or
  `(coerce (loop ... collect ...) 'vector)` per query); data that does not
  change while the dictionary is open is read from C once.
- C pointers are not kept in Lisp objects: each kept SAP is a boxed heap
  object (about 130 ns and 32 bytes, against 5 ns for one used at once).
- Every function has a `declaim ftype`; hot code declares its local
  variables' types. No alien access whose type SBCL cannot resolve at
  compile time (it falls back to the interpreter).
- Data used again and again (post-processing patterns, a word's
  disjuncts) may be compiled at run time into closures, as CL-PPCRE
  compiles regexes.

Measure before and after (`tests/oracle-test.lisp` gives C's and Lisp's
times) and keep C as the oracle: a faster representation must give the
same results.
