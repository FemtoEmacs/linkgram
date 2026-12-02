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
- `Dockerfile` is only an alternative for Windows users who would rather
  not set up MSYS2 (the supported native path there); it does not change
  what Linux/macOS/MSYS2 users need. It must keep generating the
  `en_US.UTF-8` locale (`data/en/4.0.dict`'s declared locale) before
  `make check` runs in it — without that locale, `tests/rasp-format.sh`'s
  `café` check silently takes a different, wrong path through the
  tokenizer instead of failing loudly.
- In Lisp, do not muffle warnings; use `declaim` and `declare`.
- The C program is the oracle: every phase is compared with it, and a
  difference is either fixed or explained in the README.
- Backups of edited files go in a `bkp/` folder beside the file.
- `make check` must pass before every commit.
