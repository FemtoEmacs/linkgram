#!/bin/sh
# Commit every change in linkgram, locally.
#   sh git/gitcommit.sh                 message taken from git/next-commit.txt
#   sh git/gitcommit.sh "My message"    message given here
# Run it from the linkgram folder. The first time, it makes the repository
# (branch main). Nothing is sent to GitHub: sh git/gitpush.sh does that.
set -e
cd "$(dirname "$0")/.."

if [ ! -d .git ]; then
    echo "Making the git repository (branch main)..."
    git init -q -b main 2>/dev/null || { git init -q; git checkout -q -b main; }
fi

if [ -n "$1" ]; then
    msgfile=$(mktemp); printf '%s\n' "$1" > "$msgfile"
elif [ -s git/next-commit.txt ]; then
    msgfile=git/next-commit.txt
else
    echo "No commit message. Write one:  sh git/gitcommit.sh \"What changed\""; exit 1
fi

git add -A
if git diff --cached --quiet; then
    echo "Nothing new to commit."
else
    git commit -q -F "$msgfile"
    [ "$msgfile" = git/next-commit.txt ] && : > git/next-commit.txt
    echo "Committed:"
    git log --oneline -1
fi
