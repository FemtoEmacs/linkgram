#!/bin/sh
# Send linkgram's commits to GitHub.
#   sh git/gitpush.sh
# Run it from the linkgram folder, after sh git/gitcommit.sh. It needs a
# GitHub repository for linkgram; the first time, give its address:
#   sh git/gitpush.sh https://github.com/FemtoEmacs/linkgram.git
set -e
cd "$(dirname "$0")/.."

if [ ! -d .git ]; then
    echo "No repository yet: run  sh git/gitcommit.sh  first."; exit 1
fi
if [ -n "$1" ]; then
    if git remote get-url origin >/dev/null 2>&1; then
        git remote set-url origin "$1"
    else
        git remote add origin "$1"
    fi
fi
if ! git remote get-url origin >/dev/null 2>&1; then
    echo "No GitHub address yet. Give it once:"
    echo "  sh git/gitpush.sh https://github.com/FemtoEmacs/linkgram.git"
    exit 1
fi
echo "Sending to GitHub ($(git remote get-url origin))..."
git push -u origin main
echo "Done."
