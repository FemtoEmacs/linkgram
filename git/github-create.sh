#!/bin/sh
# Create the public Link Grammar port repository. Run from linkgram.
set -e
cd "$(dirname "$0")/.."
gh repo create FemtoEmacs/linkgram --public --description 'Link Grammar translated incrementally from C to Common Lisp (SBCL)'
