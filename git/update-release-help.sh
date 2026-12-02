#!/bin/sh
# Update installation text on the current release without replacing binaries.
set -eu
cd "$(dirname "$0")/.."
version=$(tr -d '\r\n' < VERSION)
gh release edit "v$version" -R FemtoEmacs/linkgram --notes-file INSTALL.md
