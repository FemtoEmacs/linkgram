#!/bin/sh
# Publish the tested release artifacts downloaded by CI into dist/.
set -eu
cd "$(dirname "$0")/.."
version=$(tr -d '\r\n' < VERSION)
tag=v$version
repo=FemtoEmacs/linkgram
# Published: nothing to do. A draft is what a failed publication left:
# it is completed below, never taken for a published release.
draft=$(gh release view "$tag" -R "$repo" --json isDraft --jq .isDraft 2>/dev/null || echo none)
if [ "$draft" = false ]; then
 echo "$tag already exists; leaving its files unchanged."
 exit 0
fi
for file in linkgram-linux-amd64.tar.gz linkgram-linux-arm64.tar.gz linkgram-windows-amd64.zip; do test -s "dist/$file"; done
git archive --format=tar.gz --prefix="linkgram-$version/" HEAD > "dist/linkgram-$version-source.tar.gz"
(cd dist && sha256sum ./* > SHA256SUMS)
sha=$(git rev-parse HEAD)
if [ "$draft" = none ]; then
 gh release create "$tag" -R "$repo" --draft --target "$sha" --title "LinkGram $version" --notes-file INSTALL.md
fi
gh release upload "$tag" -R "$repo" --clobber dist/*
gh release edit "$tag" -R "$repo" --target "$sha" --draft=false --prerelease=false --latest
