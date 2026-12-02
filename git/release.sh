#!/bin/sh
# Publish the tested release artifacts downloaded by CI into dist/.
set -eu
cd "$(dirname "$0")/.."
version=$(tr -d '\r\n' < VERSION)
tag=v$version
repo=FemtoEmacs/linkgram
if gh release view "$tag" -R "$repo" >/dev/null 2>&1; then
 echo "$tag already exists; leaving its files unchanged."
 exit 0
fi
for file in linkgram-linux-amd64.tar.gz linkgram-linux-arm64.tar.gz linkgram-windows-amd64.zip; do test -s "dist/$file"; done
git archive --format=tar.gz --prefix="linkgram-$version/" HEAD > "dist/linkgram-$version-source.tar.gz"
(cd dist && sha256sum ./* > SHA256SUMS)
sha=$(git rev-parse HEAD)
gh release create "$tag" -R "$repo" --draft --target "$sha" --title "LinkGram $version" --notes-file INSTALL.md
gh release upload "$tag" -R "$repo" dist/*
gh release edit "$tag" -R "$repo" --draft=false --prerelease=false --latest
