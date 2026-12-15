#!/usr/bin/env bash
# Stage the cottage for GitHub Pages.
#
# Local development serves the repository root, so house/index.html loads
# ../flowers.css. The published site is the cottage itself, at
# https://freddie-freeloader.github.io/ophelias-flowers/, so the same files
# sit next to index.html and that parent path would 404.
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
out=${1:-"$root/site"}
main="$root/house/main.js"

if [[ ! -f "$main" ]]; then
  echo "Build house/main.js first: elm make src/Main.elm --output main.js" >&2
  exit 1
fi

rm -rf "$out"
mkdir -p "$out"
cp "$root/flowers.css" "$out/flowers.css"
cp "$root/house/house.css" "$out/house.css"
cp "$main" "$out/main.js"
sed 's|href="../flowers.css"|href="flowers.css"|' "$root/house/index.html" > "$out/index.html"

if grep -q '\.\./' "$out/index.html"; then
  echo "Staged index.html still points outside the site." >&2
  exit 1
fi

echo "Staged the cottage in $out"
