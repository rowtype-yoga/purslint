#!/usr/bin/env bash
# Applies every purslint fix to a copy of this workspace's own PureScript, then builds
# every package: a fix that breaks compilation fails this check.
set -euo pipefail

root="$(cd "$(dirname "$0")/.." && pwd)"
spago="$root/node_modules/.bin/spago"
work="$(mktemp -d)"
trap '[ -n "${KEEP:-}" ] || rm -rf "$work"' EXIT
[ -n "${KEEP:-}" ] && echo "Keeping $work"

(cd "$root" && bun run --silent build:cli >/dev/null && bun run --silent bundle:cli >/dev/null)

rsync -a --exclude node_modules --exclude 'output*' --exclude dist --exclude .jj --exclude .git \
  --exclude .spago --exclude vscode-extension --exclude zed-extension "$root/" "$work/purslint/"
ln -s "$root/.spago" "$work/purslint/.spago"
for sibling in $(sed -nE 's#^[[:space:]]+path: \.\./([^/[:space:]]+).*#\1#p' "$root/spago.yaml" | sort -u); do
  ln -s "$root/../$sibling" "$work/$sibling"
done

cd "$work/purslint"
rm -f .purslintrc
bun "$root/dist/purslint.js" --fix lib bin test fix-safety >/dev/null

for package in purslint-cli purslint-lsp purslint-tests purslint-fix-safety; do
  echo "Building $package with every fix applied"
  "$spago" build -p "$package" --output "output-$package" >/dev/null 2>"build-$package.log" || {
    grep -A12 "ERROR" "build-$package.log"
    exit 1
  }
done
echo "Every fix keeps the workspace compiling"
