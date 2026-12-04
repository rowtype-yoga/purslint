#!/usr/bin/env bash
# Applies every purslint fix to a copy of this workspace's own PureScript, then checks the
# result still compiles and still behaves the same: the untouched tests must pass against
# the fixed code, and the fixed purslint must lint the corpus exactly like the original.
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

echo "Running the original tests against the fixed code"
rm -rf test lib/purslint-plugin-react/test
cp -R "$root/test" test
cp -R "$root/lib/purslint-plugin-react/test" lib/purslint-plugin-react/test
"$spago" test -p purslint-tests --output output-purslint-tests >test.log 2>&1 || { tail -30 test.log; exit 1; }
"$spago" test -p purslint-plugin-react --output output-react >test-react.log 2>&1 || { tail -30 test-react.log; exit 1; }

echo "Comparing the fixed purslint's output with the original's"
"$root/node_modules/.bin/purs-backend-es" bundle-app --corefn-dir output-purslint-cli --main Main --platform node --to fixed-purslint.js --int-tags >/dev/null 2>&1
corpus="$work/corpus"
mkdir -p "$corpus"
cp -R "$root/lib" "$corpus/lib"
cp -R "$root/.spago/p" "$corpus/spago"
(cd "$corpus" && bun "$root/dist/purslint.js" lib spago >"$work/original.txt" 2>&1 || true)
(cd "$corpus" && bun "$work/purslint/fixed-purslint.js" lib spago >"$work/fixed.txt" 2>&1 || true)
diff -q "$work/original.txt" "$work/fixed.txt" >/dev/null || {
  echo "The fixed purslint lints differently:"
  diff "$work/original.txt" "$work/fixed.txt" | head -20
  exit 1
}
echo "Every fix keeps the workspace compiling and behaving the same"
