#!/usr/bin/env bash
# Applies every purslint fix to a copy of this workspace's own PureScript, then checks the
# result still compiles and still behaves the same: the untouched tests must pass against
# the fixed code, and the fixed purslint must lint the corpus exactly like the original.
# Everything is built to Go with googoo, against the published iris-go runtime.
set -euo pipefail

root="$(cd "$(dirname "$0")/.." && pwd)"
spago="$root/node_modules/.bin/spago"
googoo() { env -u IRIS_GO googoo "$@"; }
work="$(mktemp -d)"
trap '[ -n "${KEEP:-}" ] || rm -rf "$work"' EXIT
[ -n "${KEEP:-}" ] && echo "Keeping $work"

(cd "$root" && googoo build -q -p purslint-go >/dev/null)
original="$work/original-purslint"
cp "$root/.spago/go/purslint-go/bin/purslint-go" "$original"

rsync -a --exclude node_modules --exclude 'output*' --exclude dist --exclude native --exclude .jj --exclude .git \
  --exclude .spago --exclude vscode-extension --exclude zed-extension "$root/" "$work/purslint/"
mkdir "$work/purslint/.spago"
ln -s "$root/.spago/p" "$work/purslint/.spago/p"
ln -s "$root/node_modules" "$work/purslint/node_modules"
for sibling in $(sed -nE 's#^[[:space:]]+path: \.\./([^/[:space:]]+).*#\1#p' "$root/spago.yaml" | sort -u); do
  ln -s "$root/../$sibling" "$work/$sibling"
done

cd "$work/purslint"
rm -f .purslintrc
"$original" --fix lib bin test fix-safety >/dev/null || true

echo "Building purslint with every fix applied"
googoo build -p purslint-go >build-go.log 2>&1 || { grep -A12 -i "error" build-go.log | head -40; exit 1; }
echo "Building the language server with every fix applied"
"$spago" build -p purslint-lsp --output output-lsp >build-lsp.log 2>&1 || { grep -A12 "ERROR" build-lsp.log; exit 1; }
echo "Every fix keeps the workspace compiling"

echo "Running the original tests against the fixed code"
rm -rf test lib/purslint-plugin-react/test
cp -R "$root/test" test
cp -R "$root/lib/purslint-plugin-react/test" lib/purslint-plugin-react/test
googoo test -p purslint-tests >test.log 2>&1 || { tail -30 test.log; exit 1; }
PURSLINT_CORPUS=fix-safety googoo test -p purslint-fix-safety >test-fix-safety.log 2>&1 || { tail -30 test-fix-safety.log; exit 1; }
"$spago" test -p purslint-plugin-react --output output-react >test-react.log 2>&1 || { tail -30 test-react.log; exit 1; }

echo "Comparing the fixed purslint's output with the original's"
corpus="$work/corpus"
mkdir -p "$corpus"
cp -R "$root/lib" "$corpus/lib"
cp -R "$root/.spago/p" "$corpus/spago"
(cd "$corpus" && "$original" lib spago >"$work/original.txt" 2>&1 || true)
(cd "$corpus" && "$work/purslint/.spago/go/purslint-go/bin/purslint-go" lib spago >"$work/fixed.txt" 2>&1 || true)
diff -q "$work/original.txt" "$work/fixed.txt" >/dev/null || {
  echo "The fixed purslint lints differently:"
  diff "$work/original.txt" "$work/fixed.txt" | head -20
  exit 1
}
echo "Every fix keeps the workspace compiling and behaving the same"
