#!/usr/bin/env bash
# Builds the Go version of purslint with googoo and cross-compiles it for every platform
# the npm package ships a native binary for. The binaries land in native/.
set -euo pipefail
root=$(cd "$(dirname "$0")/.." && pwd)
cd "$root"

# Against the published iris-go runtime, not a local checkout IRIS_GO may point to.
env -u IRIS_GO googoo build -p purslint-go
module=.spago/go/purslint-go/module

pgo="$root/bin/purslint-go/default.pgo"  # profile of purslint linting a large corpus

rm -rf native && mkdir native
for target in darwin-arm64 darwin-x64 linux-x64 linux-arm64 win32-x64; do
  platform=${target%-*}
  arch=${target#*-}
  goos=$platform; [ "$platform" = win32 ] && goos=windows
  goarch=$arch; [ "$arch" = x64 ] && goarch=amd64
  extension=""; [ "$platform" = win32 ] && extension=.exe
  (cd "$module" && GOOS=$goos GOARCH=$goarch CGO_ENABLED=0 \
    go build -trimpath -ldflags='-s -w' -pgo=$pgo -o "$root/native/purslint-$target$extension" .)
done
ls -la native
