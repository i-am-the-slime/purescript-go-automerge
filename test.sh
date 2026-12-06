#!/bin/sh
# Builds the Automerge static library and runs the specs against it.
set -e
cd "$(dirname "$0")"
cargo build --release --quiet --manifest-path rust/Cargo.toml
checksum=$(shasum rust/target/release/libautomerge_ffi.a | cut -c1-16)
# Neither googoo nor Go notice a new library on their own: googoo reruns `go build` when the Go
# changes, and Go relinks when the cgo flags change.
linked=.spago/go/go-automerge/test/library
if [ "$(cat "$linked" 2>/dev/null)" != "$checksum" ]; then
  rm -f .spago/go/go-automerge/test/fingerprint
  mkdir -p "$(dirname "$linked")" && echo "$checksum" > "$linked"
fi
export CGO_CFLAGS="-DAUTOMERGE_FFI_$checksum"
CGO_LDFLAGS="-L$PWD/rust/target/release" googoo test
