#!/bin/bash

set -euo pipefail

APPIMAGE="${1:-lisp-chat-x86_64.AppImage}"
TEST_IMAGES="${TEST_IMAGES:-debian:bookworm-slim ubuntu:24.04 fedora:latest}"

if [ ! -f "$APPIMAGE" ]; then
    echo "Error: AppImage not found at '$APPIMAGE'. Run 'make docker-appimage' first." >&2
    exit 1
fi

APPIMAGE_ABS=$(readlink -f "$APPIMAGE")
TMPDIR_EXTRACT=$(mktemp -d)
trap 'rm -rf "$TMPDIR_EXTRACT"' EXIT

echo "=== 1. Inspecting bundled libraries in $APPIMAGE ==="
(
    cd "$TMPDIR_EXTRACT"
    APPIMAGE_EXTRACT_AND_RUN=1 "$APPIMAGE_ABS" --appimage-extract >/dev/null
)

LIB_DIR="$TMPDIR_EXTRACT/squashfs-root/usr/lib"
if [ ! -d "$LIB_DIR" ]; then
    echo "Error: usr/lib directory missing inside AppImage." >&2
    exit 1
fi

ls -lh "$LIB_DIR"

# Verify required libraries are present
for required in libcrypto.so.3 libssl.so.3 libreadline.so.8 libtinfo.so.6; do
    if [ ! -f "$LIB_DIR/$required" ]; then
        echo "Error: missing required bundled library: $required" >&2
        exit 1
    fi
done

# Verify no forbidden host/glibc libraries or duplicate minor versions are bundled
for f in "$LIB_DIR"/*; do
    name=$(basename "$f")
    case "$name" in
        libc.so.*|libm.so.*|libdl.so.*|libpthread.so.*|ld-linux*.so*)
            echo "Error: core system library should not be bundled: $name" >&2
            exit 1
            ;;
        *.so.[0-9]*.[0-9]*)
            echo "Error: redundant minor-version library file bundled: $name" >&2
            exit 1
            ;;
    esac
done

echo "Library inspection passed."

echo "=== 2. Testing self-contained execution across Docker environments ==="
for img in $TEST_IMAGES; do
    echo "--- Testing in $img ---"
    docker run --rm \
        --volume "$APPIMAGE_ABS:/lisp-chat.AppImage:ro" \
        --env APPIMAGE_EXTRACT_AND_RUN=1 \
        "$img" /bin/sh -ec '
            ver=$(/lisp-chat.AppImage --version)
            echo "  --version: $ver"
            test -n "$ver"

            help_out=$(/lisp-chat.AppImage --help)
            echo "$help_out" | grep -q "usage: lisp-chat"
            echo "  --help: OK"

            # Verify SBCL loads the bundled shared libraries from the AppImage usr/lib
            ld_out=$(LD_DEBUG=libs /lisp-chat.AppImage --version 2>&1 || true)
            for lib in libreadline.so.8 libcrypto.so.3 libssl.so.3 libtinfo.so.6; do
                echo "$ld_out" | grep -q "usr/lib/$lib" || {
                    echo "  ERROR: $lib was not loaded from AppImage usr/lib!" >&2
                    exit 1
                }
            done
            echo "  bundled libs verified via LD_DEBUG=libs: OK"
        '
done

echo "=== All AppImage self-containment tests passed! ==="
