#!/bin/bash

set -euo pipefail

APPIMAGEDIR=.appimage
mkdir -p "$APPIMAGEDIR"

APPIMAGE_TOOL_URL="https://github.com/AppImage/AppImageKit/releases/download/continuous/appimagetool-x86_64.AppImage"
APPIMAGE_TOOL_PATH="$APPIMAGEDIR/appimagetool-x86_64.AppImage"

if [ ! -f "$APPIMAGE_TOOL_PATH" ]; then
    echo "Downloading appimagetool..."
    wget -c "$APPIMAGE_TOOL_URL" -O "$APPIMAGE_TOOL_PATH"
    chmod +x "$APPIMAGE_TOOL_PATH"
else
    echo "appimagetool already exists, skipping download."
fi

APPDIR="$APPIMAGEDIR/lisp-chat.AppDir"

# Start from a clean AppDir so stale libraries from previous builds never accumulate
rm -rf "$APPDIR"
mkdir -p "$APPDIR/usr/bin" "$APPDIR/usr/lib"

# Handle Icon
ICON_NAME="lisp-chat"
cp -v "logo/logo.png" "$APPDIR/${ICON_NAME}.png"

# Create the .desktop file
cat > "$APPDIR/lisp-chat.desktop" <<EOL
[Desktop Entry]
Name=lisp-chat
Exec=AppRun
Icon=${ICON_NAME}
Terminal=true
Type=Application
Categories=Utility;
EOL

# Copy the binary
cp -v ./roswell/lisp-chat "$APPDIR/usr/bin/"

# Core system libraries that must come from the host OS (AppImage excludelist)
is_excluded_lib() {
    case "$1" in
        linux-vdso.so*|ld-linux*.so*|libc.so.*|libm.so.*|libdl.so.*|libpthread.so.*|librt.so.*|libresolv.so.*|libgcc_s.so.*|libstdc++.so.*)
            return 0
            ;;
        *)
            return 1
            ;;
    esac
}

# Resolve exact x86-64 shared library path for a given SONAME
resolve_lib_path() {
    local soname="$1"
    if [ -f "$soname" ]; then
        printf '%s\n' "$soname"
        return 0
    fi
    ldconfig -p | awk -v s="$soname" '$1 == s && $2 ~ /x86-64/ { print $NF; exit }'
}

# Discover foreign shared objects actually loaded by the Lisp client/TUI image
discover_foreign_libs() {
    local runner=()
    if command -v qlot >/dev/null 2>&1; then
        runner=(qlot exec ros)
    elif command -v ros >/dev/null 2>&1; then
        runner=(ros)
    else
        echo "Error: neither qlot nor ros found in PATH to inspect SBCL shared objects." >&2
        return 1
    fi

    "${runner[@]}" \
        -e '(sb-ext:disable-debugger)' \
        -e "(ql:quickload '(lisp-chat/client lisp-chat/tui) :silent t)" \
        -e '(dolist (o sb-sys:*shared-objects*) (let ((s (sb-alien::shared-object-namestring o))) (when (and s (plusp (length s))) (write-line s))))' \
        -e '(uiop:quit 0)'
}

declare -A BUNDLED_LIBS=()
declare -a LIB_QUEUE=()

echo "Inspecting foreign shared libraries loaded by SBCL..."
while IFS= read -r lib; do
    lib="${lib#"${lib%%[![:space:]]*}"}"
    lib="${lib%"${lib##*[![:space:]]}"}"
    if [ -n "$lib" ]; then
        LIB_QUEUE+=("$lib")
    fi
done < <(discover_foreign_libs)

if [ "${#LIB_QUEUE[@]}" -eq 0 ]; then
    echo "Error: no foreign shared libraries discovered from SBCL image." >&2
    exit 1
fi

# Bundle each required library (once, under its exact SONAME) and its non-system transitive deps
idx=0
while [ "$idx" -lt "${#LIB_QUEUE[@]}" ]; do
    entry="${LIB_QUEUE[$idx]}"
    idx=$((idx + 1))

    soname=$(basename "$entry")
    if is_excluded_lib "$soname" || [ -n "${BUNDLED_LIBS[$soname]+x}" ]; then
        continue
    fi

    lib_path=$(resolve_lib_path "$entry")
    if [ -z "$lib_path" ] || [ ! -f "$lib_path" ]; then
        echo "Error: required shared library '$entry' not found via ldconfig." >&2
        exit 1
    fi

    echo "Bundling $soname from $(readlink -f "$lib_path")"
    cp -L "$lib_path" "$APPDIR/usr/lib/$soname"
    BUNDLED_LIBS["$soname"]=1

    # Queue transitive dynamic dependencies of this library
    while IFS= read -r dep_line; do
        dep_token=$(awk '{ print $1 }' <<< "$dep_line")
        [ -z "$dep_token" ] && continue
        dep_soname=$(basename "$dep_token")
        dep_path=$(awk '$2 == "=>" && $3 != "not" { print $3 }' <<< "$dep_line")
        if is_excluded_lib "$dep_soname"; then
            continue
        fi
        if [ -n "${BUNDLED_LIBS[$dep_soname]+x}" ]; then
            continue
        fi
        if [ -n "$dep_path" ] && [ -f "$dep_path" ]; then
            LIB_QUEUE+=("$dep_soname")
        else
            echo "Error: unresolved transitive dependency '$dep_soname' required by '$soname'." >&2
            exit 1
        fi
    done < <(ldd "$lib_path")
done

echo "Bundled libraries in $APPDIR/usr/lib:"
ls -lh "$APPDIR/usr/lib"

# Create AppRun
cat > "$APPDIR/AppRun" <<EOL
#!/bin/sh
HERE=\$(dirname "\$(readlink -f "\${0}")")
export LD_LIBRARY_PATH="\${HERE}/usr/lib\${LD_LIBRARY_PATH:+:\$LD_LIBRARY_PATH}"
exec "\${HERE}/usr/bin/lisp-chat" "\$@"
EOL
chmod +x "$APPDIR/AppRun"

# Run appimagetool
"$APPIMAGE_TOOL_PATH" "$APPDIR"
