#!/bin/sh
# SPDX-FileCopyrightText: Atlas Engineer LLC
# SPDX-License-Identifier: BSD-3-Clause

# Build the CEF Nyxt binary and pack it as an AppImage.
#
# The image layout follows the earlier AppDir:
#
#   AppDir/AppRun
#   AppDir/nyxt.desktop
#   AppDir/nyxt.png
#   AppDir/usr/bin/nyxt
#   AppDir/usr/bin/libcl-clipboard.so
#   AppDir/usr/lib/libghostty-vt.so.1
#   AppDir/usr/lib/                 Lisp shared libraries
#   AppDir/usr/lib/cef/             libcl-cef, the helper, and CEF resources
#
# CEF_ROOT may point at an unpacked CEF binary distribution (the directory
# that contains include/, Release/, and cmake/). When unset, this downloads
# the CEF 150 build from the atlas-engineer/cef release.

set -eu

root=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
cd "$root"

CEF_VERSION="${CEF_VERSION:-150.0.22+gc1a097e+chromium-150.0.7871.256}"
CEF_SHA1="${CEF_SHA1:-b5192c775fa39f42f2972c93c5339ffc58139c23}"
jobs=$(nproc 2>/dev/null || echo 2)
export CMAKE_BUILD_PARALLEL_LEVEL="$jobs"

if [ -z "${CEF_ROOT:-}" ]; then
    name="cef_binary_${CEF_VERSION}_linux64_minimal"
    archive="$root/build/appimage/${name}.tar.bz2"
    mkdir -p "$root/build/appimage"
    if [ ! -f "$archive" ]; then
        tag=$(printf '%s' "$CEF_VERSION" | sed 's/+/%2B/g')
        file=$(printf '%s' "${name}.tar.bz2" | sed 's/+/%2B/g')
        curl -fL --retry 3 -o "$archive" \
            "https://github.com/atlas-engineer/cef/releases/download/${tag}/${file}"
    fi
    echo "$CEF_SHA1  $archive" | sha1sum -c -
    tar -xjf "$archive" -C "$root/build/appimage"
    CEF_ROOT="$root/build/appimage/$name"
fi

ghostty_rel=$(awk -F', ' '$1 == "cl-libghostty" { print $3; exit }' ocicl.csv)
ghostty_dir="$root/ocicl/$(dirname "$ghostty_rel")"
sh "$ghostty_dir/libghostty.sh"
make NYXT_RENDERER=cef CEF_ROOT="$CEF_ROOT" nyxt

stage="$root/build/appimage/AppDir"
rm -rf "$stage"
mkdir -p "$stage/usr/bin" "$stage/usr/lib/cef"

cef_rel=$(awk -F', ' '$1 == "cl-cef" { print $3; exit }' ocicl.csv)
cef_build="$root/ocicl/$(dirname "$cef_rel")/build"
clipboard_rel=$(awk -F', ' '$1 == "cl-clipboard" { print $3; exit }' ocicl.csv)
clipboard_dir="$root/ocicl/$(dirname "$clipboard_rel")"

install -m 755 "$root/nyxt" "$stage/usr/bin/nyxt"
if [ ! -f "$clipboard_dir/libcl-clipboard.so" ]; then
    printf '%s\n' "libcl-clipboard.so is missing from $clipboard_dir" >&2
    exit 1
fi
install -m 755 "$clipboard_dir/libcl-clipboard.so" "$stage/usr/bin/libcl-clipboard.so"
ghostty_lib=$ghostty_dir/libghostty-vt.so.1
if [ ! -f "$ghostty_lib" ] || [ -L "$ghostty_lib" ]; then
    printf '%s\n' "libghostty-vt.so.1 is missing from $ghostty_lib" >&2
    exit 1
fi
install -m 755 "$ghostty_lib" "$stage/usr/lib/libghostty-vt.so.1"

for name in \
    libcl-cef.so \
    cl-cef-helper \
    chrome-sandbox \
    libcef.so \
    libEGL.so \
    libGLESv2.so \
    libvk_swiftshader.so \
    libvulkan.so.1 \
    v8_context_snapshot.bin \
    vk_swiftshader_icd.json \
    chrome_100_percent.pak \
    chrome_200_percent.pak \
    resources.pak \
    icudtl.dat
do
    if [ ! -f "$cef_build/$name" ]; then
        printf '%s\n' "CEF runtime file $name is missing from $cef_build" >&2
        exit 1
    fi
    cp -f "$cef_build/$name" "$stage/usr/lib/cef/$name"
done
chmod 755 "$stage/usr/lib/cef/cl-cef-helper" "$stage/usr/lib/cef/chrome-sandbox"
cp -a "$cef_build/locales" "$stage/usr/lib/cef/locales"

# CFFI loads these by file name. Copy the real object and the name it asks for.
# Leave glibc, GTK, and the rest of the desktop stack on the host: libcef.so
# is linked against those, and a second copy on LD_LIBRARY_PATH breaks it.
ldconfig_bin() {
    if command -v ldconfig >/dev/null 2>&1; then
        command -v ldconfig
        return 0
    fi
    for candidate in /sbin/ldconfig /usr/sbin/ldconfig; do
        if [ -x "$candidate" ]; then
            printf '%s\n' "$candidate"
            return 0
        fi
    done
    return 1
}

elf_class() {
    od -An -t u1 -j 4 -N 1 "$1" | tr -d ' \n'
}

find_lib() {
    name=$1
    found=""
    if ldconfig=$(ldconfig_bin); then
        found=$("$ldconfig" -p | awk -v name="$name" '
            $1 == name && index($0, "x86-64") && index($0, "hwcap") == 0 {
                print $NF
                exit
            }')
        if [ -z "$found" ]; then
            found=$("$ldconfig" -p | awk -v name="$name" '
                $1 == name && index($0, "x86-64") {
                    print $NF
                    exit
                }')
        fi
    fi
    if [ -z "$found" ]; then
        for dir in /lib64 /usr/lib64 \
            /lib/x86_64-linux-gnu /usr/lib/x86_64-linux-gnu \
            /lib /usr/lib
        do
            if [ -e "$dir/$name" ] && [ "$(elf_class "$dir/$name")" = "2" ]; then
                found=$dir/$name
                break
            fi
        done
    fi
    if [ -z "$found" ]; then
        printf '%s\n' "Could not find a 64-bit shared library $name" >&2
        return 1
    fi
    printf '%s\n' "$found"
}

install_lib() {
    name=$1
    path=$(find_lib "$name")
    real=$(readlink -f "$path")
    if [ "$(elf_class "$real")" != "2" ]; then
        printf '%s\n' "Refusing to ship $name from $real: not a 64-bit ELF." >&2
        return 1
    fi
    base=$(basename "$real")
    cp -f "$real" "$stage/usr/lib/$base"
    if [ "$base" != "$name" ]; then
        ln -sfn "$base" "$stage/usr/lib/$name"
    fi
}

install_lib libssl.so.3
install_lib libcrypto.so.3
install_lib libsqlite3.so.0

ca_bundle=""
for bundle in \
    /etc/ssl/certs/ca-certificates.crt \
    /etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem \
    /etc/pki/tls/certs/ca-bundle.crt \
    /etc/ssl/ca-bundle.pem \
    /etc/ssl/cert.pem
do
    if [ -f "$bundle" ]; then
        ca_bundle=$bundle
        break
    fi
done
if [ -z "$ca_bundle" ]; then
    printf '%s\n' "Could not find a CA bundle to ship with the AppImage." >&2
    exit 1
fi
mkdir -p "$stage/usr/ssl"
cp -f "$ca_bundle" "$stage/usr/ssl/cert.pem"
install_lib libfixposix.so
install_lib libenchant-2.so

cp "$root/assets/nyxt.desktop" "$stage/nyxt.desktop"
chmod 755 "$stage/nyxt.desktop"
cp "$root/assets/icons/nyxt_256x256.png" "$stage/nyxt.png"
cp "$root/assets/icons/nyxt_256x256.png" "$stage/.DirIcon"

cat > "$stage/AppRun" <<'EOF'
#!/bin/sh
set -eu
here=$(CDPATH= cd -- "$(dirname "$0")" && pwd)
export APPDIR="${APPDIR:-$here}"
if [ -n "${ARGV0:-}" ]; then
    export APPIMAGE_PATH=$(readlink -f "$ARGV0")
elif [ -n "${APPIMAGE:-}" ]; then
    export APPIMAGE_PATH=$(readlink -f "$APPIMAGE")
else
    export APPIMAGE_PATH=$APPDIR
fi
export LD_LIBRARY_PATH="$APPDIR/usr/lib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
export CL_CEF_LIBRARY="$APPDIR/usr/lib/cef/libcl-cef.so"
export CL_CLIPBOARD_LIBRARY="$APPDIR/usr/bin/libcl-clipboard.so"
export LIBGHOSTTY_VT="$APPDIR/usr/lib/libghostty-vt.so.1"
if [ -z "${SSL_CERT_FILE:-}" ]; then
    for bundle in \
        /etc/ssl/certs/ca-certificates.crt \
        /etc/pki/ca-trust/extracted/pem/tls-ca-bundle.pem \
        /etc/pki/tls/certs/ca-bundle.crt \
        /etc/ssl/ca-bundle.pem \
        /etc/ssl/cert.pem \
        "$here/usr/ssl/cert.pem"
    do
        if [ -f "$bundle" ]; then
            export SSL_CERT_FILE="$bundle"
            break
        fi
    done
fi
exec "$APPDIR/usr/bin/nyxt" "$@"
EOF
chmod 755 "$stage/AppRun"

tool="$root/build/appimage/appimagetool-x86_64.AppImage"
if [ ! -x "$tool" ]; then
    curl -fL --retry 3 -o "$tool" \
        "https://github.com/AppImage/appimagetool/releases/download/continuous/appimagetool-x86_64.AppImage"
    chmod 755 "$tool"
fi

output="$root/build/appimage/Nyxt-x86_64.AppImage"
rm -f "$output"
ARCH=x86_64 NO_APPSTREAM=1 "$tool" --appimage-extract-and-run "$stage" "$output"
chmod 755 "$output"
printf '%s\n' "Wrote $output"
