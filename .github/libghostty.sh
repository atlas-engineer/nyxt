#!/bin/sh
# SPDX-FileCopyrightText: Atlas Engineer LLC
# SPDX-License-Identifier: BSD-3-Clause

# Build libghostty-vt 1.0.2 into PREFIX/lib.
#
# The release packages dlopen this library. It is not part of the Lisp
# build, and Linux has no shared-library download, so each package builds
# it here. The result only links libc and libm.
#
# PREFIX is the first argument. It defaults to build/libghostty.

set -eu

version=1.0.2
zig_version=0.17.1
source_sha=1dcafa8a3357f3a6bbf4f2696e61de611400c5469518716793dfffd35f008b3e
deps_sha=c56156dbea82fdf71f13bf0d704cdf4393b6a04208d7f9691e0d7f60c7f9ca4d

root=$(CDPATH= cd -- "$(dirname "$0")/.." && pwd)
prefix=${1:-$root/build/libghostty}

case $(uname -s)-$(uname -m) in
    Linux-x86_64)
        zig_target=x86_64-linux
        zig_sha=3581863e3cbcfd0fce0efc682ce7e9e93da96668a977791d356a26d2a7e9b17a
        soname=libghostty-vt.so.1
        ;;
    Linux-aarch64)
        zig_target=aarch64-linux
        zig_sha=a1546d5646eb184437918d6635ca6b762a0e889eac09cef720ee7a1ed3fe7795
        soname=libghostty-vt.so.1
        ;;
    Darwin-arm64)
        zig_target=aarch64-macos
        zig_sha=75f1bc7a1e9852f17ec9a0c1895f767c4ec56d46bc8a834920eece1d0359dd8d
        soname=libghostty-vt.1.dylib
        ;;
    *)
        printf '%s\n' "libghostty-vt is not built for $(uname -s) $(uname -m)." >&2
        exit 1
        ;;
esac

if [ -f "$prefix/lib/$soname" ] && [ ! -L "$prefix/lib/$soname" ]; then
    printf '%s\n' "Using $prefix/lib/$soname"
    exit 0
fi

# Build outside the Nyxt checkout. Zig reads git tags from the build
# directory, and a Nyxt version tag makes that check panic.
work=${LIBGHOSTTY_WORK:-${TMPDIR:-/tmp}/nyxt-libghostty-src}
mkdir -p "$work" "$prefix"
# macOS TMPDIR is a symlink to /private. Zig then builds a relative path
# that cannot find the helper it just compiled.
work=$(CDPATH= cd -- "$work" && pwd -P)

sha256_file() {
    if command -v sha256sum >/dev/null 2>&1; then
        sha256sum "$1" | awk '{ print $1 }'
    else
        shasum -a 256 "$1" | awk '{ print $1 }'
    fi
}

fetch() {
    url=$1
    dest=$2
    sum=$3
    if [ -f "$dest" ]; then
        got=$(sha256_file "$dest")
        if [ "$got" != "$sum" ]; then
            rm -f "$dest"
        fi
    fi
    if [ ! -f "$dest" ]; then
        curl -fL --retry 3 -o "$dest" "$url"
    fi
    got=$(sha256_file "$dest")
    if [ "$got" != "$sum" ]; then
        printf '%s\n' "Checksum mismatch for $dest" >&2
        printf '%s\n' "expected $sum" >&2
        printf '%s\n' "got      $got" >&2
        exit 1
    fi
}

resolve_path() {
    path=$1
    while [ -L "$path" ]; do
        dir=$(CDPATH= cd -- "$(dirname "$path")" && pwd)
        target=$(readlink "$path")
        case $target in
            /*) path=$target ;;
            *) path=$dir/$target ;;
        esac
    done
    dir=$(CDPATH= cd -- "$(dirname "$path")" && pwd)
    printf '%s\n' "$dir/$(basename "$path")"
}

zig_archive=$work/zig-${zig_target}-${zig_version}.tar.xz
source_archive=$work/libghostty-vt-${version}.tar.gz
deps_archive=$work/libghostty-vt-${version}-deps.tar.gz

fetch "https://ziglang.org/download/${zig_version}/zig-${zig_target}-${zig_version}.tar.xz" \
    "$zig_archive" "$zig_sha"
fetch "https://release.files.ghostty.org/libghostty-vt/${version}/libghostty-vt-${version}.tar.gz" \
    "$source_archive" "$source_sha"
fetch "https://release.files.ghostty.org/libghostty-vt/${version}/libghostty-vt-${version}-deps.tar.gz" \
    "$deps_archive" "$deps_sha"

zig_dir=$work/zig-${zig_target}-${zig_version}
source_dir=$work/libghostty-vt-${version}
deps_dir=$work/libghostty-vt-${version}-deps
if [ ! -x "$zig_dir/zig" ]; then
    tar -xf "$zig_archive" -C "$work"
fi
if [ ! -f "$source_dir/build.zig" ]; then
    tar -xf "$source_archive" -C "$work"
fi
if [ ! -d "$deps_dir" ]; then
    tar -xf "$deps_archive" -C "$work"
fi

cache=$(mktemp -d)
trap 'rm -rf "$cache"' EXIT
(
    cd "$source_dir"
    ZIG_GLOBAL_CACHE_DIR=$cache \
        "$zig_dir/zig" build \
        --prefix "$prefix" \
        --system "$deps_dir" \
        -Doptimize=ReleaseFast \
        -Dcpu=baseline
)

if [ ! -e "$prefix/lib/$soname" ]; then
    printf '%s\n' "zig build did not install $prefix/lib/$soname" >&2
    exit 1
fi
real=$(resolve_path "$prefix/lib/$soname")
bundled=$prefix/lib/.bundled-$soname
cp -f "$real" "$bundled"
chmod 755 "$bundled"
rm -f "$prefix/lib/$soname"
mv "$bundled" "$prefix/lib/$soname"

case $(uname -s) in
    Linux)
        if ldd "$prefix/lib/$soname" | grep -E 'not found|undefined symbol'; then
            printf '%s\n' "libghostty-vt is missing a library." >&2
            exit 1
        fi
        ;;
esac

printf '%s\n' "Built $prefix/lib/$soname"
