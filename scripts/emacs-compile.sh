#!/usr/bin/env bash
#
# Usage: emacs-compile.sh [--clean] [SOURCE_DIR]
#
# Build and install Emacs from SOURCE_DIR (default: $EMACS_SRC_DIR, or
# ~/opt/emacs).  --clean runs 'make distclean' first for a full rebuild.
# The build log is written to SOURCE_DIR/build.log.

set -euxo pipefail

clean=false
src_dir="${EMACS_SRC_DIR:-$HOME/opt/emacs}"

for arg in "$@"; do
  case "$arg" in
    --clean) clean=true ;;
    -*) echo "unknown option: $arg" >&2; exit 1 ;;
    *) src_dir="$arg" ;;
  esac
done

cd "$src_dir"

if [ ! -f src/emacs.c ]; then
  echo "$src_dir does not look like an Emacs source tree" >&2
  exit 1
fi

log="$PWD/build.log"
: > "$log"

configure_flags=(
  --without-x
  --with-pgtk
  --with-toolkit-scroll-bars
  --with-cairo
  --without-xft
  --with-harfbuzz
  --without-libotf
  --with-gnutls
  --without-xdbe
  --without-xim
  --without-gpm
  --disable-gc-mark-trace
  --enable-link-time-optimization
  --with-gsettings
  --with-modules
  --with-threads
  --with-libgmp
  --with-xml2
  --with-tree-sitter
  --with-zlib
  --without-included-regex
  --with-native-compilation
  --with-file-notification=inotify
  --without-compress-install
)

jobs=$(getconf _NPROCESSORS_ONLN)

./autogen.sh 2>&1 | tee -a "$log"

if $clean && [ -f Makefile ]; then
  make distclean 2>&1 | tee -a "$log"
fi

./configure "${configure_flags[@]}" 2>&1 | tee -a "$log"

make -j"$jobs" 2>&1 | tee -a "$log"

make install-strip 2>&1 | tee -a "$log"
