# Sourced only on Linux. Use the runner's signed Ubuntu indexes, without installation.
if ! pkg-config --exists libuv; then
  uvroot="$PWD/uv-local"
  mkdir "$uvroot"
  arch=$(dpkg --print-architecture)
  version=$(apt-cache policy libuv1-dev | awk '/Candidate:/ {print $2}')
  test -n "$version" && test "$version" != '(none)' || exit 1
  echo "$arch $version"
  (
    cd "$uvroot"
    apt-get download "libuv1-dev:$arch=$version"
    set -- ./*.deb
    test "$#" -eq 1
    sha256sum "$1"
    test "$(dpkg-deb -f "$1" Architecture)" = "$arch"
    dpkg-deb -x "$1" .
  )
  pc=$(find "$uvroot/usr/lib" -name libuv.pc -type f)
  test -f "$pc"
  uvlib=$(dirname "$(dirname "$pc")")
  if [[ ! -e "$uvlib/libuv.so" ]]; then
    (
      cd "$uvroot"
      runtime=$(dpkg-deb -f ./*dev*.deb Depends | grep -oE 'libuv1(t64)? ' | head -1 | tr -d ' ')
      case "$runtime" in libuv1|libuv1t64) ;; *) exit 1;; esac
      apt-get download "$runtime:$arch=$version"
      for pkg in ./libuv1_*.deb ./libuv1t64_*.deb; do
        if [[ -f "$pkg" ]]; then
          sha256sum "$pkg"
          test "$(dpkg-deb -f "$pkg" Architecture)" = "$arch"
          test "$(dpkg-deb -f "$pkg" Version)" = "$version"
          dpkg-deb -x "$pkg" .
        fi
      done
    )
  fi
  test -f "$uvroot/usr/include/uv.h"
  test -e "$uvlib/libuv.so"
  export PKG_CONFIG_PATH="$(dirname "$pc")${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
  export PKG_CONFIG_LIBUV_PREFIX="$uvroot/usr"
  export CPATH="$uvroot/usr/include${CPATH:+:$CPATH}"
  export LIBRARY_PATH="$uvlib${LIBRARY_PATH:+:$LIBRARY_PATH}"
  export LD_LIBRARY_PATH="$uvlib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
fi
pkg-config --modversion libuv
pkg-config --cflags --libs libuv
