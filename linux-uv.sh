# Sourced only on Linux. Use the runner's signed Ubuntu indexes, without installation.
uvroot="$PWD/uv-local"
if [[ "$1" == deps ]]; then
  test ! -e "$uvroot" && test ! -L "$uvroot" || exit 1
  test ! -e uv.state && test ! -L uv.state || exit 1
  if pkg-config --exists libuv; then
    echo system > uv.state
  else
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
    echo local > uv.state
  fi
fi
test -f uv.state && test ! -L uv.state || exit 1
if [[ "$(cat uv.state)" == local ]]; then
  python3 -I - "$1" <<'PYTHON'
from pathlib import Path
import hashlib,sys
root=Path('uv-local')
if root.is_symlink() or not root.is_dir():
    sys.exit('BLOCKED uv-local')
records=[]
for path in sorted(root.rglob('*')):
    if path.is_symlink():
        target=path.resolve(strict=True)
        target.relative_to(root.resolve())
        if not target.is_file():
            sys.exit('BLOCKED link')
        records.append('link '+str(path)+' '+str(path.readlink()))
    elif path.is_file():
        records.append(hashlib.sha256(path.read_bytes()).hexdigest()+' '+str(path))
    elif not path.is_dir():
        sys.exit('BLOCKED type')
data=('\n'.join(records)+'\n').encode()
seal=Path('evidence/uv.sha256')
if sys.argv[1]=='deps':
    with seal.open('xb') as f:
        f.write(data)
if seal.is_symlink() or not records or seal.read_bytes()!=data:
    sys.exit('BLOCKED libuv integrity')
print('libuv verified',sys.argv[1],len(records),hashlib.sha256(data).hexdigest())
PYTHON
  pc=$(find "$uvroot/usr/lib" -name libuv.pc -type f)
  test -f "$pc"
  uvlib=$(dirname "$(dirname "$pc")")
  test -f "$uvroot/usr/include/uv.h"
  test -e "$uvlib/libuv.so"
  export PKG_CONFIG_PATH="$(dirname "$pc")${PKG_CONFIG_PATH:+:$PKG_CONFIG_PATH}"
  export PKG_CONFIG_LIBUV_PREFIX="$uvroot/usr"
  export CPATH="$uvroot/usr/include${CPATH:+:$CPATH}"
  export LIBRARY_PATH="$uvlib${LIBRARY_PATH:+:$LIBRARY_PATH}"
  export LD_LIBRARY_PATH="$uvlib${LD_LIBRARY_PATH:+:$LD_LIBRARY_PATH}"
else
  test "$(cat uv.state)" = system
  test ! -e "$uvroot" && test ! -L "$uvroot" && test ! -e evidence/uv.sha256 || exit 1
  pkg-config --exists libuv
fi
pkg-config --modversion libuv
pkg-config --cflags --libs libuv
