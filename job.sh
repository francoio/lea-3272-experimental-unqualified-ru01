set -euo pipefail
mkdir -p evidence lib
exec > >(tee evidence/session.log) 2>&1
export R_LIBS_USER="$PWD/lib"
Rscript --vanilla -e 'stopifnot(getRversion()=="4.6.2"); install.packages("zip",repos="https://cloud.r-project.org",lib=Sys.getenv("R_LIBS_USER")); stopifnot(packageVersion("zip")=="3.0.2")'
R CMD INSTALL --library="$PWD/lib" src
Rscript --vanilla -e 'stopifnot(normalizePath(dirname(find.package("LEA")))==normalizePath("lib"));print(sessionInfo())'
touch evidence/installed
rc=0
probe() {
  local name=$1
  shift
  if "$@" > "evidence/$name.log" 2>&1; then
    echo "$name EXECUTED"
  else
    echo "$name BLOCKED_OR_ERROR status=$?"
    rc=1
  fi
}
if [[ "$RUNNER_OS" != macOS ]]; then
  if root=$(Rscript --vanilla -e 'cat(dirname(tempdir()))'); then
    probe default Rscript --vanilla sondes.R acces src evidence "$root"
  else
    echo 'BLOCKED default'
    rc=1
  fi
  second="$PWD/control"
  if [[ "$RUNNER_OS" == Linux ]]; then
    df -T /tmp /dev/shm || true
    second=/dev/shm/ru02
  fi
  if mkdir "$second"; then
    probe control Rscript --vanilla sondes.R acces src evidence "$second" control
  else
    echo 'BLOCKED control'
    rc=1
  fi
fi
if [[ "$RUNNER_ARCH" == ARM64 || "$RUNNER_OS" == macOS ]]; then
  probe trace Rscript --vanilla sondes.R trace src evidence
  probe exact "$(command -v python3 || command -v python)" exact.py evidence
fi
if [[ "$RUNNER_ARCH" == X64 ]]; then
  probe spectre Rscript --vanilla sondes.R spectre src evidence
fi
exit "$rc"
