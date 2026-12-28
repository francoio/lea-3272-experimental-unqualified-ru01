set -euo pipefail
mkdir -p evidence lib
exec > >(tee evidence/session.log) 2>&1
export R_LIBS_USER="$(cygpath -m "$PWD/lib")"
Rscript --vanilla -e 'stopifnot(getRversion()=="4.6.2"); install.packages("zip",repos="https://cloud.r-project.org",lib=Sys.getenv("R_LIBS_USER")); stopifnot(packageVersion("zip")=="3.0.2")'
R CMD INSTALL --library="$R_LIBS_USER" authenticated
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
if [[ "$RUNNER_OS" == Windows ]]; then
  if root=$(Rscript --vanilla -e 'cat(dirname(tempdir()))'); then
    probe default Rscript --vanilla sondes.R acces authenticated evidence "$root"
  else
    echo 'BLOCKED default'
    rc=1
  fi
  second="$(cygpath -m "$PWD/control")"
  if mkdir "$second"; then
    probe control Rscript --vanilla sondes.R acces authenticated evidence "$second" control
  else
    echo 'BLOCKED control'
    rc=1
  fi
fi
if [[ "$RUNNER_ARCH" == ARM64 ]]; then
  probe trace Rscript --vanilla sondes.R trace authenticated evidence
  probe exact "$(command -v python3 || command -v python)" exact.py evidence
fi
if [[ "$RUNNER_ARCH" == X64 ]]; then
  probe spectre Rscript --vanilla sondes.R spectre authenticated evidence
fi
exit "$rc"
