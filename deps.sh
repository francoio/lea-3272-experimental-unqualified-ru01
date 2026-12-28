set -euo pipefail
mkdir -p evidence lib work
exec > >(tee "evidence/$1.log") 2>&1
mark() { echo "$1 $2" | tee -a evidence/status; }
export R_LIBS_USER="$(Rscript --vanilla -e 'cat(normalizePath("lib",winslash="/"))')"
export TMP="$PWD/work" TEMP="$PWD/work" TMPDIR="$PWD/work"
if [[ "$RUNNER_OS" == Windows ]]; then
  export TMP="$(cygpath -m "$TMP")"
  export TEMP="$TMP" TMPDIR="$TMP"
fi
Rscript --vanilla -e 'stopifnot(getRversion()=="4.6.2");print(sessionInfo());print(tempdir());print(Sys.which(c("pdflatex","bibtex","make","gcc")))'
if [[ "$1" == observe ]]; then
  uname -a
  if [[ "$RUNNER_OS" == Linux ]]; then
    python volume.py
    df -T . /tmp
    stat work
    if command -v getfacl; then getfacl work; fi
    if command -v getfattr; then getfattr -m - work; fi
  elif [[ "$RUNNER_OS" == Windows ]]; then
    winroot=$(cygpath -u "${SYSTEMROOT:-${SystemRoot:?missing Windows root}}")
    native="$winroot/System32/whoami.exe"
    shell="$winroot/System32/WindowsPowerShell/v1.0/powershell.exe"
    test -f "$native" && test -f "$shell" || exit 1
    MSYS2_ARG_CONV_EXCL='*' "$native" /groups
    "$shell" -NoProfile -NonInteractive -Command '
      $ErrorActionPreference="Stop"
      $tokens=$null
      $errors=$null
      [void][System.Management.Automation.Language.Parser]::ParseFile(
        (Resolve-Path -LiteralPath ./admission.ps1).Path,[ref]$tokens,[ref]$errors)
      if ($errors.Count -gt 0) { throw "Invalid admission.ps1 syntax" }
      Get-Acl -LiteralPath ./work | Format-List Owner,Sddl'
  else
    diskutil info "$PWD" || df .
    ls -ldeO work
  fi
  Rscript --vanilla -e 'd<-tempdir();print(file.info(d));stopifnot(file.access(d,7)==0);p<-tempfile();stopifnot(dir.create(p));print(p)'
  exit 0
fi
if [[ "$RUNNER_OS" == Linux ]]; then
  source ./linux-uv.sh
fi
if [[ "$1" == deps ]]; then
  curl -fsSL https://cran.r-project.org/src/contrib/zip_3.0.2.tar.gz -o zip.tar.gz || curl -fsSL https://cran.r-project.org/src/contrib/Archive/zip/zip_3.0.2.tar.gz -o zip.tar.gz
  echo '5bf37e5ad4cf4cc3d191b4479e7b53336afd9250e5b9f10272e7b4a4b5cc88b7  zip.tar.gz' | sha256sum -c -
  if ! Rscript --vanilla -e 'stopifnot(as.character(packageVersion("zip"))=="3.0.2",normalizePath(dirname(find.package("zip")))==normalizePath("lib"))'; then
    R CMD INSTALL --library="$R_LIBS_USER" zip.tar.gz
  fi
  Rscript --vanilla -e 'library(zip);stopifnot(packageVersion("zip")=="3.0.2");print(getLoadedDLLs()[["zip"]][["path"]]);print(sessionInfo())'
  exit 0
fi
