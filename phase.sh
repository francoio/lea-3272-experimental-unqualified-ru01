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
  Rscript --vanilla -e 'repo <- if(.Platform$OS.type=="unix" && Sys.info()[["sysname"]]=="Linux") getOption("repos")[["CRAN"]] else "https://cloud.r-project.org"; if(!length(repo) || !startsWith(repo,"https://")) repo <- "https://cloud.r-project.org"; print(repo);for(p in c("knitr","testthat")) if(!requireNamespace(p,quietly=TRUE)) install.packages(p,repos=repo);stopifnot(requireNamespace("testthat"),requireNamespace("knitr"))'
  if ! Rscript --vanilla -e 'stopifnot(as.character(packageVersion("zip"))=="3.0.2",normalizePath(dirname(find.package("zip")))==normalizePath("lib"))'; then
    R CMD INSTALL --library="$R_LIBS_USER" zip.tar.gz
  fi
  Rscript --vanilla -e 'library(zip);stopifnot(packageVersion("zip")=="3.0.2");print(getLoadedDLLs()[["zip"]][["path"]]);print(sessionInfo())'
  bash prereq.sh
  exit 0
fi
if [[ "$1" == build ]]; then
  if ! Rscript --vanilla -e 'quit(status=as.integer(!requireNamespace("BiocCheck",quietly=TRUE)))'; then
    Rscript --vanilla -e 'install.packages("BiocManager",repos="https://cloud.r-project.org");BiocManager::install("BiocCheck",ask=FALSE,update=FALSE)'
  fi
  Rscript --vanilla -e 'stopifnot(requireNamespace("BiocCheck"));print(packageVersion("BiocCheck"))'

  cp -R authenticated LEA
  python volume.py
  R CMD build LEA
  tar tzf LEA_3.27.2.tar.gz > evidence/members.txt
  tar xOzf LEA_3.27.2.tar.gz LEA/inst/doc/LEA.pdf > evidence/LEA.pdf
  python -c 'from pathlib import Path;b=Path("evidence/LEA.pdf").read_bytes();assert b.startswith(b"%PDF") and b"%%EOF" in b[-1024:]'
  mkdir package
  cp LEA_3.27.2.tar.gz package/
  cd package
  sha256sum LEA_3.27.2.tar.gz > SHA256SUMS
  cat SHA256SUMS
  exit 0
fi
if [[ "$1" == bioc ]]; then
  Rscript --vanilla -e 'BiocCheck::BiocCheck("package/LEA_3.27.2.tar.gz")' > evidence/bioc.log 2>&1
  exit 0
fi
cd package
sha256sum -c SHA256SUMS
cd ..
pkg=package/LEA_3.27.2.tar.gz
if [[ "$1" == check ]]; then
  R CMD check "$pkg"
  exit 0
fi
R CMD INSTALL --library="$R_LIBS_USER" "$pkg"
Rscript --vanilla -e 'library(LEA);stopifnot(as.character(packageVersion("LEA"))=="3.27.2",normalizePath(dirname(find.package("LEA")))==normalizePath("lib"));print(sessionInfo())'
rc=0
for place in default user; do
  for kind in pca snmf; do
    label="$place-$kind"
    root="$PWD/work"
    if [[ "$place" == default ]]; then root="$ORIGINAL_TEMP"; fi
    if ! folder=$(mktemp -d "$root/RU03-XXXXXXXX"); then mark "$label" BLOCKED; rc=1; continue; fi
    echo "$folder"
    if [[ "$RUNNER_OS" == Windows ]]; then
      folder=$(cygpath -m "$folder")
      if [[ "$place" == user ]] && ! powershell.exe -NoProfile -File admission.ps1 "$folder"; then mark "$label" BLOCKED; rc=1; continue; fi
    fi
    echo RU03 > "$folder/neighbor"
    if Rscript --vanilla ordinary.R "$folder" write "$kind" && Rscript --vanilla ordinary.R "$folder" read "$kind" && grep -qx RU03 "$folder/neighbor"; then
      mark "$label" PASS
    else
      mark "$label" FAIL
      rc=1
    fi
  done
done
exit "$rc"
