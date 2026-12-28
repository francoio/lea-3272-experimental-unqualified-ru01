set -euo pipefail
export R_LIBS_USER="$(Rscript --vanilla -e 'cat(normalizePath("lib",winslash="/",mustWork=TRUE))')"
export TMP="$(cygpath -m "$PWD/work")" TEMP TMPDIR
export TEMP="$TMP" TMPDIR="$TMP"
pkg=package/LEA_3.27.2.tar.gz
(cd package && sha256sum -c SHA256SUMS)
rc=0
mkdir manual
tar -xzf "$pkg" -C manual
(
 cd manual
 R CMD Rd2pdf --no-clean --output=manual.pdf LEA
) > evidence/manual.txt 2>&1 || rc=1
find manual work -type f -name '*.log' -exec grep -i -m1 -A5 -E '^!|^.*:[0-9]+: .*error|^.*: fatal error' {} \; > evidence/tex-first.txt
if R CMD INSTALL --library="$R_LIBS_USER" "$pkg" > evidence/install.txt 2>&1; then
 Rscript --vanilla stage.R > evidence/stage.txt 2>&1 || rc=1
else
 rc=1
fi
exit "$rc"
