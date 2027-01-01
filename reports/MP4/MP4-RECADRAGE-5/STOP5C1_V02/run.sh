set -euo pipefail
test "$(id -u)" -ne 0
runner_arch=X64
echo "expected=$EXPECTED_ARCH runner=$RUNNER_ARCH kernel=$(uname -sm)"
test "$RUNNER_ARCH" = "$runner_arch"
test "$(uname -sm)" = "Linux $EXPECTED_ARCH"
root=$(mktemp -d "$HOME/lea.XXXXXXXX")
cd "$root"
export R_LIBS_USER="$root/lib" TMPDIR="$root/tmp"
mkdir lib tmp source lfmm snmf pca import
id
uname -a
cat /etc/os-release
umask
findmnt -T "$root"
stat -f -c '%T %i' .
getfacl -p . || {
  echo "ACL_PRECONDITION_FAILED getfacl" >&2
  exit 1
}
base="$GITHUB_WORKSPACE/scripts/MP4"
protocol="$base/MP4-RECADRAGE-4"
candidate="$base/MP4-RECADRAGE-3/V2/RE3-WIN-FUNCTIONAL-05/LEA_CB2C.zip"
echo "66f26ab23489fcd8291c0f92186bb900eabdaeb47d9ec1a2896f56e5a00e0015  $candidate" | sha256sum -c -
unzip -q "$candidate" -d source
floor="$GITHUB_WORKSPACE/$PROTOCOL/floor.R"
Rscript --vanilla "$floor" version
R RHOME
R CMD config CC
R CMD config CFLAGS
include=$(Rscript --vanilla -e 'cat(R.home("include"))')
sha256sum "$(command -v R)" "$(command -v Rscript)" "$(R RHOME)/bin/exec/R" "$include"/{R.h,Rinternals.h,Rversion.h,R_ext/{Utils,Random,Rdynload}.h}
grep -En 'R_UnwindProtect|R_ToplevelExec|R_CheckUserInterrupt|GetRNGstate|PutRNGstate|unif_rand|R_registerRoutines|R_useDynamicSymbols' "$include"/{Rinternals.h,R_ext/{Utils,Random,Rdynload}.h}
for symbol in R_UnwindProtect R_ToplevelExec R_CheckUserInterrupt GetRNGstate PutRNGstate unif_rand R_registerRoutines R_useDynamicSymbols R_alloc R_FINITE Rf_error Rprintf
do
  grep -rw --include='*.h' "$symbol" "$include"
done
echo "phase=dependencies"
Rscript --vanilla -e 'install.packages(c("testthat","knitr"),repos="https://cloud.r-project.org")'
Rscript --vanilla -e 'stopifnot(requireNamespace("testthat"),requireNamespace("cli"),file.exists(system.file("include/cli/progress.h",package="cli")))'
cp "$GITHUB_WORKSPACE/reports/MP3.6/STOP2_PREREQUISITE_BLOCKED/zip_3.0.2.tar.gz" zip.tar.gz
Rscript --vanilla -e '
  for (pkg in c("testthat", "cli", "knitr")) {
    path <- normalizePath(getNamespaceInfo(loadNamespace(pkg), "path"))
    cat(pkg, "version", as.character(getNamespaceVersion(pkg)), "path", path, "\n")
    if (pkg == "knitr") {
      print(packageDescription(pkg, lib.loc=dirname(path),
                               fields=c("Package","Version","Repository","Built")))
      stopifnot(system2("sha256sum", shQuote(file.path(path, "DESCRIPTION"))) == 0L)
    }
  }
'
echo "5bf37e5ad4cf4cc3d191b4479e7b53336afd9250e5b9f10272e7b4a4b5cc88b7  zip.tar.gz" | sha256sum -c -
echo phase=zip
R CMD INSTALL -l lib zip.tar.gz
echo phase=build
R CMD build --no-build-vignettes source
sha256sum LEA_3.27.2.tar.gz
echo phase=install
R CMD INSTALL -l lib LEA_3.27.2.tar.gz
echo phase=load
Rscript --vanilla "$floor" load
sha256sum lib/{LEA,zip}/libs/*.so
ldd lib/LEA/libs/LEA.so
Rscript --vanilla "$protocol/A.R"
for action in lfmm-new lfmm-continue lfmm-reload snmf-new snmf-continue snmf-reload pca-new pca-reload zip-export zip-import
do
  echo "phase=$action"
  family=${action%-*}
  if [[ $family == zip ]]; then family=snmf; fi
  Rscript --vanilla "$protocol/C.R" "$action" "$root/$family" source/tests/testthat/fixtures/native-seed
done
echo phase=POSIX
Rscript --vanilla "$protocol/V02/corrigendum/D.R"
echo phase=RNG
Rscript --vanilla "$floor" rng
echo H07_OBSERVATIONS_COMPLETE
