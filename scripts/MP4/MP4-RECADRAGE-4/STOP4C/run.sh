set -euo pipefail
test "$(id -u)" -ne 0
case "$EXPECTED_ARCH" in
  x86_64) runner_arch=X64 ;;
  aarch64) runner_arch=ARM64 ;;
  *) exit 1 ;;
esac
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
Rscript --vanilla -e 'print(R.version); stopifnot(getRversion()=="4.6.1", R.version$arch==Sys.getenv("EXPECTED_ARCH"))'
Rscript --vanilla -e 'install.packages("testthat",repos="https://cloud.r-project.org")'
Rscript --vanilla -e 'stopifnot(requireNamespace("testthat"),requireNamespace("cli"),file.exists(system.file("include/cli/progress.h",package="cli")))'
cp "$GITHUB_WORKSPACE/reports/MP3.6/STOP2_PREREQUISITE_BLOCKED/zip_3.0.2.tar.gz" zip.tar.gz
Rscript --vanilla -e '
  for (pkg in c("testthat", "cli")) {
    path <- normalizePath(getNamespaceInfo(loadNamespace(pkg), "path"))
    cat(pkg, "version", as.character(getNamespaceVersion(pkg)), "path", path, "\n")
  }
'
echo "5bf37e5ad4cf4cc3d191b4479e7b53336afd9250e5b9f10272e7b4a4b5cc88b7  zip.tar.gz" | sha256sum -c -
R CMD INSTALL -l lib zip.tar.gz
R CMD INSTALL -l lib source
Rscript --vanilla "$protocol/A.R"
for action in lfmm-new lfmm-continue lfmm-reload snmf-new snmf-continue snmf-reload pca-new pca-reload zip-export zip-import
do
  family=${action%-*}
  if [[ $family == zip ]]; then family=snmf; fi
  Rscript --vanilla "$protocol/C.R" "$action" "$root/$family" source/tests/testthat/fixtures/native-seed
done
Rscript --vanilla "$protocol/V02/corrigendum/D.R"
