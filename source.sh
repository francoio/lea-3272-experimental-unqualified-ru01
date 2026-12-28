set -euo pipefail
mkdir -p evidence
image=ghcr.io/r-universe-org/build-source@sha256:8e28c2687956b8c9bd2c7a58a111a42dfa42a6f343ef47a36156882470812d6a
export RUNNER_OS=Linux
# Keep the runner's ordinary working volume; never grant extra capabilities.
if [[ "${1:-}" == inside ]]; then
  bash phase.sh observe
  bash phase.sh deps
  bash phase.sh build
elif command -v docker && docker pull "$image" && docker run --rm --cap-drop=ALL --security-opt=no-new-privileges --user "$(id -u):$(id -g)" --entrypoint bash "$image" -c 'set -e; for tool in R Rscript make gcc g++ python pkg-config pdflatex bibtex; do command -v "$tool"; done; pkg-config --exists libuv; Rscript --vanilla -e "stopifnot(getRversion()==\"4.6.2\",requireNamespace(\"knitr\"),requireNamespace(\"testthat\"),requireNamespace(\"BiocCheck\"))"' > evidence/image.log 2>&1; then
  echo "$image" > evidence/selected
  docker run --rm --cap-drop=ALL --security-opt=no-new-privileges --user "$(id -u):$(id -g)" --entrypoint bash -e RUNNER_OS=Linux -v "$PWD:/ru03:rw" -w /ru03 "$image" -c 'export HOME=/ru03/home; mkdir "$HOME"; bash source.sh inside'
else
  echo NATIVE > evidence/selected
  bash source.sh inside
fi
