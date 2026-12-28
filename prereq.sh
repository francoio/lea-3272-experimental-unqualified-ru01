set -euo pipefail
probe=$(mktemp -d "$PWD/work/tools.XXXXXXXX")
trap 'rm -rf "$probe"' EXIT
cd "$probe"
for key in CC CXX; do R CMD config "$key"; done
command -v make
cat > probe.c <<'C'
#include <R.h>
#ifdef __linux__
#include <uv.h>
int value(void) {return uv_version()!=0;}
#else
int value(void) {return 1;}
#endif
C
echo 'extern "C" int cpp_probe(void) {return 1;}' > other.cpp
if [[ "$RUNNER_OS" == Linux ]]; then
  export PKG_CPPFLAGS="$(pkg-config --cflags libuv)"
  export PKG_LIBS="$(pkg-config --libs libuv)"
fi
R CMD SHLIB probe.c other.cpp
Rscript --vanilla -e 'dll<-dyn.load(paste0("probe",.Platform$dynlib.ext));stopifnot(is.loaded("cpp_probe"),is.loaded("value"));dyn.unload(dll[["path"]])'
if [[ "$RUNNER_OS" == Linux ]]; then
  ldd probe.so | tee runtime.txt
  grep -E 'libuv.* => /' runtime.txt
  ! grep 'not found' runtime.txt || exit 1
fi
command -v pdflatex
command -v bibtex
pdflatex --version
bibtex --version
cp ../../authenticated/vignettes/{cse.bst,biblio.bib} .
cat > sample.tex <<'TEX'
\documentclass{article}
\usepackage{natbib,graphicx,float}
\begin{document}
RU03R2\nocite{*}
\bibliographystyle{cse}
\bibliography{biblio}
\end{document}
TEX
pdflatex -halt-on-error -interaction=nonstopmode sample.tex
bibtex sample
test -s sample.bbl
pdflatex -halt-on-error -interaction=nonstopmode sample.tex
test -s sample.pdf
