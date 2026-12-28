set -euo pipefail
export LC_ALL=C
test "$GITHUB_SHA" = "$EXPECTED"
test "$(git rev-parse HEAD)" = "$EXPECTED"
test -d proof && test -s proof/chain.txt || exit 1
mkdir lib
exec > >(tee proof/transcript.txt) 2>&1
sha256sum -c sealed.sha256
test "$(uname -sm)" = 'Linux x86_64'
test "$(gcc -dumpmachine)" = x86_64-linux-gnu
echo "$ImageOS $ImageVersion"
gcc --version
sha256sum -c chain.sha256
for so in libasan.so libubsan.so; do
  path=$(realpath "$(gcc -print-file-name="$so")")
  printf '%s\n' "$path"
  sha256sum "$path"
  grep -q "^$(sha256sum "$path"|cut -d' ' -f1)  /lib/x86_64-linux-gnu/${so}\." chain.sha256
done
python3 -I - <<'PY'
import json,subprocess,csv,hashlib,pathlib
assert __debug__
i=json.load(open('identity.json'))
git=lambda *args:subprocess.check_output(['git',*args])
ref=i['snapshot']
assert git('rev-parse',ref+'^{tree}').decode().strip()==i['tree']
rows={r['chemin']:r for r in csv.DictReader(open('inventory.tsv'),delimiter='\t')}
entries=git('ls-tree','-rz',ref).split(b'\0')[:-1]
assert len(entries)==len(rows)==493
for e in entries:
 meta,path=e.decode().split('\t',1)
 mode,kind,oid=meta.split()
 b=git('cat-file','blob',oid)
 r=rows.pop(path)
 assert kind=='blob' and mode==r['mode_git'] and len(b)==int(r['octets']) and hashlib.sha256(b).hexdigest()==r['sha256']
 f=pathlib.Path('source')/path
 f.parent.mkdir(parents=True,exist_ok=True)
 with f.open('xb') as stream:stream.write(b)
 f.chmod(int(mode,8)&511)
 assert f.read_bytes()==b
print(i, '493 authenticated')
PY
export R_LIBS_USER="$PWD/lib"
Rscript --vanilla -e 'stopifnot(getRversion()=="4.6.2",R.version$arch=="x86_64");install.packages(c("testthat","zip"),repos="https://cloud.r-project.org"); library(testthat);library(zip);stopifnot(as.character(packageVersion("zip"))=="3.0.2");print(sessionInfo())'
R CMD config CC
test "$(R CMD config CC | cut -d' ' -f1)" = gcc
flags='-O1 -g -fno-omit-frame-pointer -fsanitize=address,undefined -fno-sanitize-recover=undefined'
printf 'CFLAGS += %s\nCXXFLAGS += %s\nLDFLAGS += -fsanitize=address,undefined\n' "$flags" "$flags" > Makevars
export R_MAKEVARS_USER="$PWD/Makevars"
export ASAN_OPTIONS=halt_on_error=1 UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1
export LD_PRELOAD="$(gcc -print-file-name=libasan.so):$(gcc -print-file-name=libubsan.so)"
R CMD INSTALL --preclean -l "$R_LIBS_USER" source > proof/install.txt 2>&1
dll="$R_LIBS_USER/LEA/libs/LEA.so"
sha256sum "$dll"
readelf -d "$dll" |grep NEEDED
nm -D "$dll" > proof/symbols.txt
grep -m1 __asan_ proof/symbols.txt
grep -m1 __ubsan_handle_ proof/symbols.txt
Rscript --vanilla -e '
library(LEA,lib.loc=Sys.getenv("R_LIBS_USER"))
d<-getLoadedDLLs()[["LEA"]]
stopifnot(identical(normalizePath(d[["path"]]),normalizePath("lib/LEA/libs/LEA.so")), !d[["dynamicLookup"]],getRversion()=="4.6.2",packageVersion("zip")=="3.0.2")
print(sessionInfo());print(d)
m<-readLines("/proc/self/maps",warn=FALSE)
for(p in c("libasan.so.8.0.0","libubsan.so.1.0.0","LEA.so")){
 x<-grep(p,m,fixed=TRUE,value=TRUE);print(x);stopifnot(length(x)>0)
}
r<-getDLLRegisteredRoutines(d)
print(lapply(r,function(x)vapply(x,function(f)f$numParameters,integer(1))))
stopifnot(length(r$.C)==13,length(r$.Call)==2)
source("run-native-checks.R")
' defensive "$PWD/source" "$R_LIBS_USER" > proof/defensive.txt 2>&1
if grep -E 'AddressSanitizer:|runtime error:|LeakSanitizer:|UndefinedBehaviorSanitizer:' proof/*.txt; then exit 1; fi
