from pathlib import Path
import subprocess,hashlib,json,sys
def sha(data):
    return hashlib.sha256(data).hexdigest()
def require(ok,msg):
    if not ok:
        raise SystemExit(msg)
def git(*args):
    return subprocess.check_output(['git','-C',str(repo),*args])
local=len(sys.argv)==2 and sys.argv[1]=='local'
repo=Path('logs/MP4/RU01/remote/send.git' if local else '../src')
out=Path('reports/MP4/RU02W' if local else 'evidence')
out.mkdir(exist_ok=True)
identity=json.loads(Path('logs/MP4/RU01/identity.json' if local else 'identity.json').read_text())
raw=Path('logs/MP3.7/RETRAIT_DOCUMENTAIRE/INVENTAIRE_493.tsv' if local else 'inventory.tsv').read_bytes()
require(sha(raw)==(identity['inventory'] if local else '56e8d35cddb4ecfa8770e6552212401a7569e789f47f0a0f3b2add07fa4b5157'),'inventory')
ref=identity['snapshot']
if not local:
    require(git('rev-parse','HEAD').decode().strip()==ref,'HEAD')
    require(not git("ls-files","--others","-z"),"unexpected files")
    for name,args in [('status',['status','--porcelain']),('strict',['-c','core.autocrlf=false','status','--porcelain']),('eol',['ls-files','--eol']),('attributes',['check-attr','--all','--']+['DESCRIPTION','.Rbuildignore'])]:
        (out/(name+'.txt')).write_bytes(git(*args))
    with (out/'config.txt').open('x') as f:
        for key in ['core.autocrlf','core.eol','core.filemode','core.safecrlf','core.symlinks','core.ignorecase']:
            r=subprocess.run(['git','-C','../src','config','--get',key],capture_output=True)
            print(key,r.stdout.decode().strip() if r.returncode==0 else 'UNSET',file=f)
require(git('rev-parse',ref+'^{tree}').decode().strip()==identity['tree'],'tree')
rows={}
for line in raw.decode().splitlines()[1:]:
    path,mode,_,size,digest,*rest=line.split('\t')
    rows[path]=(mode,int(size),digest)
entries=git('ls-tree','-rz',ref).split(b'\0')[:-1]
require(len(entries)==len(rows)==493,'count')
dest=Path('authenticated')
if not local:
    dest.mkdir()
with (out/'comparison.tsv').open('x') as log:
    print('path\tsha256\tcheckout_sha256\tdifference',file=log)
    for entry in entries:
        meta,path=entry.decode().split('\t',1)
        mode,kind,oid=meta.split()
        b=git('cat-file','blob',oid)
        require(kind=='blob' and mode in ('100644','100755') and rows.pop(path)==(mode,len(b),sha(b)),path)
        if local:
            print(path,sha(b),'-','blob verified',sep='\t',file=log)
            continue
        w=repo/path
        require(not w.is_symlink() and w.is_file(),path)
        c=w.read_bytes()
        diff='same' if b==c else 'CRLF' if b.replace(b'\r\n',b'\n')==c.replace(b'\r\n',b'\n') else 'OTHER'
        print(path,sha(b),sha(c),diff,sep='\t',file=log,flush=True)
        if diff=='OTHER':
            raise SystemExit(path)
        f=dest/path
        f.parent.mkdir(parents=True,exist_ok=True)
        with f.open('xb') as stream:
            stream.write(b)
        require(sha(f.read_bytes())==sha(b),path)
require(not rows,'coverage')
if not local:
    require(sum(f.is_file() for f in dest.rglob('*'))==493,'extra')
    (out/'authenticated.txt').write_text(ref+' '+identity['tree']+' '+sha(raw)+' 493\n')
