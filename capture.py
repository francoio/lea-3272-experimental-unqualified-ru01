import os, subprocess, hashlib, pathlib, sys
P=pathlib.Path
def digest(b):
    return hashlib.sha256(b).hexdigest()

def git(root,*args):
    return subprocess.check_output(['git','-C',root,*args],stderr=subprocess.DEVNULL)

out=P('evidence')
out.mkdir(exist_ok=True)
issues=[]
with (out/'checkout.tsv').open('x') as log:
    print('root','path','blob','working','LF','CRLF','class',sep='\t',file=log)
    for root in ['.','src']:
        for key in ['core.autocrlf','core.eol','core.safecrlf','core.filemode','core.symlinks','core.ignorecase']:
            try:
                value=git(root,'config','--get',key).decode().strip().lower()
                if value not in ['true','false','warn','input','lf','crlf','native','yes','no','0','1']:
                    value='OTHER'
            except subprocess.CalledProcessError:
                value='UNSET_OR_ERROR'
            print(root,key,value,flush=True)
        for label,args in [('eol',['ls-files','--eol']),('strict',['-c','core.autocrlf=false','status','--porcelain','-uno']),('status',['status','--porcelain','-uno'])]:
            try:
                (out/(root.replace('.','pilot')+'-'+label+'.txt')).write_bytes(git(root,*args))
            except Exception:
                issues.append(label)
        try:
            entries=git(root,'ls-tree','-rz','HEAD').split(b'\0')[:-1]
        except Exception:
            issues.append(root)
            continue
        for line in entries:
            meta,name=line.split(b'\t',1)
            path=name.decode()
            try:
                w=P(root)/path
                if w.is_symlink() or not w.is_file():
                    raise ValueError()
                b=git(root,'cat-file','blob',meta.split()[2].decode())
                c=w.read_bytes()
                kind='SAME' if c==b else 'EOL' if c.replace(b'\r\n',b'\n')==b.replace(b'\r\n',b'\n') else 'OTHER'
                print(root,path,digest(b),digest(c),c.count(b'\n'),c.count(b'\r\n'),kind,sep='\t',file=log,flush=True)
            except Exception as error:
                print(root,path,type(error).__name__,file=log,flush=True)
                issues.append(path)
head=git('.','rev-parse','HEAD').decode().strip()
print('HEAD',head,'expected',os.environ['EXPECTED'],flush=True)
if issues or head!=os.environ['EXPECTED'] or head!=os.environ['GITHUB_SHA']:
    sys.exit('BLOCKED capture or HEAD')
dest=P('raw')
dest.mkdir()
for line in P('register.tmp').read_text().splitlines():
    expected,name=line.split()
    data=git('.','cat-file','blob',head+':'+name)
    print(name,expected,digest(data),flush=True)
    if digest(data)!=expected:
        sys.exit('BLOCKED '+name)
    (dest/name).write_bytes(data)
