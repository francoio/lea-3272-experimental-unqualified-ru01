from pathlib import Path
import os,subprocess
for p in (Path.cwd(),Path('work'),Path('lib'),Path('authenticated')):
    info=p.stat()
    kind=subprocess.check_output(['stat','-f','-c','%t',str(p)],text=True).strip()
    keys=os.listxattr(p)
    print(p,kind,info.st_uid,oct(info.st_mode),len(keys),flush=True)
    if kind not in {'ef53','58465342','9123683e','1021994'} or info.st_uid!=os.geteuid() or keys or info.st_mode & 0o7000 or not os.access(p,7):
        raise SystemExit('BLOCKED volume')
