import os, subprocess, sys
p=sys.argv[1]
s=os.lstat(p)
print(s,flush=True)
fs=subprocess.check_output(['stat','-f','-c','%t',p],text=True).strip()
attrs=os.listxattr(p)
print(fs,len(attrs),flush=True)
if fs not in ('ef53','58465342','9123683e','1021994') or attrs or s.st_uid!=os.geteuid() or s.st_mode & 0o7000 or not s.st_mode & 0o200 or not os.access(p,os.R_OK|os.W_OK|os.X_OK):
    sys.exit(1)
