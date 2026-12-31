param([string]$Isa,[long]$Start)
$ErrorActionPreference='Stop'
$root=$PSScriptRoot
$ev="$root/evidence"
function Check($ok,$msg){if(!$ok){throw $msg}}
function TimeLeft($end,$need){Check (([Environment]::TickCount64/1000+$need) -lt ($Start/1000+$end)) 'INCOMPLET_BUDGET'}
function Verify($file,$sha){Check ($sha -match '^[a-f0-9]{64}$' -and (Get-FileHash -LiteralPath $file).Hash -eq $sha) "hash $file"}
function Machine($file){
 $reader=[IO.BinaryReader]::new([IO.File]::OpenRead($file))
 try{
  Check ($reader.ReadUInt16() -eq 0x5a4d) 'DOS'
  $reader.BaseStream.Position=60
  $reader.BaseStream.Position=$reader.ReadUInt32()
  Check ($reader.ReadUInt32() -eq 17744 -and $reader.ReadUInt16() -eq $machine) 'PE'
 }finally{$reader.Dispose()}
}
$primary=$null
$collectionErrors=[Collections.Generic.List[string]]::new()
$phase='architecture'
function AdmissionStep([string]$label){
 $script:phase=$label
 $line="{0:o} {1} {2} {3} {4}" -f [datetime]::UtcNow,$Isa,$env:RUNNER_ARCH,$env:GITHUB_RUN_ID,$label
 [Console]::Error.WriteLine($line)
 Add-Content -LiteralPath "$ev/admission.log" -Value $line
}
function Secondary($detail){
 $collectionErrors.Add([string]$detail)
 [Console]::Error.WriteLine("COLLECTION: $detail")
}
$state='NON_ADMIS'
try {
 AdmissionStep "architecture OS=$([Runtime.InteropServices.RuntimeInformation]::OSArchitecture) Windows=$IsWindows"
 Check ($IsWindows -and $Isa -in 'X64','ARM64' -and $env:RUNNER_ARCH -eq $Isa -and [Runtime.InteropServices.RuntimeInformation]::OSArchitecture.ToString() -eq $Isa) 'architecture'
 $machine=if($Isa -eq 'X64'){34404}else{43620}
 $kit="$env:RUNNER_TEMP/MP36-$Isa"
 AdmissionStep "kit $kit"
 New-Item -ItemType Directory $kit | Out-Null
 $receipt="$root/approved/$Isa/admission.json"
 AdmissionStep "index $root/inputs.tsv"
 foreach($entry in Import-Csv "$root/inputs.tsv" -Delimiter "`t"){
  AdmissionStep "source $($entry.source) attendu=$($entry.sha256)"
  Verify "$env:GITHUB_WORKSPACE/$($entry.source)" $entry.sha256
 }
 AdmissionStep "receipt $receipt"
 Verify $receipt $env:LEA_RECEIPT_SHA256
 AdmissionStep "copy inputs.json"
 Copy-Item $receipt "$ev/inputs.json"
 AdmissionStep "read receipt"
 $cfg=Get-Content $receipt -Raw | ConvertFrom-Json
 Check ($cfg.cliVersion -eq '3.6.6') 'cli version'
 Check ($cfg.isa -eq $Isa -and $cfg.cliVersion -and $cfg.zipVersion -eq '3.0.2') 'lot'
 foreach($name in 'cli','zip','C','H','D','Rscript','Rterm','compiler','nm'){
  $item=$cfg.files.$name
  if($name -in 'C','H','D','zip'){
   $ref=Import-Csv "$root/inputs.tsv" -Delimiter "`t" | Where-Object {$_.name.Split('.')[0] -eq $name}
   $item.path="$env:GITHUB_WORKSPACE/$($ref.source)"
  }
  if($name -eq 'cli'){$item.path="$root/approved/cli_3.6.6.tar.gz"}
  if($name -in 'Rterm','Rscript','compiler','nm'){
   $homeDir=if($name -in 'Rterm','Rscript'){'C:\R'}elseif($Isa -eq 'ARM64'){$env:RTOOLS45_AARCH64_HOME}else{$env:RTOOLS45_HOME}
   $expectedHome=if($name -in 'Rterm','Rscript'){'C:\R'}elseif($Isa -eq 'ARM64'){'C:\rtools45-aarch64'}else{'C:\rtools45'}
   Check ($homeDir -eq $expectedHome) 'setup root'
   $leaf=switch($name){
    Rterm {'Rterm.exe'}
    Rscript {'Rscript.exe'}
    compiler {if($Isa -eq 'ARM64'){'clang.exe'}else{'gcc.exe'}}
    nm {if($Isa -eq 'ARM64'){'llvm-nm.exe'}else{'nm.exe'}}
   }
   $found=@(Get-ChildItem -LiteralPath $homeDir -Filter $leaf -File -Recurse | Where-Object {
    if($homeDir -eq 'C:\R'){$_.DirectoryName -match '\\bin\\(x64|aarch64|arm64)$'}
    else{$_.DirectoryName -match '\\(x86_64|aarch64)-w64-mingw32[.]static[.]posix\\bin$'}
   })
   Check ($found.Count -eq 1) "ambiguous $name"
   $item.path=$found[0].FullName
  }
  $item.path=(Resolve-Path -LiteralPath $item.path).ProviderPath
  if($name -in 'Rscript','Rterm','compiler','nm'){
   $item.sha256=(Get-FileHash -LiteralPath $item.path -Algorithm SHA256).Hash
  }else{
   Verify $item.path $item.sha256
  }
 }
 foreach($row in Import-Csv "$root/inputs.tsv" -Delimiter "`t"){
  Verify $cfg.files.($row.name.Split('.')[0]).path $row.sha256
 }
 $env:R_HOME=(Resolve-Path (Join-Path (Split-Path $cfg.files.Rterm.path) '../..')).ProviderPath
 Check ((Split-Path $cfg.files.Rterm.path) -eq (Split-Path $cfg.files.Rscript.path)) 'R bin'
 Add-Type -TypeDefinition @'
using System;
using System.Runtime.InteropServices;
public static class Mp36Native {
 [DllImport("kernel32.dll",SetLastError=true)]
 public static extern bool IsWow64Process2(IntPtr h,out ushort process,out ushort native);
}
'@
 $dllR=Join-Path (Split-Path $cfg.files.Rterm.path) 'R.dll'
 $cfg.files | Add-Member -NotePropertyName runtime -NotePropertyValue ([pscustomobject]@{path=$dllR;sha256=(Get-FileHash -LiteralPath $dllR).Hash})
 $toolsRoot=if($Isa -eq 'ARM64'){$env:RTOOLS45_AARCH64_HOME}else{$env:RTOOLS45_HOME}
 [ordered]@{
  isa=$Isa;imageOS=$env:ImageOS;imageVersion=$env:ImageVersion
  runner=$env:RUNNER_NAME;run=$env:GITHUB_RUN_ID;revision=$env:GITHUB_SHA
  setup='r-lib/actions/setup-r@1e03434f9fdf4224c0fdecbfa86c12cc9505979a'
  distribution='R 4.6.2 UCRT';toolsRoot=$toolsRoot
  toolsOrigin=$(if($Isa -eq 'ARM64'){'setup-r ARM64; verify download in job log'}else{'runner image expected; verify setup log'})
 } | ConvertTo-Json > "$ev/provisioning.json"
 foreach($toolName in 'Rterm','Rscript','compiler','nm'){
  $exePath=$cfg.files.$toolName.path
  & $exePath --version *> "$ev/$toolName-version.txt"
  Check ($LASTEXITCODE -eq 0) "version $toolName"
 }
 Get-Item $dllR | Select-Object FullName,@{Name='Version';Expression={$_.VersionInfo.FileVersion}} | ConvertTo-Json > "$ev/R-dll.json"
 $cfg.files | ConvertTo-Json -Depth 6 > "$ev/resolved.json"
 foreach($tool in 'Rterm','Rscript','runtime','compiler','nm','cli','zip','C','H','D'){
  Get-FileHash $cfg.files.$tool.path | Export-Csv "$ev/obtained.csv" -Append -NoTypeInformation
 }
 Machine $cfg.files.Rterm.path
 Verify $cfg.files.Rterm.path $cfg.files.Rterm.sha256
 Machine $cfg.files.Rscript.path
 Machine $cfg.files.compiler.path
 Verify "$root/LEA-MP36-read-v1.ps1" $cfg.collectorHash
 Verify "$root/tiny.geno" '9397231e67726f45f757d220e78bdb8b2e7849c73687fd30e534139bd9288736'
 $built=@{}
 $nonce=[Guid]::NewGuid().ToString('N')
 $choice=$null
 Check ($Start -gt 0 -and $Start -le [Environment]::TickCount64) 'clock'
 Check ($cfg.files.Rterm.path -match 'Rterm[.]exe$') 'Rterm'
 $env:PATH="$(Split-Path (Split-Path (Split-Path $cfg.files.compiler.path)))/usr/bin;$env:PATH"
 $env:PATH="$(Split-Path $cfg.files.compiler.path);$env:PATH"
 & $cfg.files.compiler.path -dumpmachine > "$ev/target.txt"
 Check ($LASTEXITCODE -eq 0) 'compiler'
 $target=if($Isa -eq 'X64'){'^x86_64-'}else{'^aarch64-'}
 Check ((Get-Content "$ev/target.txt" -Raw) -match $target) 'target'
 $adminRole=[Security.Principal.WindowsPrincipal]::new([Security.Principal.WindowsIdentity]::GetCurrent()).IsInRole([Security.Principal.WindowsBuiltInRole]::Administrator)
 [ordered]@{administratorRole=$adminRole;scope='observed runner token only';ordinaryUserEvidence='INDETERMINE'} | ConvertTo-Json > "$ev/context.json"
 & "$env:SystemRoot/System32/whoami.exe" /groups /fo csv > "$ev/groups.csv"
 function Snapshot($dir,$label){
  $items=@((Get-Item $dir)) + @(Get-ChildItem $dir -Force -Recurse)
  $inventory=foreach($x in $items){
   Check (!($x.Attributes -band [IO.FileAttributes]::ReparsePoint)) 'reparse'
   $hash=if(!$x.PSIsContainer){(Get-FileHash -LiteralPath $x.FullName).Hash}
   [pscustomobject]@{path=$x.FullName;attributes=$x.Attributes;acl=(Get-Acl -LiteralPath $x.FullName).Sddl;hash=$hash;mtime=$x.LastWriteTimeUtc}
  }
  $inventory | Export-Csv "$ev/$label.csv" -NoTypeInformation
 }
 foreach($kind in 'O','P'){
  $base="$kit/$kind"
  New-Item -ItemType Directory $base | Out-Null
  if($kind -eq 'P'){
   $acl=Get-Acl $base
   $acl.SetAccessRuleProtection($true,$false)
   foreach($sid in @([Security.Principal.WindowsIdentity]::GetCurrent().User.Value,'S-1-5-18','S-1-5-32-544')){
    $acl.AddAccessRule([Security.AccessControl.FileSystemAccessRule]::new([Security.Principal.SecurityIdentifier]::new($sid),'FullControl','ContainerInherit, ObjectInherit','None','Allow'))
   }
   Set-Acl -LiteralPath $base -AclObject $acl
  }
  if($kind -eq 'P'){
   $actual=Get-Acl -LiteralPath $base
   $rules=@($actual.GetAccessRules($true,$true,[Security.Principal.SecurityIdentifier]))
   Check ($actual.AreAccessRulesProtected -and $rules.Count -eq 3 -and $actual.GetOwner([Security.Principal.SecurityIdentifier]).Value -eq [Security.Principal.WindowsIdentity]::GetCurrent().User.Value) 'P owner'
   foreach($who in @([Security.Principal.WindowsIdentity]::GetCurrent().User.Value,'S-1-5-18','S-1-5-32-544')){
    $hit=@($rules | Where-Object {$_.IdentityReference.Value -eq $who -and !$_.IsInherited -and $_.AccessControlType -eq 'Allow' -and $_.FileSystemRights -eq 'FullControl' -and [int]$_.InheritanceFlags -eq 3 -and [int]$_.PropagationFlags -eq 0})
    Check ($hit.Count -eq 1) 'P ACL'
   }
  }
  Snapshot $base $kind
 }
 $drive=[IO.DriveInfo]::new([IO.Path]::GetPathRoot($kit))
 Check ($drive.DriveType -eq 'Fixed' -and $drive.DriveFormat -eq 'NTFS') 'volume'
 & $cfg.files.Rscript.path --vanilla -e 'stopifnot(as.character(getRversion())=="4.6.2",R.version$crt=="ucrt",R.version$arch==if(commandArgs(TRUE)[1]=="ARM64") "aarch64" else "x86_64")' $Isa
 Check ($LASTEXITCODE -eq 0) 'R UCRT'
 $env:R_LIBS="$kit/empty"
 $env:R_LIBS_USER="$kit/empty"
 $env:R_LIBS_SITE="$kit/empty"
 foreach($id in 'C','H','D'){
  $lib="$kit/$id"

  Check (!(Test-Path $lib)) 'library occupied'
  New-Item -ItemType Directory $lib | Out-Null
  foreach($pkg in @('cli','zip',$id)){
   if($id -eq 'H' -and $pkg -ne 'H'){continue}
   if($pkg -eq 'D'){
    $env:R_MAKEVARS_USER="$kit/diagnostic.mk"
    'override LDFLAGS := $(filter-out -s,$(LDFLAGS)) -g' | Set-Content $env:R_MAKEVARS_USER -Encoding ascii
   }
   TimeLeft 480 30
   & $cfg.files.Rscript.path --vanilla "$root/install.R" $lib $pkg $cfg.files.$pkg.path $cfg.cliVersion *> "$ev/$id-$pkg.log"
   Check ($LASTEXITCODE -eq 0) 'installation'
   $commands=@(Get-Content "$ev/$id-$pkg.log" | Where-Object {$_ -match '(^|[ /\\])(gcc|clang|g[+][+]|clang[+][+])([.]exe)?\s'})
   Check ($commands.Count -gt 0) 'compiler absent'
   $expectedTool=[regex]::Escape([IO.Path]::GetFileNameWithoutExtension($cfg.files.compiler.path))
   Check ($commands -match "^$expectedTool([.]exe)?\s") 'compiler command'
   $commands > "$ev/$id-$pkg-commands.txt"
  }
  if($id -eq 'D'){Remove-Item Env:R_MAKEVARS_USER}
  $dlls=@(Get-ChildItem "$lib/LEA/libs" -Recurse -Filter LEA.dll)
  Check ($dlls.Count -eq 1) 'DLL unique'
  Machine $dlls[0].FullName
  Get-ChildItem $lib -Filter *.dll -Recurse | ForEach-Object { Machine $_.FullName; Get-FileHash $_.FullName } | Export-Csv "$ev/$id-library.csv"
  $built[$id]=Get-FileHash $dlls[0].FullName
  $built[$id] | ConvertTo-Json > "$ev/$id-built.json"
 }
 $symbol=$null
 try {
  $lines=@(& $cfg.files.nm.path -S --defined-only $built.D.Path)
  $nmOK=$LASTEXITCODE -eq 0
  $hits=@($lines | Where-Object {$_ -match ' lea_mp36_trace$'})
  Check ($nmOK -and $hits.Count -eq 1 -and $hits[0] -match '^([a-f0-9]+)\s+([a-f0-9]+)\s+[bd] lea_mp36_trace$') 'nm'
  $va=[Convert]::ToInt64($Matches[1],16)
  Check ([Convert]::ToInt64($Matches[2],16) -eq 49160) 'size'
  $br=[IO.BinaryReader]::new([IO.File]::OpenRead($built.D.Path))
  try{
   $br.BaseStream.Position=60
   $pe=$br.ReadUInt32()
   $br.BaseStream.Position=$pe+6
   $count=$br.ReadUInt16()
   $br.BaseStream.Position=$pe+20
   $opt=$br.ReadUInt16()
   $br.BaseStream.Position=$pe+24
   Check ($br.ReadUInt16() -eq 523) 'PE32+'
   $br.BaseStream.Position=$pe+48
   $off=$va-$br.ReadInt64()
   $br.BaseStream.Position=$pe+80
   $image=$br.ReadUInt32()
   $sections=@(for($i=0;$i -lt $count;$i++){
    $pos=$pe+24+$opt+40*$i
    $br.BaseStream.Position=$pos+8
    $len=$br.ReadUInt32()
    $lo=[long]$br.ReadUInt32()
    $br.BaseStream.Position=$pos+36
    $flags=$br.ReadUInt32()
    if($off -ge $lo -and $off+49160 -le $lo+$len -and $lo+$len -le $image -and ($flags -band 2147483648) -and !($flags -band 536870912)){
     @{sectionStart=$lo;sectionEnd=$lo+$len;rva=$off;imageSize=$image}
    }
   })
   Check ($sections.Count -eq 1 -and $off%4 -eq 0) 'section'
   $hits > "$ev/symbol.txt"
   $symbol=$sections[0]
  }finally{$br.Dispose()}
 }catch{ 'INDETERMINE' > "$ev/attribution.txt" }
 function Case($key,$id,$mode,$end,$reserve){
  TimeLeft $end $reserve
  $kind=if($key -in 'CP','DCP'){'P'}else{'O'}
  $dir="$kit/$kind/$key"
  New-Item -ItemType Directory $dir | Out-Null
  Snapshot $dir "$key-before"
  if($mode -ne 'G'){Copy-Item "$root/tiny.geno" $dir}
  $arch=if($Isa -eq 'X64'){'x86_64'}else{'aarch64'}
  $ver=if($id -eq 'H'){'3.27.1'}else{'3.27.2'}
  $psi=[Diagnostics.ProcessStartInfo]::new()
  $psi.FileName=$cfg.files.Rterm.path
  $psi.UseShellExecute=$false
  $psi.WorkingDirectory=$dir
  foreach($arg in @('--vanilla','--slave',"--file=$root/cases.R",'--args',"$kit/$id",$arch,$ver,"$ev/$key.dll",$mode,$dir,"$end","$ev/$key.events","$ev/ready.json",$nonce,"$ev/ack","$ev/$key.go")){
   $psi.ArgumentList.Add([string]$arg)
  }
  "$key BEGIN" >> "$ev/progress.txt"
  $child=[Diagnostics.Process]::Start($psi)
  try {
   while(!(Test-Path "$ev/$key.dll")){
    Check (!$child.HasExited) 'R startup'
    TimeLeft $end 3
    Start-Sleep -Milliseconds 150
   }
   $info=Get-Content "$ev/$key.dll"
   Check ([int]$info[1] -eq $child.Id) "PID"
   $pr=Get-Process -Id ([int]$info[1])
   Check ($pr.Id -eq $child.Id -and $pr.MainModule.FileName -eq $psi.FileName) 'R PID'
   [uint16]$emulated=0
   [uint16]$native=0
   Check ([Mp36Native]::IsWow64Process2($pr.Handle,[ref]$emulated,[ref]$native) -and $emulated -eq 0 -and $native -eq $machine) 'native R'
   Check ($info[2] -eq $env:R_HOME) 'R_HOME'
   "$native $emulated $($pr.Id)" > "$ev/$key-native.txt"
   $runtime=@($pr.Modules | Where-Object ModuleName -eq 'R.dll')
   Check ($runtime.Count -eq 1 -and $runtime[0].FileName.StartsWith($info[2]+'\',[StringComparison]::OrdinalIgnoreCase)) 'R.dll'
   Machine $runtime[0].FileName
   Check ($runtime[0].FileName -eq (Join-Path (Split-Path $psi.FileName) "R.dll")) "runtime path"
   Verify $runtime[0].FileName $cfg.files.runtime.sha256
   $mods=@($pr.Modules | Where-Object ModuleName -eq 'LEA.dll')
   Check ($mods.Count -eq 1 -and $mods[0].FileName -eq $info[0] -and $info[0] -eq $built[$id].Path) 'module'
   Verify $info[0] $built[$id].Hash
   Machine $info[0]
   foreach($mod in $pr.Modules){
    if($mod.ModuleName -in @('cli.dll','zip.dll','ucrtbase.dll')){
     Machine $mod.FileName
     if($mod.ModuleName -eq 'ucrtbase.dll'){Check ($mod.FileName -eq "$env:SystemRoot/System32/ucrtbase.dll".Replace('/','\')) 'CRT'}
     else{Check ($mod.FileName.StartsWith("$kit/$id/".Replace('/','\'),[StringComparison]::OrdinalIgnoreCase)) 'dependency root'}
     Get-FileHash $mod.FileName | Export-Csv "$ev/$key-deps.csv" -Append
    }
   }
   $pr.Modules | Select-Object ModuleName,FileName,BaseAddress | Export-Csv "$ev/$key-modules.csv"
   TimeLeft $end $reserve
   [math]::Floor($Start/1000+$end-[Environment]::TickCount64/1000) > "$ev/$key.go"
   if($id -eq 'D'){
    while(!(Test-Path "$ev/ready.json") -and !$child.HasExited){TimeLeft $end 1; Start-Sleep -Milliseconds 150}
    Check (Test-Path "$ev/ready.json") 'no barrier'
    $rec=$symbol.Clone()
    $rec += @{variant='LEA-MP36-static-v1';symbol='lea_mp36_trace';size=49160;pid=$pr.Id;ticks=$pr.StartTime.ToUniversalTime().Ticks.ToString();exe=$psi.FileName;exeHash=$cfg.files.Rterm.sha256;dll=$info[0];dllHash=$built.D.Hash;nonce=$nonce}
    $file="$ev/runtime.json"
    $rec | ConvertTo-Json | Set-Content $file -Encoding utf8NoBOM
    $collectorArgs=@('-NoProfile','-File',"$root/LEA-MP36-read-v1.ps1",'-Receipt',$file,'-Digest',(Get-FileHash $file).Hash,'-Ready',"$ev/ready.json",'-Output',"$ev/trace.json")
    $capture=[Diagnostics.ProcessStartInfo]::new()
    $capture.FileName=(Get-Command pwsh).Source
    $capture.UseShellExecute=$false
    foreach($part in $collectorArgs){$capture.ArgumentList.Add($part)}
    $readerProcess=[Diagnostics.Process]::Start($capture)
    while(!$readerProcess.WaitForExit(150)){TimeLeft $end 1}
    Check ($readerProcess.ExitCode -eq 0) 'capture'
    New-Item -ItemType File "$ev/ack" | Out-Null
   }
   while(!$child.WaitForExit(200)){TimeLeft $end 0}
   Check ($child.ExitCode -eq 0) 'R failure'
  } catch {
   $caseFailure=$_
   try {
    if(!$child.HasExited){throw "INCOMPLETE active child"}
    Snapshot $dir "$key-after"
   } catch { Secondary $_.Exception.ToString() }
   throw $caseFailure
  }
  if(!$child.HasExited){throw "INCOMPLETE active child"}
  Snapshot $dir "$key-after"
  TimeLeft $end 0
  "$key END" >> "$ev/progress.txt"
  if($mode -eq 'S'){
   $errors=@(Get-Content "$ev/$key.events" | Where-Object {$_ -cmatch '^(new|continue) REFUS '})
   if($errors.Count){
    Check ($errors.Count -eq 1 -and $errors[0] -cmatch '^(new|continue) REFUS Cannot (establish project access protection|inspect project security): ') 'unclassified refusal'
    $step=$Matches[1]
    Check (!(Get-ChildItem $dir -Recurse -Force | Where-Object Name -eq 'publication-pending')) 'unsafe'
    $allowed=if($step -eq 'new'){@('tiny.geno')}else{@('tiny.geno','tiny.snmfProject','tiny.snmf')}
    Check (!(Get-ChildItem $dir -Force | Where-Object {$_.Name -notin $allowed})) 'residue'
    if($id -eq 'C'  -and !$script:choice){$script:choice=@{case=$key;step=$step}}
   }
  }
 }
 foreach($id in 'C','H'){Case "admit$id" $id admit 480 10}
 TimeLeft 480 0
 $state='INCOMPLETE'
 Case CO C S 960 150
 Case CP C S 960 150
 if($choice -and $null -ne $symbol){
  $choice | ConvertTo-Json > "$ev/decision.json"
  Case ('D'+$choice.case) D $choice.step 1200 150
 } elseif($choice){'INDETERMINE' > "$ev/attribution.txt"}
 Case HO H S 1440 120
 Case GH H G 1440 45
 Case GC C G 1440 45
 TimeLeft 1440 0
 TimeLeft 1500 0
 $state='OBSERVATIONS_TERMINEES'
 } catch {
 $primary=$_
 $detail=[ordered]@{
  isa=$Isa; phase=$phase; state=$state; run=$env:GITHUB_RUN_ID
  arch=$env:RUNNER_ARCH; cwd=$PWD.Path; script=$_.InvocationInfo.ScriptName
  line=$_.InvocationInfo.ScriptLineNumber; position=$_.InvocationInfo.PositionMessage
  trace=$_.ScriptStackTrace; category=[string]$_.CategoryInfo
  id=$_.FullyQualifiedErrorId; exception=$_.Exception.ToString()
 }
 [Console]::Error.WriteLine("PRIMARY: $($detail.exception) $($detail.position) $($detail.trace)")
 try { $detail | ConvertTo-Json | Set-Content -LiteralPath "$ev/primary.json" }
 catch { Secondary $_.Exception.ToString() }
 throw
} finally {
 try { $state > "$ev/state.txt" }
 catch { Secondary $_.Exception.ToString() }
 try {
  $members=@(Get-ChildItem -LiteralPath $ev -File -Force |
   Where-Object Name -ne 'hashes.csv' | Sort-Object Name)
  $hashes=foreach($member in $members){
   Get-FileHash -LiteralPath $member.FullName -Algorithm SHA256 -ErrorAction Stop
  }
  $hashes | Export-Csv -LiteralPath "$ev/hashes.csv" -NoClobber -NoTypeInformation
 } catch { Secondary $_.Exception.ToString() }
 if($collectionErrors.Count){
  try { $collectionErrors | Set-Content -LiteralPath "$ev/collection-errors.txt" }
  catch { [Console]::Error.WriteLine("COLLECTION: $($_.Exception.Message)") }
  if($null -eq $primary){throw 'INCOMPLETE: evidence collection failed'}
 }
}
