# LEA MP36 v1 - trusted local receipt and paused diagnostic R only
param([Parameter(Mandatory)][string]$Receipt,
      [Parameter(Mandatory)][string]$Digest,
      [Parameter(Mandatory)][string]$Ready,
      [Parameter(Mandatory)][string]$Output)
$ErrorActionPreference='Stop'
function Require($ok,$why) { if (!$ok) { throw $why } }
function HashFile($file) { (Get-FileHash -LiteralPath $file -Algorithm SHA256).Hash }
try {
 Require ([Environment]::Is64BitProcess) '64-bit collector required'
 $bytes=[IO.File]::ReadAllBytes($Receipt)
 $hash=[BitConverter]::ToString([Security.Cryptography.SHA256]::Create().ComputeHash($bytes)).Replace('-','')
 Require ($hash -eq $Digest) 'receipt hash'
 $r=[Text.Encoding]::UTF8.GetString($bytes) | ConvertFrom-Json
 Require ($r.variant -ceq 'LEA-MP36-static-v1' -and $r.symbol -ceq 'lea_mp36_trace' -and $r.size -eq 49160) 'layout'
 $markerBytes=[IO.File]::ReadAllBytes($Ready)
 $marker=[BitConverter]::ToString([Security.Cryptography.SHA256]::Create().ComputeHash($markerBytes)).Replace('-','')
 $m=[Text.Encoding]::UTF8.GetString($markerBytes) | ConvertFrom-Json
 Require ($m.nonce -and $m.nonce -ceq $r.nonce -and $m.state -ceq 'QUIESCENT' -and $m.pid -eq $r.pid) 'barrier'
 $proc=Get-Process -Id ([int]$r.pid)
 Require ($proc.ProcessName -in @('Rterm','Rscript','R') -and $proc.StartTime.ToUniversalTime().Ticks.ToString() -eq $r.ticks) 'process'
 Require ($proc.MainModule.FileName -eq $r.exe -and (HashFile $r.exe) -eq $r.exeHash) 'R image'
 $mods=@($proc.Modules | Where-Object ModuleName -eq 'LEA.dll')
 Require ($mods.Count -eq 1 -and $mods[0].FileName -eq $r.dll -and (HashFile $r.dll) -eq $r.dllHash) 'DLL'
 $base=$mods[0].BaseAddress.ToInt64()
 $length=$mods[0].ModuleMemorySize
 $offset=[long]$r.rva
 Require ($base -gt 0 -and $length -eq $r.imageSize -and $offset -ge 0 -and $offset%4 -eq 0 -and $offset -le ($length-49160)) 'image bounds'
 Require ($offset -ge [long]$r.sectionStart -and [long]$r.sectionStart -gt 0 -and [long]$r.sectionEnd -le $length -and $offset -le ([long]$r.sectionEnd-49160)) 'section bounds'
 Add-Type -TypeDefinition @'
using System;
using System.Runtime.InteropServices;
public static class LeaReadV1 {
 [DllImport("kernel32.dll",SetLastError=true)]
 public static extern IntPtr OpenProcess(uint rights,bool inherit,int id);
 [DllImport("kernel32.dll",SetLastError=true)]
 public static extern bool ReadProcessMemory(IntPtr h,IntPtr at,[Out] byte[] data,UIntPtr size,out UIntPtr count);
 [DllImport("kernel32.dll")]
 public static extern bool CloseHandle(IntPtr h);
}
'@
 $handle=[LeaReadV1]::OpenProcess(0x410,$false,$proc.Id)
 Require ($handle -ne [IntPtr]::Zero) 'open'
 try {
  Require (!$proc.HasExited) 'exited'
  function Snapshot {
   $data=New-Object byte[] 49160
   $count=[UIntPtr]::Zero
   $ok=[LeaReadV1]::ReadProcessMemory($handle,[IntPtr]($base+$offset),$data,[UIntPtr]49160,[ref]$count)
   Require ($ok -and $count.ToUInt64() -eq 49160) 'short read'
   return ,$data
  }
  $buf=Snapshot
  $again=Snapshot
  Require ([Convert]::ToBase64String($buf) -ceq [Convert]::ToBase64String($again)) 'unstable'
  $proc.Refresh()
  $loaded=@($proc.Modules | Where-Object ModuleName -eq 'LEA.dll')
  Require (!$proc.HasExited -and $loaded.Count -eq 1 -and $loaded[0].BaseAddress.ToInt64() -eq $base -and $loaded[0].FileName -eq $r.dll -and (HashFile $r.dll) -eq $r.dllHash -and (HashFile $Ready) -eq $marker) 'identity changed'
 } finally { [void][LeaReadV1]::CloseHandle($handle) }
 $used=[BitConverter]::ToUInt32($buf,0)
 $full=[BitConverter]::ToUInt32($buf,4)
 Require ($used -le 4096 -and $full -le 1 -and (!$full -or $used -eq 4096)) 'invalid header'
 $events=@(for($i=0;$i -lt $used;$i++){
  $pos=8+12*$i
  $site=[BitConverter]::ToUInt32($buf,$pos)
  Require ($site -in (@(1,20,60,70,71,72,73)+(11..15)+(21..26)+(31..37)+(41..49)+(51..54)+(61..65))) 'unknown site'
  [ordered]@{index=$i;site=$site;a=[BitConverter]::ToUInt32($buf,($pos+4));b=[BitConverter]::ToUInt32($buf,($pos+8))}
 })
 $status='STABLE'
 if($full){$status='SATURATED'} elseif(!$used -or $events[0].site -ne 1 -or $used -eq 4096){$status='INCOMPLETE'}
 $json=[ordered]@{status=$status;receipt=$hash;ready=$marker;pid=$proc.Id;baseAddress=$base.ToString();used=$used;full=$full;events=$events} | ConvertTo-Json -Depth 5 -Compress
 $stream=[IO.File]::Open($Output,'CreateNew','Write','None')
 try { $outBytes=[Text.Encoding]::UTF8.GetBytes($json); $stream.Write($outBytes,0,$outBytes.Length) } finally { $stream.Dispose() }
 if($status -ne 'STABLE'){throw $status}
} catch { [Console]::Error.WriteLine("COLLECTION_FAILED_OR_INCOMPLETE: $_"); exit 1 }
