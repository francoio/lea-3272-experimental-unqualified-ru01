$ErrorActionPreference="Stop"
$p=$env:MP4_DIR
$acl=Get-Acl -LiteralPath $p
$owner=$acl.GetOwner([System.Security.Principal.SecurityIdentifier]).Value
$user=[System.Security.Principal.WindowsIdentity]::GetCurrent().User.Value
$raw=[System.Security.AccessControl.RawSecurityDescriptor]::new($acl.Sddl)
Write-Output "ownerMatches=$($owner -eq $user) flags=$($raw.ControlFlags) attributes=$((Get-Item -Force -LiteralPath $p).Attributes)"
if ($null -eq $raw.DiscretionaryAcl) {throw "Null DACL"}
$i=0
foreach ($ace in $raw.DiscretionaryAcl) {
  $sid=$ace.SecurityIdentifier.Value
  $who=if ($sid -eq $owner) {"owner"} elseif ($sid -eq "S-1-5-18") {"system"} elseif ($sid -eq "S-1-5-32-544") {"admins"} elseif ($sid -eq "S-1-5-11") {"authenticated-users"} elseif ($sid -eq "S-1-5-32-545") {"users"} else {"other"}
  Write-Output "$i $($ace.AceType) $who $($ace.AceFlags) $($ace.AccessMask)"
  $i++
}
