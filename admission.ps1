param([string]$Path)
$ErrorActionPreference = 'Stop'
try {
    $item = Get-Item -LiteralPath $Path -Force
    $acl = Get-Acl -LiteralPath $item.FullName
    $sid = [System.Security.Principal.WindowsIdentity]::GetCurrent().User
    $owner = $acl.GetOwner([System.Security.Principal.SecurityIdentifier])
    Write-Output "$sid $owner $($item.Attributes) $($acl.Sddl)"
    if (!$item.PSIsContainer -or ($item.Attributes -band [IO.FileAttributes]::ReparsePoint) -or
        $owner.Value -ne $sid.Value -or !$acl.AreAccessRulesCanonical -or
        !$acl.Sddl.Contains('D:')) { throw 'Identity or DACL' }
    $rights = [Security.AccessControl.FileSystemRights]0
    foreach ($rule in $acl.GetAccessRules($true,$true,[System.Security.Principal.SecurityIdentifier])) {
        if ($rule.PropagationFlags -band [Security.AccessControl.PropagationFlags]::InheritOnly) { continue }
        if ($rule.AccessControlType -ne 'Allow') { throw 'Unresolved deny' }
        if ($rule.IdentityReference.Value -eq $sid.Value) { $rights = $rights -bor $rule.FileSystemRights }
    }
    $needed = [Security.AccessControl.FileSystemRights]'ListDirectory,Traverse,CreateFiles,CreateDirectories'
    if (($rights -band $needed) -ne $needed) { throw 'Insufficient direct rights' }
    Write-Output 'ADMITTED check only'
    exit 0
} catch {
    Write-Output "BLOCKED $($_.Exception.Message)"
    exit 1
}
