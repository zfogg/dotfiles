[CmdletBinding()]
param([string]$Python = 'python')

$ErrorActionPreference = 'Stop'
$taskName = 'Dotfiles sccache roots'
$pythonExe = & $Python -c 'import sys; print(sys.executable)'
if ($LASTEXITCODE -ne 0) { throw 'Python is required for sccache root discovery.' }
$pythonw = Join-Path (Split-Path $pythonExe) 'pythonw.exe'
if (Test-Path -LiteralPath $pythonw -PathType Leaf) { $pythonExe = $pythonw }
$worker = Join-Path $PSScriptRoot 'refresh-sccache-roots.py'
$user = [Security.Principal.WindowsIdentity]::GetCurrent().Name
$action = New-ScheduledTaskAction -Execute $pythonExe -Argument ('"{0}"' -f $worker)
$triggers = @(
    (New-ScheduledTaskTrigger -AtLogOn -User $user),
    (New-ScheduledTaskTrigger -Once -At (Get-Date).AddMinutes(5) -RepetitionInterval (New-TimeSpan -Minutes 5))
)
$principal = New-ScheduledTaskPrincipal -UserId $user -LogonType Interactive -RunLevel Limited
$settings = New-ScheduledTaskSettingsSet -MultipleInstances IgnoreNew -StartWhenAvailable -AllowStartIfOnBatteries -DontStopIfGoingOnBatteries -ExecutionTimeLimit (New-TimeSpan -Minutes 4)
Register-ScheduledTask -TaskName $taskName -TaskPath '\' -Description 'Refresh sccache checkout roots without interrupting builds.' -Action $action -Trigger $triggers -Settings $settings -Principal $principal -Force | Out-Null
& $Python $worker
if ($LASTEXITCODE -ne 0) { throw 'Initial sccache root refresh failed.' }
Write-Host "Installed $taskName and refreshed the sccache configuration."
