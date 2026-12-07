[CmdletBinding()]
param()

$ErrorActionPreference = 'Stop'
$taskName = 'Dotfiles Cargo Build Cache'
$legacyName = 'Crosswinds Cargo Build Cache'
$version = '0.1.2'

$cargoHome = [Environment]::GetEnvironmentVariable('CARGO_HOME', 'User')
if (!$cargoHome) { $cargoHome = $env:CARGO_HOME }
if (!$cargoHome) { $cargoHome = Join-Path ([Environment]::GetFolderPath('UserProfile')) '.cargo' }
$cargoHome = [IO.Path]::GetFullPath([Environment]::ExpandEnvironmentVariables($cargoHome))
$pruner = Join-Path $cargoHome 'bin/cargo-autoprune.exe'
if (!(Test-Path -LiteralPath $pruner -PathType Leaf) -or (& $pruner --version) -ne "cargo-autoprune $version") {
    $previousCargoHome = $env:CARGO_HOME
    try {
        $env:CARGO_HOME = $cargoHome
        & cargo install cargo-autoprune --version "=$version" --locked --root $cargoHome
        if ($LASTEXITCODE -ne 0) { throw "cargo-autoprune installation failed (exit $LASTEXITCODE)." }
    } finally {
        $env:CARGO_HOME = $previousCargoHome
    }
}
if ((& $pruner --version) -ne "cargo-autoprune $version") {
    throw "Expected cargo-autoprune $version at $pruner."
}

$directory = Join-Path $env:LOCALAPPDATA 'dotfiles/cargo-build-cache'
$script = Join-Path $directory 'prune.ps1'
New-Item -ItemType Directory -Path $directory -Force | Out-Null
Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'prune-cargo-build-cache.ps1') -Destination $script -Force

$legacy = Get-ScheduledTask -TaskName $legacyName -TaskPath '\' -ErrorAction SilentlyContinue
if ($legacy) {
    $deadline = (Get-Date).AddMinutes(2)
    while ($legacy.State -eq 'Running' -and (Get-Date) -lt $deadline) {
        Start-Sleep -Seconds 2
        $legacy = Get-ScheduledTask -TaskName $legacyName -TaskPath '\'
    }
    if ($legacy.State -eq 'Running') { throw "The existing $legacyName task is still running. Rerun after it finishes." }
}

$user = [Security.Principal.WindowsIdentity]::GetCurrent().Name
$powershell = Join-Path $env:SystemRoot 'System32/WindowsPowerShell/v1.0/powershell.exe'
$argsForTask = '-NoProfile -NonInteractive -WindowStyle Hidden -ExecutionPolicy Bypass -File "{0}" -Pruner "{1}" -RecordStatus' -f $script, $pruner
$action = New-ScheduledTaskAction -Execute $powershell -Argument $argsForTask
$triggers = @(
    (New-ScheduledTaskTrigger -AtLogOn -User $user),
    (New-ScheduledTaskTrigger -Once -At (Get-Date).AddMinutes(15) -RepetitionInterval (New-TimeSpan -Minutes 15))
)
$principal = New-ScheduledTaskPrincipal -UserId $user -LogonType Interactive -RunLevel Limited
$settings = New-ScheduledTaskSettingsSet -MultipleInstances IgnoreNew -StartWhenAvailable -AllowStartIfOnBatteries -DontStopIfGoingOnBatteries -ExecutionTimeLimit (New-TimeSpan -Minutes 25)
Register-ScheduledTask -TaskName $taskName -TaskPath '\' -Description 'Prune stale Cargo build artifacts under the user source and Codex worktree directories.' -Action $action -Trigger $triggers -Settings $settings -Principal $principal -Force | Out-Null
if ($legacy) { Unregister-ScheduledTask -InputObject $legacy -Confirm:$false }
Start-ScheduledTask -TaskName $taskName -TaskPath '\'
Write-Host "Started $taskName. Logs are in $(Join-Path ([IO.Path]::GetTempPath()) 'cargo-build-cache')."
