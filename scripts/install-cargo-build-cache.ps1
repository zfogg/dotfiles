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
$launcher = Join-Path $directory 'launch.exe'

$existing = @(Get-ScheduledTask -TaskName $taskName, $legacyName -TaskPath '\' -ErrorAction SilentlyContinue)
foreach ($task in $existing) {
    $deadline = (Get-Date).AddMinutes(2)
    while ($task.State -eq 'Running' -and (Get-Date) -lt $deadline) {
        Start-Sleep -Seconds 2
        $task = Get-ScheduledTask -TaskName $task.TaskName -TaskPath '\'
    }
    if ($task.State -eq 'Running') { throw "The existing $($task.TaskName) task is still running. Rerun after it finishes." }
}

# A Windows-subsystem launcher can start PowerShell without allocating a visible console.
New-Item -ItemType Directory -Path $directory -Force | Out-Null
$compiler = Join-Path $env:SystemRoot 'Microsoft.NET/Framework/v4.0.30319/csc.exe'
$source = Join-Path $PSScriptRoot 'launch-cargo-build-cache.cs'
$incoming = Join-Path $directory ("launch-{0}.exe" -f [Guid]::NewGuid())
try {
    & $compiler /nologo /target:winexe "/out:$incoming" $source
    if ($LASTEXITCODE -ne 0) { throw "Cargo cleanup launcher compilation failed (exit $LASTEXITCODE)." }
    if ([IO.File]::Exists($launcher)) {
        [IO.File]::Replace($incoming, $launcher, [NullString]::Value)
    } else {
        [IO.File]::Move($incoming, $launcher)
    }
} finally {
    if ([IO.File]::Exists($incoming)) { [IO.File]::Delete($incoming) }
}
Copy-Item -LiteralPath (Join-Path $PSScriptRoot 'prune-cargo-build-cache.ps1') -Destination $script -Force

$user = [Security.Principal.WindowsIdentity]::GetCurrent().Name
$argsForTask = '"{0}" "{1}"' -f $script, $pruner
$action = New-ScheduledTaskAction -Execute $launcher -Argument $argsForTask
$triggers = @(
    (New-ScheduledTaskTrigger -AtLogOn -User $user),
    (New-ScheduledTaskTrigger -Once -At (Get-Date).AddMinutes(15) -RepetitionInterval (New-TimeSpan -Minutes 15))
)
$principal = New-ScheduledTaskPrincipal -UserId $user -LogonType Interactive -RunLevel Limited
$settings = New-ScheduledTaskSettingsSet -MultipleInstances IgnoreNew -StartWhenAvailable -AllowStartIfOnBatteries -DontStopIfGoingOnBatteries -ExecutionTimeLimit (New-TimeSpan -Minutes 25)
Register-ScheduledTask -TaskName $taskName -TaskPath '\' -Description 'Prune stale Cargo build artifacts under the user source and Codex worktree directories.' -Action $action -Trigger $triggers -Settings $settings -Principal $principal -Force | Out-Null
if ($existing.TaskName -contains $legacyName) { Unregister-ScheduledTask -TaskName $legacyName -TaskPath '\' -Confirm:$false }
Start-ScheduledTask -TaskName $taskName -TaskPath '\'
Write-Host "Started $taskName. Logs are in $(Join-Path ([IO.Path]::GetTempPath()) 'cargo-build-cache')."
