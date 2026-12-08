[CmdletBinding(SupportsShouldProcess)]
param()

$ErrorActionPreference = 'Stop'
$taskName = 'Dotfiles Cargo Build Cache'
$directory = Join-Path $env:LOCALAPPDATA 'dotfiles/cargo-build-cache'
$script = Join-Path $directory 'prune.ps1'
$launcher = Join-Path $directory 'launch.exe'

if (!(Test-Path -LiteralPath $directory) -and
    !(Get-ScheduledTask -TaskName $taskName -TaskPath '\' -ErrorAction SilentlyContinue)) {
    Write-Host "$taskName is already uninstalled."
    return
}
if (!$PSCmdlet.ShouldProcess($taskName, 'Remove scheduled task and deployed cleanup files')) {
    return
}
if ((Test-Path -LiteralPath $directory) -and
    ((Get-Item -LiteralPath $directory -Force).Attributes -band [IO.FileAttributes]::ReparsePoint)) {
    throw "Unexpected reparse point: $directory"
}

$task = Get-ScheduledTask -TaskName $taskName -TaskPath '\' -ErrorAction SilentlyContinue
if ($task) {
    $legacyAction = $task.Actions.Arguments -like "*-File `"$script`"*"
    $launcherAction = $task.Actions.Execute -eq $launcher -and
        $task.Actions.Arguments.StartsWith(('"{0}" "' -f $script), [StringComparison]::OrdinalIgnoreCase)
    if (!$legacyAction -and !$launcherAction) {
        throw "The $taskName task points to a different script."
    }
    $deadline = (Get-Date).AddMinutes(2)
    while ($task.State -eq 'Running' -and (Get-Date) -lt $deadline) {
        Start-Sleep -Seconds 2
        $task = Get-ScheduledTask -TaskName $taskName -TaskPath '\'
    }
    if ($task.State -eq 'Running') { throw "The $taskName task is still running. Rerun after it finishes." }
    Unregister-ScheduledTask -InputObject $task -Confirm:$false
}
if (Test-Path -LiteralPath $script -PathType Leaf) { Remove-Item -LiteralPath $script }
if (Test-Path -LiteralPath $launcher -PathType Leaf) { Remove-Item -LiteralPath $launcher }
if ((Test-Path -LiteralPath $directory -PathType Container) -and
    !@(Get-ChildItem -LiteralPath $directory -Force).Count) {
    Remove-Item -LiteralPath $directory
}
Write-Host "Removed $taskName. Logs are in $(Join-Path ([IO.Path]::GetTempPath()) 'cargo-build-cache')."
