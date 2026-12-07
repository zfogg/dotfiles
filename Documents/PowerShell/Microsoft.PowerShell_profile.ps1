# Vite+ environment
. "$env:APPDATA\vite-plus\env.ps1"

# Prefer Scoop's Node.js and the Corepack pnpm shim after Vite+ sets PATH.
$corepackTools = Join-Path $env:LOCALAPPDATA 'corepack-tools'
$nodeToolPaths = @(
    (Join-Path $HOME 'scoop\apps\nodejs\current')
    $corepackTools
    (Join-Path $corepackTools 'node_modules\.bin')
) | Where-Object { Test-Path -LiteralPath $_ -PathType Container }
$env:Path = (@($nodeToolPaths) + @($env:Path -split ';' | Where-Object {
    $_ -and $_ -notin $nodeToolPaths
})) -join ';'

# Expose the Command Prompt mklink built-in in PowerShell.
function mklink { & $env:ComSpec /c mklink @args }

# Use the Windows OpenSSH client, which connects to the ssh-agent service.
function ssh-add { & 'C:\Windows\System32\OpenSSH\ssh-add.exe' @args }
