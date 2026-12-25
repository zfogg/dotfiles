# Prefer Scoop's Node.js and the Corepack pnpm shim.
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

Set-Alias ls eza.exe
