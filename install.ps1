[CmdletBinding()]
param(
    [string]$HomeDirectory,
    [switch]$SkipBootstrap
)

$ErrorActionPreference = 'Stop'
$DotfilesDir = $PSScriptRoot
$IsolatedHome = -not [string]::IsNullOrEmpty($HomeDirectory)
$HomeDir = if ($IsolatedHome) { [IO.Path]::GetFullPath($HomeDirectory) } else { [Environment]::GetFolderPath('UserProfile') }
if ($IsolatedHome -and -not $SkipBootstrap) { throw 'Use -SkipBootstrap with -HomeDirectory.' }
$DocumentsDir = if ($IsolatedHome) { Join-Path $HomeDir 'Documents' } else { [Environment]::GetFolderPath('MyDocuments') }
$BinDir = Join-Path $HomeDir 'bin'
$BackupRoot = Join-Path $HomeDir ('.dotfiles-backup-' + (Get-Date -Format 'yyyyMMdd-HHmmss'))

function Write-Info([string]$Message) { Write-Host "==> $Message" -ForegroundColor Cyan }
function Write-Ok([string]$Message) { Write-Host "  OK $Message" -ForegroundColor Green }
function Write-Warn([string]$Message) { Write-Host "  !  $Message" -ForegroundColor Yellow }

function Test-Command([string]$Name) { return [bool](Get-Command $Name -ErrorAction SilentlyContinue) }

function Ensure-Scoop {
    if (Test-Command scoop) { return }

    Write-Info 'Installing Scoop'
    Set-ExecutionPolicy -ExecutionPolicy RemoteSigned -Scope CurrentUser -Force
    Invoke-RestMethod -Uri 'https://get.scoop.sh' | Invoke-Expression
    if (-not (Test-Command scoop)) { throw 'Scoop installation completed but scoop is not on PATH. Restart PowerShell and rerun.' }
}

function Ensure-Bucket([string]$Name, [string]$Source) {
    $bucketPath = Join-Path $HomeDir "scoop\buckets\$Name"
    if (-not (Test-Path -LiteralPath $bucketPath -PathType Container)) {
        Write-Info "Adding Scoop bucket $Name"
        if ($Source) { scoop bucket add $Name $Source | Out-Host }
        else { scoop bucket add $Name | Out-Host }
    }
}

function Ensure-App([string]$Name) {
    $appPath = Join-Path $HomeDir "scoop\apps\$Name\current"
    if (Test-Path -LiteralPath $appPath -PathType Container) {
        Write-Ok "$Name already installed"
        return
    }
    Write-Info "Installing $Name"
    scoop install $Name | Out-Host
}

function Backup-Item([string]$Path) {
    if (-not (Test-Path -LiteralPath $Path)) { return }
    New-Item -ItemType Directory -Path $BackupRoot -Force | Out-Null
    $name = Split-Path $Path -Leaf
    $destination = Join-Path $BackupRoot $name
    $suffix = 1
    while (Test-Path -LiteralPath $destination) {
        $destination = Join-Path $BackupRoot ("$name.$suffix")
        $suffix++
    }
    Move-Item -LiteralPath $Path -Destination $destination
}

function Ensure-DirectoryLink([string]$Link, [string]$Target) {
    if (Test-Path -LiteralPath $Link -PathType Container) {
        $item = Get-Item -LiteralPath $Link -Force
        if ($item.Attributes -band [IO.FileAttributes]::ReparsePoint -and $item.Target -eq $Target) {
            Write-Ok "$Link already links to $Target"
            return
        }
        if (@(Get-ChildItem -LiteralPath $Link -Force).Count -eq 0) {
            Remove-Item -LiteralPath $Link
        } else {
            Backup-Item $Link
        }
    } elseif (Test-Path -LiteralPath $Link) {
        Backup-Item $Link
    }

    $parent = Split-Path $Link -Parent
    New-Item -ItemType Directory -Path $parent -Force | Out-Null
    New-Item -ItemType SymbolicLink -Path $Link -Target $Target | Out-Null
    if (-not (Test-Path -LiteralPath $Link)) { throw "Failed to create directory link $Link" }
    Write-Ok "$Link -> $Target"
}

function Ensure-FileLink([string]$Link, [string]$Target) {
    if (Test-Path -LiteralPath $Link) {
        Write-Warn "Preserving existing PowerShell profile: $Link"
        return
    }
    New-Item -ItemType Directory -Path (Split-Path $Link -Parent) -Force | Out-Null
    New-Item -ItemType SymbolicLink -Path $Link -Target $Target | Out-Null
    if (-not (Test-Path -LiteralPath $Link)) { throw "Failed to create file link $Link" }
    Write-Ok "$Link -> $Target"
}

function Ensure-ManagedFileLink([string]$Link, [string]$Target) {
    if (Test-Path -LiteralPath $Link) {
        $item = Get-Item -LiteralPath $Link -Force
        if (($item.Attributes -band [IO.FileAttributes]::ReparsePoint) -and $item.Target -eq $Target) {
            Write-Ok "$Link already links to $Target"
            return
        }
        Backup-Item $Link
    }
    New-Item -ItemType Directory -Path (Split-Path $Link -Parent) -Force | Out-Null
    New-Item -ItemType SymbolicLink -Path $Link -Target $Target | Out-Null
    if (-not (Test-Path -LiteralPath $Link)) { throw "Failed to create file link $Link" }
    Write-Ok "$Link -> $Target"
}

function Ensure-UserPathOrder([string[]]$PreferredEntries) {
    $userPath = [Environment]::GetEnvironmentVariable('Path', 'User')
    $existing = @($userPath -split ';' | Where-Object { $_ })

    $seen = [System.Collections.Generic.HashSet[string]]::new([System.StringComparer]::OrdinalIgnoreCase)
    $ordered = [System.Collections.Generic.List[string]]::new()

    foreach ($entry in $PreferredEntries) {
        if ([string]::IsNullOrWhiteSpace($entry)) { continue }
        $key = $entry.TrimEnd('\')
        if ($seen.Add($key)) {
            $ordered.Add($entry)
        }
    }
    foreach ($entry in $existing) {
        $key = $entry.TrimEnd('\')
        if ($seen.Add($key)) {
            $ordered.Add($entry)
        }
    }

    $newUserPath = $ordered -join ';'
    if ($newUserPath -ne $userPath) {
        [Environment]::SetEnvironmentVariable('Path', $newUserPath, 'User')
        Write-Ok "Updated user PATH order ($($ordered.Count) entries)"
    } else {
        Write-Ok "User PATH order already up to date ($($ordered.Count) entries)"
    }

    $machinePath = [Environment]::GetEnvironmentVariable('Path', 'Machine')
    $env:Path = (@($machinePath, $newUserPath) | Where-Object { $_ }) -join ';'
}

function Ensure-WindowsSudo {
    $sudoExe = Join-Path $env:SystemRoot 'System32\sudo.exe'
    if (-not (Test-Path -LiteralPath $sudoExe -PathType Leaf)) {
        Write-Warn "Windows sudo.exe not found at $sudoExe (requires Windows 11 24H2 or newer)"
        return
    }

    $sudoRegPath = 'HKLM:\SOFTWARE\Microsoft\Windows\CurrentVersion\Sudo'
    $enabled = (Get-ItemProperty -Path $sudoRegPath -Name 'Enabled' -ErrorAction SilentlyContinue).Enabled
    if ($enabled -eq 3) {
        Write-Ok 'Windows sudo.exe already enabled in Inline mode'
        return
    }

    Write-Info 'Enabling Windows sudo.exe in Inline mode'
    $isAdmin = ([Security.Principal.WindowsPrincipal][Security.Principal.WindowsIdentity]::GetCurrent()).IsInRole(
        [Security.Principal.WindowsBuiltInRole]::Administrator
    )
    if ($isAdmin) {
        & $sudoExe config --enable normal | Out-Host
        if ($LASTEXITCODE -ne 0) { throw 'Failed to enable Windows sudo.exe in Inline mode' }
    } else {
        $proc = Start-Process -FilePath $sudoExe -ArgumentList 'config', '--enable', 'normal' -Verb RunAs -Wait -PassThru
        if ($proc.ExitCode -ne 0) { throw "Failed to enable Windows sudo.exe in Inline mode (exit code $($proc.ExitCode))" }
    }

    $enabled = (Get-ItemProperty -Path $sudoRegPath -Name 'Enabled' -ErrorAction SilentlyContinue).Enabled
    if ($enabled -ne 3) {
        $status = (& $sudoExe config 2>&1 | Out-String).Trim()
        throw "Windows sudo.exe is not in Inline mode after configuration: $status"
    }
    Write-Ok 'Windows sudo.exe enabled in Inline mode'
}

function Ensure-NeovimPlugins {
    if (-not (Test-Command nvim)) {
        Write-Warn 'Neovim not found; skipping plugin installation'
        return
    }

    $lazyRoot = if ($env:XDG_DATA_HOME) {
        Join-Path $env:XDG_DATA_HOME 'nvim'
    } else {
        Join-Path $env:LOCALAPPDATA 'nvim-data'
    }
    $lazyPath = Join-Path $lazyRoot 'lazy\lazy.nvim'
    if (Test-Path -LiteralPath $lazyPath -PathType Container) {
        Write-Ok 'Neovim dependencies already cloned'
        return
    }

    Write-Info 'Installing Neovim dependencies with lazy.nvim'
    nvim --headless '+Lazy! sync' +qa | Out-Host
    Write-Ok 'Neovim dependencies installed'
}

Write-Info "Installing Windows dotfiles from $DotfilesDir"

if (-not $SkipBootstrap) {
    Ensure-Scoop
    Ensure-Bucket 'main' $null
    Ensure-Bucket 'extras' $null
    Ensure-Bucket 'supabase' 'https://github.com/supabase/scoop-bucket.git'

    # Install/update the PowerShell 7 host only when it is absent. The installer
    # runs from either Windows PowerShell or PowerShell 7, so use pwsh.exe as the
    # presence check rather than relying on the current host.
    if (-not (Test-Command pwsh)) {
        Ensure-App 'pwsh'
    }

    $ScoopPackagesFile = Join-Path $DotfilesDir 'scoop-packages.txt'
    if (-not (Test-Path -LiteralPath $ScoopPackagesFile -PathType Leaf)) {
        throw "Missing Scoop packages file: $ScoopPackagesFile"
    }
    $Packages = @(
        Get-Content -LiteralPath $ScoopPackagesFile |
            ForEach-Object { ($_ -replace '#.*$', '').Trim() } |
            Where-Object { $_ }
    )
    foreach ($package in $Packages) { Ensure-App $package }
    Ensure-WindowsSudo
    Ensure-NeovimPlugins
}

$RepoBin = Join-Path $DotfilesDir 'bin'
New-Item -ItemType Directory -Path $RepoBin -Force | Out-Null
if ((Test-Path -LiteralPath $BinDir) -and -not ((Get-Item -LiteralPath $BinDir -Force).Attributes -band [IO.FileAttributes]::ReparsePoint)) {
    Write-Info "Merging existing $BinDir into $RepoBin"
    foreach ($item in Get-ChildItem -LiteralPath $BinDir -Force) {
        $destination = Join-Path $RepoBin $item.Name
        if (Test-Path -LiteralPath $destination) {
            if ((Get-FileHash -LiteralPath $item.FullName -Algorithm SHA256 -ErrorAction SilentlyContinue).Hash -eq (Get-FileHash -LiteralPath $destination -Algorithm SHA256 -ErrorAction SilentlyContinue).Hash) {
                Remove-Item -LiteralPath $item.FullName -Force
            } else {
                Write-Warn "Keeping existing repo item; backing up $($item.Name)"
                Backup-Item $item.FullName
            }
        } else {
            Move-Item -LiteralPath $item.FullName -Destination $destination
        }
    }
}
Ensure-DirectoryLink $BinDir $RepoBin

if (-not $IsolatedHome) {
    $LocalAppDataDir = Join-Path $HomeDir 'AppData\Local'
    $ScoopDir = Join-Path $HomeDir 'scoop'
    $PreferredUserPath = @(
        # Native x64 toolchains, Scoop app bins, MSYS2 UCRT64, and ~/bin ahead of Scoop 32-bit shims
        (Join-Path $ScoopDir 'apps\pnpm\current\bin')
        (Join-Path $ScoopDir 'apps\vscode\current\bin')
        (Join-Path $ScoopDir 'apps\rustup\current\.cargo\bin')
        (Join-Path $ScoopDir 'persist\uv\tools\shims')
        (Join-Path $ScoopDir 'persist\uv\python\shims')
        (Join-Path $ScoopDir 'apps\perl\current\perl\site\bin')
        (Join-Path $ScoopDir 'apps\perl\current\perl\bin')
        (Join-Path $ScoopDir 'apps\nodejs\current\bin')
        (Join-Path $ScoopDir 'apps\nodejs\current')
        (Join-Path $ScoopDir 'persist\bun\bin')
        (Join-Path $ScoopDir 'apps\1password-cli\current')
        (Join-Path $ScoopDir 'apps\imagemagick\current')
        (Join-Path $ScoopDir 'apps\postgresql\current\bin')
        (Join-Path $HomeDir 'go\bin')
        (Join-Path $ScoopDir 'apps\emscripten\current')
        (Join-Path $LocalAppDataDir 'corepack-tools')
        (Join-Path $ScoopDir 'apps\ruby\current\bin')
        (Join-Path $ScoopDir 'apps\ruby\current\gems\bin')
        (Join-Path $ScoopDir 'apps\llvm\current\bin')
        (Join-Path $ScoopDir 'persist\rustup\.cargo\bin')
        (Join-Path $env:SystemRoot 'System32\OpenSSH')
        (Join-Path $LocalAppDataDir 'Programs\OpenAI\Codex\bin')
        'C:\msys64\ucrt64\bin'
        $BinDir
        (Join-Path $ScoopDir 'apps\pnpm\current')
        (Join-Path $ScoopDir 'apps\python\current\Scripts')
        (Join-Path $ScoopDir 'apps\python\current')
        (Join-Path $LocalAppDataDir 'UniGetUI\Chocolatey\bin')
        (Join-Path $ScoopDir 'apps\clangd\current\bin')
        (Join-Path $ScoopDir 'apps\gcc\current\bin')
        (Join-Path $ScoopDir 'apps\gdb\current\bin')
        (Join-Path $ScoopDir 'apps\go\current\bin')
        (Join-Path $ScoopDir 'apps\sccache\current')
        (Join-Path $ScoopDir 'apps\ccache\current')
        (Join-Path $ScoopDir 'apps\cmake\current\bin')
        (Join-Path $ScoopDir 'apps\ninja\current')
        (Join-Path $ScoopDir 'apps\mold\current\bin')
        (Join-Path $ScoopDir 'apps\pkg-config\current')
        (Join-Path $ScoopDir 'apps\vcpkg\current')
        (Join-Path $ScoopDir 'apps\bun\current')
        (Join-Path $ScoopDir 'apps\git\current\cmd')
        (Join-Path $ScoopDir 'apps\neovim\current\bin')
        (Join-Path $ScoopDir 'apps\gh\current\bin')
        (Join-Path $ScoopDir 'apps\ripgrep\current')
        (Join-Path $ScoopDir 'apps\fd\current')
        (Join-Path $ScoopDir 'apps\dust\current')
        (Join-Path $ScoopDir 'apps\bat\current')
        (Join-Path $ScoopDir 'apps\eza\current')
        (Join-Path $ScoopDir 'apps\fzf\current')
        (Join-Path $ScoopDir 'apps\jq\current')
        (Join-Path $ScoopDir 'apps\delta\current')
        (Join-Path $ScoopDir 'apps\lazygit\current')
        (Join-Path $ScoopDir 'apps\uv\current')
        (Join-Path $ScoopDir 'apps\deno\current')
        (Join-Path $ScoopDir 'apps\direnv\current')
        (Join-Path $ScoopDir 'apps\opencode\current')
        (Join-Path $ScoopDir 'apps\7zip\current')
        (Join-Path $ScoopDir 'apps\redis\current')
        (Join-Path $ScoopDir 'apps\aws\current')
        (Join-Path $ScoopDir 'apps\caddy\current')
        (Join-Path $ScoopDir 'apps\wget\current')
        (Join-Path $ScoopDir 'apps\ffmpeg\current\bin')
        (Join-Path $ScoopDir 'apps\graphviz\current\bin')
        (Join-Path $ScoopDir 'apps\doxygen\current')
        (Join-Path $ScoopDir 'apps\swig\current')
        (Join-Path $ScoopDir 'apps\supabase\current')
        # Scoop shims fallback after native x64 app paths
        (Join-Path $ScoopDir 'shims')
    )
    Ensure-UserPathOrder $PreferredUserPath
}

# Keep both PowerShell hosts on the checked-in profile. The first path is the
# current-user profile used by PowerShell 7; the second is Windows PowerShell 5.
$PwshProfile = Join-Path $DocumentsDir 'PowerShell\Microsoft.PowerShell_profile.ps1'
$WindowsPowerShellProfile = Join-Path $DocumentsDir 'WindowsPowerShell\Microsoft.PowerShell_profile.ps1'
Ensure-FileLink $PwshProfile (Join-Path $DotfilesDir 'Documents\PowerShell\Microsoft.PowerShell_profile.ps1')
Ensure-FileLink $WindowsPowerShellProfile (Join-Path $DotfilesDir 'Documents\WindowsPowerShell\Microsoft.PowerShell_profile.ps1')

$HyperConfig = Join-Path $HomeDir 'AppData\Roaming\Hyper\.hyper.js'
Ensure-ManagedFileLink $HyperConfig (Join-Path $DotfilesDir '.hyper.js')

Ensure-DirectoryLink (Join-Path $HomeDir '.dotfiles') $DotfilesDir
foreach ($name in '.profile', '.bashrc', '.gitconfig') {
    Ensure-ManagedFileLink (Join-Path $HomeDir $name) (Join-Path $DotfilesDir $name)
}
Ensure-DirectoryLink (Join-Path $HomeDir '.config\grep') (Join-Path $DotfilesDir '.config\grep')
Ensure-ManagedFileLink (Join-Path $HomeDir '.config\git\ignore') (Join-Path $DotfilesDir '.config\git\ignore')
Ensure-ManagedFileLink (Join-Path $HomeDir '.config\git\platform.gitconfig') (Join-Path $DotfilesDir '.config\git\windows.gitconfig')
Ensure-ManagedFileLink (Join-Path $HomeDir '.config\direnv\direnv.toml') (Join-Path $DotfilesDir 'direnv\direnv.windows.toml')
$DirenvBash = Join-Path $HomeDir 'scoop\apps\git\current\bin\bash.exe'
$env:DIRENV_BASH = $DirenvBash
if (-not $IsolatedHome) {
    [Environment]::SetEnvironmentVariable('DIRENV_BASH', $DirenvBash, 'User')
}

$Python = if ($env:DOTFILES_PYTHON) { $env:DOTFILES_PYTHON } else { 'python' }
if ($IsolatedHome) {
    $env:LOCALAPPDATA = Join-Path $HomeDir 'AppData\Local'
    $env:APPDATA = Join-Path $HomeDir 'AppData\Roaming'
}
& $Python (Join-Path $DotfilesDir 'scripts\install-cache-configs.py') windows $HomeDir
if ($LASTEXITCODE -ne 0) { throw 'Compiler cache configuration failed' }
if (-not $IsolatedHome) {
    $envKey = [Microsoft.Win32.Registry]::CurrentUser.OpenSubKey('Environment', $true)
    $envKey.SetValue('SCCACHE_DIR', '%UserProfile%\AppData\Local\sccache\cache', [Microsoft.Win32.RegistryValueKind]::ExpandString)
    $envKey.Close()
    $env:SCCACHE_DIR = [Environment]::ExpandEnvironmentVariables('%UserProfile%\AppData\Local\sccache\cache')
    [Environment]::SetEnvironmentVariable('SCCACHE_CACHE_SIZE', '16G', 'User')
    $env:SCCACHE_CACHE_SIZE = '16G'
    [Environment]::SetEnvironmentVariable('SCCACHE_CACHE_ZSTD_LEVEL', '1', 'User')
    $env:SCCACHE_CACHE_ZSTD_LEVEL = '1'
}
if (-not $SkipBootstrap) {
    & (Join-Path $DotfilesDir 'scripts\install-cargo-build-cache.ps1')
    & (Join-Path $DotfilesDir 'scripts\install-sccache-roots.ps1') -Python $Python
}

Write-Ok 'Windows dotfiles installation complete'
if (Test-Path -LiteralPath $BackupRoot) { Write-Warn "Backups are in $BackupRoot" }
Write-Host 'Restart PowerShell to refresh PATH and profiles.'
