param(
    [string]$Target,
    [string[]]$Roots = @("$env:USERPROFILE/src", "$env:USERPROFILE/.codex/worktrees"),
    [Parameter(Mandatory = $true)][string]$Pruner,
    [ValidateRange(1, 10)][int]$MaxDepth = 5,
    [long]$TriggerBytes = 8GB,
    [long]$MinimumReclaimBytes = 128MB,
    [int]$GraceSeconds = 3600,
    [switch]$ListOnly,
    [switch]$PreviewOnly,
    [switch]$RecordStatus,
    [string]$LogDirectory = (Join-Path ([IO.Path]::GetTempPath()) 'cargo-build-cache')
)

$ErrorActionPreference = 'Stop'
$excluded = @(
    '.git', 'node_modules', '.deps-cache', '.local', 'tmp', '.tmp',
    'doc', 'docs', 'include', 'web', 'typescript', 'cmake', 'scripts', 'test', 'tests'
)
$signature = 'Signature: 8a477f597d28d172789f06886806bc55'
$lockNames = @('.cargo-lock', '.cargo-build-lock', '.cargo-artifact-lock')
$messages = [Collections.Generic.List[string]]::new()
$totals = @{ Measured = 0; Before = 0L; After = 0L; Reclaimed = 0L }

function Report([string]$Message) {
    $messages.Add($Message)
    Write-Output $Message
}

function Format-GiB([long]$Bytes) {
    return ('{0:N2} GiB' -f ($Bytes / 1GB))
}

function Get-ReclaimEstimate([string[]]$Output) {
    $total = $Output | Select-String '^total: ([0-9.]+)\s*(B|KiB|MiB|GiB|TiB)$'
    if (!$total) { return $null }
    $amount = [double]::Parse($total.Matches[0].Groups[1].Value, [Globalization.CultureInfo]::InvariantCulture)
    $units = @{ B = 1; KiB = 1KB; MiB = 1MB; GiB = 1GB; TiB = 1TB }
    return [long]($amount * $units[$total.Matches[0].Groups[2].Value])
}

function Get-ProfileLocks([IO.DirectoryInfo]$Profile) {
    foreach ($name in $lockNames) {
        $path = Join-Path $Profile.FullName $name
        if ([IO.File]::Exists($path)) { $path }
    }
}

function Get-CargoProfiles([IO.DirectoryInfo]$Directory) {
    foreach ($child in $Directory.EnumerateDirectories()) {
        if (($child.Attributes -band [IO.FileAttributes]::ReparsePoint) -or
            $child.Name -in $excluded -or [IO.File]::Exists((Join-Path $child.FullName 'CACHEDIR.TAG'))) { continue }
        if (Get-ProfileLocks $child) {
            $child
        } elseif ($child.Name -notlike 'build*') {
            # Cargo cross-target and custom target builds put profiles one level deeper.
            foreach ($profile in $child.EnumerateDirectories()) {
                if ($profile.Name -notin $excluded -and
                    !($profile.Attributes -band [IO.FileAttributes]::ReparsePoint) -and
                    (Get-ProfileLocks $profile)) { $profile }
            }
        }
    }
}

function Test-CargoTarget([IO.DirectoryInfo]$Directory, [bool]$Project) {
    $tag = Join-Path $Directory.FullName 'CACHEDIR.TAG'
    if (![IO.File]::Exists($tag)) { return $false }
    if ((Get-Content -LiteralPath $tag -TotalCount 1) -ne $signature) { return $false }
    if ([IO.File]::Exists((Join-Path $Directory.FullName '.rustc_info.json'))) { return $true }
    if ($Directory.Name -like 'build*') { return $false }
    if (!$Project -and $Directory.Name -ne 'target') { return $false }
    return [bool](Get-CargoProfiles $Directory | Select-Object -First 1)
}

function Test-CargoBusy([IO.DirectoryInfo[]]$Profiles) {
    foreach ($path in ($Profiles | ForEach-Object { Get-ProfileLocks $_ })) {
        try {
            $stream = [IO.File]::Open($path, 'Open', 'ReadWrite', 'ReadWrite')
            try { $stream.Lock(0, 1) } finally { $stream.Dispose() }
        } catch [IO.IOException] {
            return $true
        }
    }
    return $false
}

function Find-CargoTargets {
    $queue = [Collections.Generic.Queue[object]]::new()
    foreach ($root in $Roots) {
        if (Test-Path -LiteralPath $root -PathType Container) {
            $queue.Enqueue(@((Get-Item -LiteralPath $root -Force), 0, $false))
        }
    }
    while ($queue.Count) {
        $directory, $depth, $project = $queue.Dequeue()
        if (($directory.Attributes -band [IO.FileAttributes]::ReparsePoint) -or $directory.Name -in $excluded) {
            continue
        }
        try {
            if (Test-CargoTarget $directory $project) {
                $directory
                # --target-dir can point at a side-by-side cache inside the usual target directory.
                if ($depth -lt $MaxDepth -and $directory.Name -notlike 'build*') {
                    foreach ($child in $directory.EnumerateDirectories()) {
                        if ($child.Name -notin $excluded -and
                            !($child.Attributes -band [IO.FileAttributes]::ReparsePoint) -and
                            (Test-CargoTarget $child $true)) {
                            $child
                        }
                    }
                }
                continue
            }
            if ($depth -ge $MaxDepth -or $directory.Name -like 'build*') { continue }
            $project = $project -or [IO.File]::Exists((Join-Path $directory.FullName 'Cargo.toml'))
            foreach ($child in $directory.EnumerateDirectories()) {
                if ($child.Name -notin $excluded) {
                    $queue.Enqueue(@($child, ($depth + 1), $project))
                }
            }
        } catch [IO.IOException] {
            Write-Warning "Discovery skipped $($directory.FullName): $($_.Exception.Message)"
        } catch [UnauthorizedAccessException] {
            Write-Warning "Discovery skipped inaccessible directory $($directory.FullName)."
        }
    }
}

function Get-TargetSize([IO.DirectoryInfo]$Directory) {
    $pending = [Collections.Generic.Stack[IO.DirectoryInfo]]::new()
    $pending.Push($Directory)
    [long]$bytes = 0
    while ($pending.Count) {
        $current = $pending.Pop()
        foreach ($item in $current.EnumerateFileSystemInfos()) {
            if ($item.Attributes -band [IO.FileAttributes]::ReparsePoint) { continue }
            if ($item -is [IO.DirectoryInfo]) {
                # Nested Cargo targets have their own budgets and cleanup passes.
                if (![IO.File]::Exists((Join-Path $item.FullName 'CACHEDIR.TAG'))) {
                    $pending.Push($item)
                }
            } else {
                $bytes += $item.Length
            }
        }
    }
    return $bytes
}

function Invoke-Prune([IO.DirectoryInfo]$Directory) {
    $path = $Directory.FullName
    $profiles = @(Get-CargoProfiles $Directory)
    if (!$profiles.Count) {
        Report "$path - no Cargo profiles."
        return
    }
    if (Test-CargoBusy $profiles) {
        Report "$path - Cargo is busy. Deferred to the next scheduled pass."
        return
    }
    $bytes = Get-TargetSize $Directory
    $size = Format-GiB $bytes
    $totals.Measured++
    $totals.Before += $bytes
    $totals.After += $bytes
    if ($bytes -lt $TriggerBytes) {
        Report "$path - $size before and after; no cleanup below the trigger."
        return
    }

    # A hard size cap can evict active dependencies. Limit cleanup to stale candidates.
    $options = @('autoprune', '--grace', "$GraceSeconds") + @($profiles.FullName)
    $preview = & $Pruner @options --dry-run
    if ($LASTEXITCODE -ne 0) { throw "Cargo artifact preview failed (exit $LASTEXITCODE)." }
    $estimate = Get-ReclaimEstimate $preview
    if ($null -eq $estimate -or ($preview -match ': busy \(')) {
        Report "$path - $size. Cleanup preview was unavailable or Cargo was busy."
        return
    }
    if ($estimate -lt $MinimumReclaimBytes) {
        Report "$path - $size before and after; $(Format-GiB $estimate) reclaimable, below the cleanup minimum."
        return
    }
    if ($PreviewOnly) {
        Report ($preview -join [Environment]::NewLine)
        return
    }

    $result = & $Pruner @options
    if ($LASTEXITCODE -ne 0) { throw "Cargo artifact cleanup failed (exit $LASTEXITCODE)." }
    Report ($result -join [Environment]::NewLine)
    $reclaimed = Get-ReclaimEstimate $result
    if ($null -ne $reclaimed) { $totals.Reclaimed += $reclaimed }
    $left = Get-TargetSize $Directory
    $totals.After += $left - $bytes
    Report "$path - $size before, $(Format-GiB $left) left."
}

$failed = $false
try {
    if ($Target) {
        $directory = Get-Item -LiteralPath $Target -Force
        if (!$directory.PSIsContainer -or ($directory.Attributes -band [IO.FileAttributes]::ReparsePoint) -or
            !(Test-CargoTarget $directory $true)) {
            throw "Expected a Cargo-tagged target directory: $Target"
        }
        $targets = @($directory)
    } else {
        $targets = @(Find-CargoTargets | Sort-Object FullName -Unique)
    }
    Report "Found $($targets.Count) Cargo target directories."
    foreach ($directory in $targets) {
        try {
            if ($ListOnly) { Report $directory.FullName }
            else { Invoke-Prune $directory }
        } catch {
            Report "Cleanup failed for $($directory.FullName): $($_.Exception.Message)"
            $failed = $true
        }
    }
    if (!$ListOnly) {
        Report ("Measured {0}/{1} caches. Before: {2}. Reclaimed (pruner estimate): {3}. Left: {4}." -f
            $totals.Measured, $targets.Count, (Format-GiB $totals.Before),
            (Format-GiB $totals.Reclaimed), (Format-GiB $totals.After))
    }
} catch {
    Report "Cleanup failed: $($_.Exception.Message)"
    $failed = $true
} finally {
    if ($RecordStatus) {
        New-Item -ItemType Directory -Path $LogDirectory -Force | Out-Null
        $run = @((Get-Date -Format o)) + @($messages.ToArray())
        Set-Content -LiteralPath (Join-Path $LogDirectory 'last-run.txt') -Value $run -Encoding UTF8
        $history = Join-Path $LogDirectory 'history.log'
        if ((Test-Path -LiteralPath $history) -and (Get-Item -LiteralPath $history).Length -ge 1MB) {
            Move-Item -LiteralPath $history -Destination (Join-Path $LogDirectory 'history.previous.log') -Force
        }
        Add-Content -LiteralPath $history -Value ($run + '') -Encoding UTF8
    }
}
if ($failed) { exit 1 }
