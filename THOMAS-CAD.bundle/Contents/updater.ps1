param(
    [switch]$Force
)

# THOMAS-CAD Silent Background Auto-Updater (AutoCAD 2018-2026)
# Runs silently with zero popups/notifications. Safe when offline.

$ErrorActionPreference = 'Stop'

$contentsDir = $PSScriptRoot
$bundleDir   = Split-Path -Parent $contentsDir
$cfgPath     = Join-Path $contentsDir 'update.json'
$verPath     = Join-Path $contentsDir 'version.txt'
$stampPath   = Join-Path $env:TEMP 'thomas-cad-update.stamp'
$lockPath    = Join-Path $env:TEMP 'thomas-cad-update.lock'
$logPath     = Join-Path $env:TEMP 'thomas-cad-update.log'

function Write-Log([string]$msg) {
    try {
        $line = ('[{0:yyyy-MM-dd HH:mm:ss}] {1}' -f (Get-Date), $msg)
        Set-Content -LiteralPath $logPath -Value $line -Encoding UTF8
    } catch {}
}

function Parse-SemVer([string]$v) {
    $clean = ($v -replace '[^0-9\.]', '').Trim('.')
    if (-not $clean) { return [version]'0.0.0' }
    $parts = $clean.Split('.')
    while ($parts.Count -lt 3) { $parts += '0' }
    return [version]($parts[0..2] -join '.')
}

function Download-Bytes([string]$url, [int]$timeoutMs = 5000) {
    $req = [Net.HttpWebRequest]::Create($url)
    $req.Method = 'GET'
    $req.UserAgent = 'THOMAS-CAD-Updater/1.0'
    $req.Timeout = $timeoutMs
    $req.ReadWriteTimeout = $timeoutMs
    $req.AutomaticDecompression = [Net.DecompressionMethods]::GZip -bor [Net.DecompressionMethods]::Deflate
    $resp = $req.GetResponse()
    try {
        $stream = $resp.GetResponseStream()
        $ms = New-Object IO.MemoryStream
        try {
            $stream.CopyTo($ms)
            return $ms.ToArray()
        } finally {
            $ms.Dispose()
            $stream.Dispose()
        }
    } finally {
        $resp.Dispose()
    }
}

function Get-Sha256Hex([byte[]]$bytes) {
    $sha = [Security.Cryptography.SHA256]::Create()
    try {
        $hash = $sha.ComputeHash($bytes)
        return ([BitConverter]::ToString($hash)).Replace('-', '').ToLowerInvariant()
    } finally {
        $sha.Dispose()
    }
}

function Is-SafeRelPath([string]$rel) {
    if ([string]::IsNullOrWhiteSpace($rel)) { return $false }
    if ($rel -match '\.\.') { return $false }
    if ([IO.Path]::IsPathRooted($rel)) { return $false }
    $norm = $rel.Replace('\', '/')
    if ($norm -eq 'PackageContents.xml') { return $true }
    if ($norm.StartsWith('Contents/')) { return $true }
    return $false
}

$lockOwned = $false
try {
    # Clean up leftover .old DLLs from previous in-use updates
    Get-ChildItem -LiteralPath $contentsDir -Filter '*.old' -ErrorAction SilentlyContinue | ForEach-Object {
        Remove-Item -LiteralPath $_.FullName -Force -ErrorAction SilentlyContinue
    }

    if (-not (Test-Path -LiteralPath $cfgPath)) { exit 0 }
    $cfg = Get-Content -LiteralPath $cfgPath -Raw -Encoding UTF8 | ConvertFrom-Json
    $manifestUrl = [string]$cfg.manifestUrl
    if ([string]::IsNullOrWhiteSpace($manifestUrl)) { exit 0 }
    if ($manifestUrl -like '*GANTI_USERNAME_GITHUB*') { exit 0 }
    if (-not $manifestUrl.StartsWith('https://')) { exit 0 }

    $cooldown = 60
    if ($cfg.cooldownSeconds -and [int]$cfg.cooldownSeconds -gt 0) {
        $cooldown = [int]$cfg.cooldownSeconds
    }

    # Cooldown guard so opening multiple DWG tabs does not spam GitHub
    if (-not $Force -and (Test-Path -LiteralPath $stampPath)) {
        $age = ((Get-Date) - (Get-Item -LiteralPath $stampPath).LastWriteTime).TotalSeconds
        if ($age -lt $cooldown) { exit 0 }
    }

    # Single-instance lock guard
    if (Test-Path -LiteralPath $lockPath) {
        $lockAge = ((Get-Date) - (Get-Item -LiteralPath $lockPath).LastWriteTime).TotalSeconds
        if ($lockAge -lt 60) { exit 0 }
    }
    Set-Content -LiteralPath $lockPath -Value $PID -Encoding ASCII
    $lockOwned = $true
    Set-Content -LiteralPath $stampPath -Value (Get-Date -Format 'o') -Encoding ASCII

    # Required for GitHub HTTPS on Windows PowerShell 5.1 / AutoCAD 2018 PCs
    [Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12

    $localVerText = '0.0.0'
    if (Test-Path -LiteralPath $verPath) {
        $localVerText = (Get-Content -LiteralPath $verPath -Raw -Encoding UTF8).Trim()
    }
    $localVer = Parse-SemVer $localVerText

    # Add cache-buster query so GitHub raw CDN serves latest manifest immediately
    $sep = if ($manifestUrl.Contains('?')) { '&' } else { '?' }
    $bust = [DateTimeOffset]::UtcNow.ToUnixTimeSeconds()
    $manifestBytes = Download-Bytes ($manifestUrl + $sep + 't=' + $bust) 5000
    $manifestJson = [Text.Encoding]::UTF8.GetString($manifestBytes).TrimStart([char]0xFEFF)
    $manifest = $manifestJson | ConvertFrom-Json

    if (-not $manifest.version -or -not $manifest.baseUrl -or -not $manifest.files) { exit 0 }
    $remoteVerText = ([string]$manifest.version).Trim()
    $remoteVer = Parse-SemVer $remoteVerText
    $baseUrl = ([string]$manifest.baseUrl).TrimEnd('/')
    if (-not $baseUrl.StartsWith('https://')) { exit 0 }

    if ($remoteVer -le $localVer) { exit 0 }

    # Stage all files in temp first and verify integrity before touching installed files
    $staged = @()
    $stageDir = Join-Path $bundleDir ('.update_' + $PID)
    New-Item -ItemType Directory -Force -Path $stageDir | Out-Null
    try {
        foreach ($item in $manifest.files) {
            $rel = ([string]$item.path).Replace('\', '/').TrimStart('/')
            if (-not (Is-SafeRelPath $rel)) {
                throw ('Unsafe path in manifest: ' + $rel)
            }
            $fileUrl = $baseUrl + '/' + $rel + '?t=' + $bust
            $bytes = Download-Bytes $fileUrl 10000
            if (-not $bytes -or $bytes.Length -eq 0) {
                throw ('Empty download: ' + $rel)
            }

            if ($item.sha256) {
                $expected = ([string]$item.sha256).Trim().ToLowerInvariant()
                $actual = Get-Sha256Hex $bytes
                if ($actual -ne $expected) {
                    throw ('SHA256 mismatch for ' + $rel)
                }
            }

            # Extra safety checks for critical plugin files
            if ($rel -eq 'PackageContents.xml') {
                $null = [xml]([Text.Encoding]::UTF8.GetString($bytes).TrimStart([char]0xFEFF))
            } elseif ($rel -eq 'Contents/BPG.lsp') {
                $lspText = [Text.Encoding]::UTF8.GetString($bytes)
                if ($bytes.Length -lt 1000 -or -not $lspText.Contains('(defun c:TOM')) {
                    throw 'Invalid BPG.lsp content'
                }
            } elseif ($rel.EndsWith('.dll', [StringComparison]::OrdinalIgnoreCase)) {
                if ($bytes.Length -lt 4096 -or $bytes[0] -ne 0x4D -or $bytes[1] -ne 0x5A) {
                    throw ('Invalid PE/DLL header for ' + $rel)
                }
            }

            $destPath = Join-Path $bundleDir ($rel.Replace('/', '\'))
            $stageFile = Join-Path $stageDir ($rel.Replace('/', '\'))
            $stageParent = Split-Path -Parent $stageFile
            if (-not (Test-Path -LiteralPath $stageParent)) {
                New-Item -ItemType Directory -Force -Path $stageParent | Out-Null
            }
            [IO.File]::WriteAllBytes($stageFile, $bytes)
            $staged += [pscustomobject]@{ Stage = $stageFile; Dest = $destPath; Rel = $rel }
        }

        # Apply staged files atomically (rename in-use DLL to .old first if needed)
        foreach ($s in $staged) {
            $destParent = Split-Path -Parent $s.Dest
            if (-not (Test-Path -LiteralPath $destParent)) {
                New-Item -ItemType Directory -Force -Path $destParent | Out-Null
            }
            if ((Test-Path -LiteralPath $s.Dest) -and $s.Rel.EndsWith('.dll', [StringComparison]::OrdinalIgnoreCase)) {
                $oldPath = $s.Dest + '.old'
                if (Test-Path -LiteralPath $oldPath) {
                    Remove-Item -LiteralPath $oldPath -Force -ErrorAction SilentlyContinue
                }
                Move-Item -LiteralPath $s.Dest -Destination $oldPath -Force
            }
            Move-Item -LiteralPath $s.Stage -Destination $s.Dest -Force
        }

        # Bump local version ONLY after every file succeeded
        [IO.File]::WriteAllText($verPath, $remoteVerText, [Text.Encoding]::ASCII)
        Write-Log ('Updated ' + $localVerText + ' -> ' + $remoteVerText)
    } finally {
        if (Test-Path -LiteralPath $stageDir) {
            Remove-Item -LiteralPath $stageDir -Recurse -Force -ErrorAction SilentlyContinue
        }
    }
} catch {
    Write-Log ('Skip/Error: ' + $_.Exception.Message)
} finally {
    if ($lockOwned -and (Test-Path -LiteralPath $lockPath)) {
        Remove-Item -LiteralPath $lockPath -Force -ErrorAction SilentlyContinue
    }
}
exit 0
