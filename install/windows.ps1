#Requires -Version 5.1
<#
.SYNOPSIS
    Install (if needed) base R >= 4.1 and core packages, then launch Celestial R.
.DESCRIPTION
    Windows PowerShell 5.1 compatible installer and launcher for Celestial R.
    - Finds an existing R >= 4.1 on PATH or standard Windows locations.
    - If none is found, downloads the latest Windows R installer from CRAN,
      verifies its Authenticode signature is Valid, and installs per-user
      without administrator privileges.
    - Installs missing core R packages via scripts/install-dependencies.R.
    - Launches scripts/launch-app.R on 127.0.0.1:3838 with
      CELESTIAL_ALLOW_INSTALL=false.
#>

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

# Ensure TLS 1.2 is enabled on Windows PowerShell 5.1 (.NET Framework 4.x)
try {
    [Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12
} catch {
    [Net.ServicePointManager]::SecurityProtocol = [Net.SecurityProtocolType]::Tls12
}

$AppName = 'Celestial R'
$MinRVersion = [version]'4.1.0'
$CranBaseUrl = 'https://cran.r-project.org/bin/windows/base/'
$HostAddr = '127.0.0.1'
$Port = '3838'
$OpenBrowser = 'TRUE'

# Resolve app root (parent of install/)
$ScriptDir = $PSScriptRoot
if ([string]::IsNullOrWhiteSpace($ScriptDir)) {
    $ScriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
}
$AppRoot = (Resolve-Path -LiteralPath (Join-Path $ScriptDir '..')).Path

# Initialize per-user log directory and log file
$LocalAppData = $env:LOCALAPPDATA
if ([string]::IsNullOrWhiteSpace($LocalAppData)) {
    $LocalAppData = Join-Path $env:USERPROFILE 'AppData\Local'
}
$LogDir = Join-Path $LocalAppData 'Celestial R\logs'
if (-not (Test-Path -LiteralPath $LogDir)) {
    New-Item -ItemType Directory -Path $LogDir -Force | Out-Null
}
$Timestamp = Get-Date -Format 'yyyyMMdd-HHmmss'
$LogFile = Join-Path $LogDir ("install-{0}.log" -f $Timestamp)

function Write-Log {
    param(
        [Parameter(Mandatory = $true)][string]$Message,
        [ValidateSet('INFO', 'WARN', 'ERROR')][string]$Level = 'INFO'
    )
    $stamp = Get-Date -Format 'yyyy-MM-dd HH:mm:ss'
    $entry = "[{0}] [{1}] {2}" -f $stamp, $Level, $Message
    try {
        Add-Content -LiteralPath $LogFile -Value $entry -Encoding UTF8
    } catch {
        # Ignore transient logging failures so primary flow continues
    }
    switch ($Level) {
        'ERROR' { Write-Host $Message -ForegroundColor Red }
        'WARN'  { Write-Host $Message -ForegroundColor Yellow }
        default { Write-Host $Message }
    }
}

function Fail-WithMessage {
    param(
        [Parameter(Mandatory = $true)][string]$Message,
        [int]$ExitCode = 1
    )
    Write-Log -Message ("ERROR: {0}" -f $Message) -Level 'ERROR'
    Write-Log -Message ("See log file for details: {0}" -f $LogFile) -Level 'ERROR'
    exit $ExitCode
}

function Get-RVersionFromRscript {
    param(
        [Parameter(Mandatory = $true)][string]$RscriptPath
    )
    if (-not (Test-Path -LiteralPath $RscriptPath -PathType Leaf)) {
        return $null
    }
    $prevEap = $ErrorActionPreference
    $ErrorActionPreference = 'Continue'
    try {
        $global:LASTEXITCODE = 0
        $output = & $RscriptPath --vanilla -e "cat(as.character(getRversion()))" 2>$null
        $code = $LASTEXITCODE
        if ($code -ne 0 -or $null -eq $output) {
            return $null
        }
        $verText = (($output | ForEach-Object { [string]$_ }) -join '').Trim()
        if ($verText -match '(\d+)\.(\d+)(?:\.(\d+))?') {
            $major = [int]$Matches[1]
            $minor = [int]$Matches[2]
            $patch = if ($Matches.ContainsKey(3) -and $Matches[3]) { [int]$Matches[3] } else { 0 }
            return (New-Object System.Version($major, $minor, $patch))
        }
        return $null
    } catch {
        return $null
    } finally {
        $ErrorActionPreference = $prevEap
    }
}

function Find-RscriptCandidatePaths {
    param(
        [switch]$IncludePathFirst
    )
    $paths = New-Object System.Collections.Generic.List[string]
    $seen = New-Object 'System.Collections.Generic.HashSet[string]' ([System.StringComparer]::OrdinalIgnoreCase)

    $addPath = {
        param([string]$Candidate)
        if (-not [string]::IsNullOrWhiteSpace($Candidate) -and (Test-Path -LiteralPath $Candidate -PathType Leaf)) {
            $resolved = (Resolve-Path -LiteralPath $Candidate).Path
            if ($seen.Add($resolved)) {
                $paths.Add($resolved)
            }
        }
    }

    if ($IncludePathFirst) {
        $cmd = Get-Command -Name 'Rscript.exe' -ErrorAction SilentlyContinue
        if ($null -ne $cmd -and -not [string]::IsNullOrWhiteSpace($cmd.Source)) {
            & $addPath $cmd.Source
        }
    }

    # Standard per-user and system-wide Windows R install roots
    $roots = New-Object System.Collections.Generic.List[string]
    if (-not [string]::IsNullOrWhiteSpace($env:LOCALAPPDATA)) {
        $roots.Add((Join-Path $env:LOCALAPPDATA 'Programs\R'))
    }
    if (-not [string]::IsNullOrWhiteSpace($env:ProgramFiles)) {
        $roots.Add((Join-Path $env:ProgramFiles 'R'))
    }
    $pf86 = ${env:ProgramFiles(x86)}
    if (-not [string]::IsNullOrWhiteSpace($pf86)) {
        $roots.Add((Join-Path $pf86 'R'))
    }

    foreach ($root in $roots) {
        if (-not (Test-Path -LiteralPath $root -PathType Container)) {
            continue
        }
        $rDirs = @(Get-ChildItem -LiteralPath $root -Directory -ErrorAction SilentlyContinue |
            Where-Object { $_.Name -like 'R-*' })
        foreach ($dir in $rDirs) {
            & $addPath (Join-Path $dir.FullName 'bin\x64\Rscript.exe')
            & $addPath (Join-Path $dir.FullName 'bin\Rscript.exe')
        }
    }

    # Fallback: check Windows Registry for custom R installations
    $regKeys = @(
        'HKCU:\Software\R-core\R',
        'HKLM:\Software\R-core\R',
        'HKLM:\Software\WOW6432Node\R-core\R'
    )
    foreach ($key in $regKeys) {
        if (Test-Path -LiteralPath $key) {
            try {
                $props = Get-ItemProperty -LiteralPath $key -Name 'InstallPath' -ErrorAction SilentlyContinue
                $installPath = if ($null -ne $props -and $props.PSObject.Properties['InstallPath']) { $props.InstallPath } else { $null }
                if (-not [string]::IsNullOrWhiteSpace($installPath)) {
                    & $addPath (Join-Path $installPath 'bin\x64\Rscript.exe')
                    & $addPath (Join-Path $installPath 'bin\Rscript.exe')
                }
            } catch {
                # Ignore unreadable registry keys
            }
        }
    }

    return $paths.ToArray()
}

function Find-ExistingR {
    # 1. Respect Rscript on PATH if it satisfies >= 4.1
    $cmd = Get-Command -Name 'Rscript.exe' -ErrorAction SilentlyContinue
    if ($null -ne $cmd -and -not [string]::IsNullOrWhiteSpace($cmd.Source)) {
        $pathVer = Get-RVersionFromRscript -RscriptPath $cmd.Source
        if ($null -ne $pathVer) {
            Write-Log ("Found Rscript on PATH: {0} (R {1})" -f $cmd.Source, $pathVer)
            if ($pathVer -ge $MinRVersion) {
                return [pscustomobject]@{ Path = $cmd.Source; Version = $pathVer }
            }
            Write-Log ("R on PATH is {0}, which is older than required {1}." -f $pathVer, $MinRVersion) -Level 'WARN'
        }
    }

    # 2. Scan standard Windows locations and pick the highest version >= 4.1
    $candidates = Find-RscriptCandidatePaths
    $valid = New-Object System.Collections.Generic.List[object]
    foreach ($cand in $candidates) {
        $ver = Get-RVersionFromRscript -RscriptPath $cand
        if ($null -ne $ver) {
            Write-Log ("Found R installation: {0} (R {1})" -f $cand, $ver)
            if ($ver -ge $MinRVersion) {
                $valid.Add([pscustomobject]@{ Path = $cand; Version = $ver })
            }
        }
    }

    if ($valid.Count -gt 0) {
        return ($valid | Sort-Object -Property Version -Descending | Select-Object -First 1)
    }
    return $null
}

function Resolve-LatestCranWindowsInstaller {
    $pages = @(
        ($CranBaseUrl + 'release.html'),
        $CranBaseUrl
    )
    # Match direct R-x.y.z-win.exe links only (excludes old/R-...)
    $pattern = '(?i)(?:href\s*=\s*["'']?|url\s*=\s*["'']?)(?:\./)?(R-(\d+)\.(\d+)\.(\d+)-win\.exe)(?:["''\s>;]|$)'

    foreach ($pageUrl in $pages) {
        Write-Log ("Checking CRAN page for latest R installer: {0}" -f $pageUrl)
        try {
            $resp = Invoke-WebRequest -Uri $pageUrl -UseBasicParsing -MaximumRedirection 5 -TimeoutSec 30
            $html = [string]$resp.Content
            $regexMatches = [regex]::Matches($html, $pattern)
            if ($regexMatches.Count -gt 0) {
                $found = New-Object System.Collections.Generic.List[object]
                foreach ($m in $regexMatches) {
                    $fileName = $m.Groups[1].Value
                    $ver = New-Object System.Version([int]$m.Groups[2].Value, [int]$m.Groups[3].Value, [int]$m.Groups[4].Value)
                    if ($ver -ge $MinRVersion) {
                        $found.Add([pscustomobject]@{ FileName = $fileName; Version = $ver })
                    }
                }
                if ($found.Count -gt 0) {
                    $best = $found | Sort-Object -Property Version -Descending | Select-Object -First 1
                    return [pscustomobject]@{
                        FileName = $best.FileName
                        Version  = $best.Version
                        Url      = ($CranBaseUrl + $best.FileName)
                    }
                }
            }
        } catch {
            Write-Log ("Could not read {0}: {1}" -f $pageUrl, $_.Exception.Message) -Level 'WARN'
        }
    }

    throw "Could not determine the latest Windows R installer filename from $CranBaseUrl"
}

function Invoke-DownloadWithProgress {
    param(
        [Parameter(Mandatory = $true)][string]$Url,
        [Parameter(Mandatory = $true)][string]$DestinationPath
    )

    Write-Log ("Downloading {0}" -f $Url)
    $request = [System.Net.HttpWebRequest]::Create($Url)
    $request.UserAgent = 'CelestialR-Installer/1.0 (Windows PowerShell)'
    $request.AllowAutoRedirect = $true
    $request.Timeout = 30000
    $request.ReadWriteTimeout = 60000

    $response = $null
    $inStream = $null
    $outStream = $null

    try {
        $response = $request.GetResponse()
        $totalBytes = $response.ContentLength
        $inStream = $response.GetResponseStream()
        $outStream = New-Object System.IO.FileStream($DestinationPath, [System.IO.FileMode]::Create, [System.IO.FileAccess]::Write, [System.IO.FileShare]::None)

        $buffer = New-Object byte[] 65536
        [int64]$totalRead = 0
        $stopwatch = [System.Diagnostics.Stopwatch]::StartNew()
        [int64]$lastUpdateMs = -1000

        while ($true) {
            $bytesRead = $inStream.Read($buffer, 0, $buffer.Length)
            if ($bytesRead -le 0) {
                break
            }
            $outStream.Write($buffer, 0, $bytesRead)
            $totalRead += $bytesRead

            $elapsedMs = $stopwatch.ElapsedMilliseconds
            if (($elapsedMs - $lastUpdateMs) -ge 250) {
                $lastUpdateMs = $elapsedMs
                $mbRead = $totalRead / 1MB
                if ($totalBytes -gt 0) {
                    $pct = [int][math]::Min(100, [math]::Floor(($totalRead * 100.0) / $totalBytes))
                    $mbTotal = $totalBytes / 1MB
                    $status = ("{0:N1} MB / {1:N1} MB ({2}%)" -f $mbRead, $mbTotal, $pct)
                    Write-Progress -Activity 'Downloading R for Windows' -Status $status -PercentComplete $pct
                } else {
                    $status = ("{0:N1} MB downloaded" -f $mbRead)
                    Write-Progress -Activity 'Downloading R for Windows' -Status $status
                }
            }
        }

        Write-Progress -Activity 'Downloading R for Windows' -Completed
        Write-Log ("Download complete ({0:N1} MB): {1}" -f ($totalRead / 1MB), $DestinationPath)
    } catch {
        Write-Progress -Activity 'Downloading R for Windows' -Completed
        if ($null -ne $outStream) {
            $outStream.Close()
            $outStream = $null
        }
        if (Test-Path -LiteralPath $DestinationPath) {
            Remove-Item -LiteralPath $DestinationPath -Force -ErrorAction SilentlyContinue
        }
        throw
    } finally {
        if ($null -ne $outStream) { $outStream.Dispose() }
        if ($null -ne $inStream)  { $inStream.Dispose() }
        if ($null -ne $response)  { $response.Close() }
    }
}

function Install-BaseR {
    $info = Resolve-LatestCranWindowsInstaller
    Write-Log ("Selected R {0} installer: {1}" -f $info.Version, $info.FileName)

    $tempDir = Join-Path ([System.IO.Path]::GetTempPath()) ("celestial-r-install-" + [guid]::NewGuid().ToString('N'))
    New-Item -ItemType Directory -Path $tempDir -Force | Out-Null
    $installerPath = Join-Path $tempDir $info.FileName

    try {
        Invoke-DownloadWithProgress -Url $info.Url -DestinationPath $installerPath

        Write-Log 'Verifying Authenticode digital signature...'
        $sig = Get-AuthenticodeSignature -FilePath $installerPath
        $signer = if ($null -ne $sig.SignerCertificate) { $sig.SignerCertificate.Subject } else { '(none)' }
        Write-Log ("Signature status: {0}; Signer: {1}" -f $sig.Status, $signer)
        if ($sig.Status -ne [System.Management.Automation.SignatureStatus]::Valid) {
            throw ("Authenticode signature verification failed (Status={0}, Message={1}). Aborting installation." -f $sig.Status, $sig.StatusMessage)
        }

        Write-Log 'Installing R silently for the current user (no administrator rights required)...'
        $installArgs = @('/VERYSILENT', '/SUPPRESSMSGBOXES', '/NORESTART', '/CURRENTUSER')
        $proc = Start-Process -FilePath $installerPath -ArgumentList $installArgs -Wait -PassThru
        if ($proc.ExitCode -ne 0) {
            throw ("R installer exited with code {0}." -f $proc.ExitCode)
        }
        Write-Log 'Base R installation finished.'
    } finally {
        if (Test-Path -LiteralPath $tempDir) {
            Remove-Item -LiteralPath $tempDir -Recurse -Force -ErrorAction SilentlyContinue
        }
    }
}

function Invoke-RscriptLogged {
    param(
        [Parameter(Mandatory = $true)][string]$RscriptPath,
        [Parameter(Mandatory = $true)][string[]]$Arguments
    )
    $prevEap = $ErrorActionPreference
    $ErrorActionPreference = 'Continue'
    $writer = $null
    try {
        $fs = New-Object System.IO.FileStream($LogFile, [System.IO.FileMode]::Append, [System.IO.FileAccess]::Write, [System.IO.FileShare]::ReadWrite)
        $writer = New-Object System.IO.StreamWriter($fs, [System.Text.Encoding]::UTF8)
        $writer.AutoFlush = $true

        $global:LASTEXITCODE = 0
        & $RscriptPath @Arguments 2>&1 | ForEach-Object {
            $line = if ($_ -is [System.Management.Automation.ErrorRecord]) {
                $_.Exception.Message
            } else {
                [string]$_
            }
            Write-Host $line
            $writer.WriteLine($line)
        }
        return $LASTEXITCODE
    } finally {
        if ($null -ne $writer) { $writer.Dispose() }
        $ErrorActionPreference = $prevEap
    }
}

function Test-CorePackagesInstalled {
    param(
        [Parameter(Mandatory = $true)][string]$RscriptPath,
        [Parameter(Mandatory = $true)][string]$RootPath
    )
    $script = Join-Path $RootPath 'scripts\check-environment.R'
    return ((Invoke-RscriptLogged -RscriptPath $RscriptPath -Arguments @('--vanilla', $script, $RootPath)) -eq 0)
}

# ============================================================================
# Main
# ============================================================================
try {
    Write-Log ("=== {0} Installer & Launcher (Windows) ===" -f $AppName)
    Write-Log ("App root: {0}" -f $AppRoot)
    Write-Log ("Log file: {0}" -f $LogFile)

    $installDepsScript = Join-Path $AppRoot 'scripts\install-dependencies.R'
    $launchAppScript = Join-Path $AppRoot 'scripts\launch-app.R'
    if (-not (Test-Path -LiteralPath $launchAppScript -PathType Leaf)) {
        Fail-WithMessage ("Launch script not found: {0}" -f $launchAppScript)
    }

    # 1. Locate R >= 4.1
    $rInfo = Find-ExistingR
    if ($null -eq $rInfo) {
        Write-Log ("No R >= {0} installation found. Installing base R..." -f $MinRVersion)
        # 2. Install base R silently (per-user)
        Install-BaseR
        $rInfo = Find-ExistingR
        if ($null -eq $rInfo) {
            Fail-WithMessage 'R installation completed, but Rscript.exe (>= 4.1) could not be found under %LOCALAPPDATA%\Programs\R or Program Files.'
        }
    }
    $Rscript = $rInfo.Path
    Write-Log ("Using R {0}: {1}" -f $rInfo.Version, $Rscript)

    # 3. Check and install missing core R packages
    Write-Log 'Checking core R packages...'
    if (-not (Test-CorePackagesInstalled -RscriptPath $Rscript -RootPath $AppRoot)) {
        if (-not (Test-Path -LiteralPath $installDepsScript -PathType Leaf)) {
            Fail-WithMessage ("Dependency installer script not found: {0}" -f $installDepsScript)
        }
        Write-Log 'Installing core R packages (this may take several minutes on first run)...'
        $depsExit = Invoke-RscriptLogged -RscriptPath $Rscript -Arguments @($installDepsScript, $AppRoot, 'core')
        if ($depsExit -ne 0) {
            Fail-WithMessage ("Core package installation failed with exit code {0}." -f $depsExit)
        }
        Write-Log 'Core R packages installed successfully.'
    } else {
        Write-Log 'Core R packages are already installed.'
    }

    # 4. Launch Celestial R
    Write-Log ("Launching {0} at http://{1}:{2}/ ..." -f $AppName, $HostAddr, $Port)
    $env:CELESTIAL_ALLOW_INSTALL = 'false'
    $launchExit = Invoke-RscriptLogged -RscriptPath $Rscript -Arguments @($launchAppScript, $AppRoot, $HostAddr, $Port, $OpenBrowser)
    if ($launchExit -ne 0) {
        Fail-WithMessage ("{0} exited with code {1}." -f $AppName, $launchExit) -ExitCode $launchExit
    }
    Write-Log ("{0} exited cleanly." -f $AppName)
} catch {
    Fail-WithMessage $_.Exception.Message
}
