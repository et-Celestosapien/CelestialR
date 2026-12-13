#Requires -Version 5.1
<#
.SYNOPSIS
  Install Celestial R dependencies and launch the Shiny application.

.DESCRIPTION
  Locates R on Windows, checks the project library, installs only when needed,
  then starts the app. First-time setup can take several minutes; later launches
  are fast. Use -Update to refresh all packages to their latest versions.

.PARAMETER Locked
  Restore exact package versions from renv.lock instead of installing the latest
  compatible releases. Use for reproducible deployments.

.PARAMETER InstallOnly
  Install dependencies and exit without launching the app.

.PARAMETER SkipInstall
  Advanced: launch without checking or installing packages (fails if packages are missing).

.PARAMETER Update
  Refresh all packages to their latest compatible versions before launch.

.PARAMETER BindAddress
  Shiny host binding (default: 127.0.0.1).

.PARAMETER Port
  Shiny port (default: 3838).

.PARAMETER NoBrowser
  Do not open a browser window when the app starts.

.EXAMPLE
  .\Launch-CelestialR.ps1

.EXAMPLE
  .\Launch-CelestialR.ps1 -InstallOnly

.EXAMPLE
  .\Launch-CelestialR.ps1 -Update -InstallOnly
#>
[CmdletBinding()]
param(
    [switch]$InstallOnly,
    [switch]$SkipInstall,
    [switch]$Update,
    [switch]$Locked,
    [string]$BindAddress = "127.0.0.1",
    [int]$Port = 3838,
    [switch]$NoBrowser
)

$ErrorActionPreference = "Stop"

$AppRoot = $PSScriptRoot
Set-Location -LiteralPath $AppRoot

function Write-Step([string]$Message) {
    Write-Host ""
    Write-Host ">> $Message" -ForegroundColor Cyan
}

function Write-Ok([string]$Message) {
    Write-Host "   $Message" -ForegroundColor Green
}

function Find-Rscript {
    $fromPath = Get-Command Rscript.exe -ErrorAction SilentlyContinue
    if ($fromPath) {
        return $fromPath.Source
    }

    $searchRoots = @(
        $env:ProgramFiles,
        ${env:ProgramFiles(x86)}
    ) | Where-Object { $_ -and (Test-Path $_) }

    $candidates = foreach ($root in $searchRoots) {
        $rRoot = Join-Path $root "R"
        if (-not (Test-Path $rRoot)) { continue }
        Get-ChildItem -Path $rRoot -Directory -Filter "R-*" -ErrorAction SilentlyContinue |
            ForEach-Object {
                $candidate = Join-Path $_.FullName "bin\Rscript.exe"
                if (Test-Path $candidate) {
                    [PSCustomObject]@{
                        Path = $candidate
                        Version = [version]($_.Name -replace '^R-', '')
                    }
                }
            }
    }

    if (-not $candidates) {
        return $null
    }

    return ($candidates | Sort-Object Version -Descending | Select-Object -First 1).Path
}

function Get-RVersion([string]$RscriptPath) {
    $versionText = & $RscriptPath --vanilla -e "cat(as.character(getRversion()))"
    if (-not $versionText) {
        throw "Could not determine R version from: $RscriptPath"
    }
    return [version]$versionText.Trim()
}

Write-Step "Celestial R launcher"
Write-Ok "Project: $AppRoot"

$Rscript = Find-Rscript
if (-not $Rscript) {
    throw @"
Rscript was not found. Install R 4.1+ from https://cran.r-project.org/
and ensure R\bin is on your PATH, then run this script again.
"@
}

$rVersion = Get-RVersion $Rscript
if ($rVersion -lt [version]"4.1.0") {
    throw "R 4.1.0 or newer is required. Found R $rVersion at $Rscript"
}
Write-Ok "Using R $rVersion"
Write-Ok "Rscript: $Rscript"

$installScript = Join-Path $AppRoot "scripts\install-dependencies.R"
$checkScript = Join-Path $AppRoot "scripts\check-environment.R"
$launchScript = Join-Path $AppRoot "scripts\launch-app.R"

$runInstall = $false
$installMode = "missing"

if ($SkipInstall) {
    $runInstall = $false
} elseif ($InstallOnly -or $Update -or $Locked) {
    $runInstall = $true
    if ($Locked) { $installMode = "locked" }
    elseif ($Update) { $installMode = "update" }
    else { $installMode = "missing" }
} elseif (Test-Path -LiteralPath $checkScript) {
    Write-Ok "Checking project library..."
    & $Rscript --vanilla $checkScript $AppRoot | Out-Null
    $checkExit = $LASTEXITCODE
    if ($null -eq $checkExit) { $checkExit = 1 }
    $runInstall = ($checkExit -ne 0)
} else {
    $runInstall = $true
}

if ($runInstall) {
    if (-not (Test-Path -LiteralPath $installScript)) {
        throw "Missing install script: $installScript"
    }

    if ($installMode -eq "update") {
        Write-Step "Updating all packages (may take several minutes)..."
    } elseif ($installMode -eq "locked") {
        Write-Step "Restoring pinned packages from renv.lock..."
    } else {
        Write-Step "First-time setup: installing missing packages (may take several minutes)..."
    }
    Write-Ok "Close other R/RStudio sessions if installs fail with a library lock."
    & $Rscript --vanilla $installScript $AppRoot $installMode
    if ($LASTEXITCODE -ne 0) {
        throw "Dependency installation failed (exit code $LASTEXITCODE)."
    }
    Write-Ok "Environment ready"
} else {
    Write-Ok "Project library ready - launching"
}

if ($InstallOnly) {
    Write-Ok "Install-only mode complete."
    exit 0
}

if (-not (Test-Path -LiteralPath $launchScript)) {
    throw "Missing launch script: $launchScript"
}

Write-Step "Starting Celestial R at http://${BindAddress}:${Port}/"
$browserFlag = if ($NoBrowser) { "FALSE" } else { "TRUE" }
$env:CELESTIAL_ALLOW_INSTALL = "false"

& $Rscript --vanilla $launchScript $AppRoot $BindAddress $Port $browserFlag
if ($LASTEXITCODE -ne 0) {
    throw "Application exited with code $LASTEXITCODE."
}
