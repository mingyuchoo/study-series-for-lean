#!/usr/bin/env pwsh
<#
.SYNOPSIS
Release pipeline for Windows 11:
dependencies -> format -> lint -> build -> test -> bundle -> installer

.DESCRIPTION
Outputs (in dist\):
  leanjournal-<ver>-windows-<arch>.zip        portable bundle
  leanjournal-<ver>-windows-<arch>-setup.exe  Inno Setup installer (per-user, adds to PATH)

.PARAMETER SkipDeps
Do not install elan, the Lean toolchain, or Inno Setup; fail or skip if they are missing.
#>
[CmdletBinding()]
param(
    [switch]$SkipDeps
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$AppName = 'leanjournal'
$AppDisplayName = 'LeanJournal'
$AppPublisher = 'mingyuchoo'
$AppUrl = 'https://github.com/mingyuchoo/study-series-for-lean'
# Identifies the installed app for upgrades and uninstall; never change it.
$AppGuid = '{{6F2B5C1E-8A47-4D0B-9E63-2C7A1F4D9B50}'

$ScriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
$ProjectRoot = Split-Path -Parent $ScriptDir
$DistDir = Join-Path $ProjectRoot 'dist'
$WorkDir = Join-Path $DistDir '.work'

function Test-Command {
    param([Parameter(Mandatory = $true)][string]$Name)
    return [bool](Get-Command $Name -ErrorAction SilentlyContinue)
}

function Invoke-Step {
    param(
        [Parameter(Mandatory = $true)][string]$Label,
        [Parameter(Mandatory = $true)][scriptblock]$Command
    )

    Write-Host ""
    Write-Host "==> $Label"
    $global:LASTEXITCODE = 0
    & $Command
    if ($LASTEXITCODE -ne 0) {
        throw "Step failed ($Label) with exit code $LASTEXITCODE."
    }
}

function Find-InnoSetup {
    $command = Get-Command iscc -ErrorAction SilentlyContinue
    if ($command) { return $command.Source }
    $candidates = @(
        (Join-Path ${env:ProgramFiles(x86)} 'Inno Setup 6\ISCC.exe'),
        (Join-Path $env:ProgramFiles 'Inno Setup 6\ISCC.exe'),
        (Join-Path $env:LOCALAPPDATA 'Programs\Inno Setup 6\ISCC.exe')
    )
    foreach ($candidate in $candidates) {
        if (Test-Path $candidate) { return $candidate }
    }
    return $null
}

function Install-Elan {
    $elanBin = Join-Path $env:USERPROFILE '.elan\bin'
    if (-not (Test-Command elan)) {
        if (-not (Test-Path (Join-Path $elanBin 'elan.exe'))) {
            Write-Host 'Installing elan (Lean toolchain manager)...'
            $tempDir = Join-Path ([System.IO.Path]::GetTempPath()) ("leanjournal-elan-" + [System.IO.Path]::GetRandomFileName())
            New-Item -ItemType Directory -Path $tempDir -Force | Out-Null
            $installer = Join-Path $tempDir 'elan-init.ps1'
            try {
                [Net.ServicePointManager]::SecurityProtocol = [Net.ServicePointManager]::SecurityProtocol -bor [Net.SecurityProtocolType]::Tls12
                Invoke-WebRequest -Uri 'https://elan.lean-lang.org/elan-init.ps1' -OutFile $installer
                & $installer -NoPrompt 1 -DefaultToolchain none
                if ($LASTEXITCODE -ne 0) { throw "elan installation failed with exit code $LASTEXITCODE." }
            }
            finally {
                Remove-Item $tempDir -Recurse -Force -ErrorAction SilentlyContinue
            }
        }
        $env:PATH = "$elanBin;$env:PATH"
    }
}

function Install-InnoSetup {
    if (Find-InnoSetup) { return }
    if (-not (Test-Command winget)) {
        Write-Warning 'winget not found; install Inno Setup 6 manually to build the installer.'
        return
    }
    Write-Host 'Installing Inno Setup...'
    winget install --exact --id JRSoftware.InnoSetup --silent `
        --accept-package-agreements --accept-source-agreements
    if ($LASTEXITCODE -ne 0) {
        Write-Warning "winget could not install Inno Setup (exit code $LASTEXITCODE)."
        $global:LASTEXITCODE = 0
    }
}

Push-Location $ProjectRoot
try {
    $arch = switch ($env:PROCESSOR_ARCHITECTURE) {
        'AMD64' { 'x86_64' }
        'ARM64' { 'aarch64' }
        default { throw "Unsupported architecture '$($env:PROCESSOR_ARCHITECTURE)'." }
    }

    Invoke-Step -Label '[1/7] Installing dependencies...' -Command {
        if ($SkipDeps) {
            Write-Host 'Skipped (-SkipDeps).'
            return
        }
        if (-not (Test-Command git)) {
            if (-not (Test-Command winget)) { throw "'git' was not found on PATH. Please install Git for Windows." }
            winget install --exact --id Git.Git --silent `
                --accept-package-agreements --accept-source-agreements
            if ($LASTEXITCODE -ne 0) { return }
            $env:PATH = "$(Join-Path $env:ProgramFiles 'Git\cmd');$env:PATH"
        }
        Install-Elan
        Install-InnoSetup
        # Running any toolchain binary inside the project makes elan install the
        # version pinned in lean-toolchain.
        lean --version
        if ($LASTEXITCODE -ne 0) { return }
        # Fetch and build the Lake packages pinned in lake-manifest.json (lean-fmt).
        lake build lean-fmt/lean-fmt
    }

    if (-not (Test-Command lake)) {
        throw "'lake' was not found on PATH. Please install Lean 4 via elan."
    }

    $lakefile = Get-Content (Join-Path $ProjectRoot 'lakefile.lean') -Raw
    if ($lakefile -notmatch 'version := v!"([^"]+)"') {
        throw 'Could not read the package version from lakefile.lean.'
    }
    $version = $Matches[1]
    Write-Host "Releasing $AppName $version for windows/$arch"

    Invoke-Step -Label '[2/7] Formatting code...' -Command {
        lake exe lean-fmt format
    }

    Invoke-Step -Label '[3/7] Linting code...' -Command {
        lake exe lean-fmt check --fix
        if ($LASTEXITCODE -ne 0) { return }
        lake lint
    }

    Invoke-Step -Label '[4/7] Building project...' -Command {
        lake build
    }

    Invoke-Step -Label '[5/7] Running tests...' -Command {
        lake test
    }

    $binary = Join-Path $ProjectRoot ".lake\build\bin\$AppName.exe"
    if (-not (Test-Path $binary)) {
        throw "Built executable not found at $binary."
    }

    $bundleName = "$AppName-$version-windows-$arch"
    $bundleDir = Join-Path $WorkDir $bundleName
    $artifacts = @()

    Invoke-Step -Label '[6/7] Bundling...' -Command {
        if (Test-Path $WorkDir) { Remove-Item $WorkDir -Recurse -Force }
        New-Item -ItemType Directory -Path (Join-Path $bundleDir 'bin') -Force | Out-Null
        Copy-Item $binary (Join-Path $bundleDir "bin\$AppName.exe")
        Copy-Item (Join-Path $ProjectRoot 'README.md') (Join-Path $bundleDir 'README.md')

        # Smoke-test the bundled binary before packaging it.
        & (Join-Path $bundleDir "bin\$AppName.exe") --help | Out-Null
        if ($LASTEXITCODE -ne 0) { return }

        $zip = Join-Path $DistDir "$bundleName.zip"
        if (Test-Path $zip) { Remove-Item $zip -Force }
        Compress-Archive -Path $bundleDir -DestinationPath $zip
        Write-Host "Created $zip"
    }
    $artifacts += Join-Path $DistDir "$bundleName.zip"

    Invoke-Step -Label '[7/7] Creating installer...' -Command {
        $iscc = Find-InnoSetup
        if (-not $iscc) {
            Write-Warning 'Inno Setup (ISCC.exe) not found; skipping the installer.'
            return
        }

        $architectures = if ($arch -eq 'aarch64') { 'arm64' } else { 'x64compatible' }
        $issPath = Join-Path $WorkDir "$AppName.iss"
        $iss = @"
[Setup]
AppId=$AppGuid
AppName=$AppDisplayName
AppVersion=$version
AppPublisher=$AppPublisher
AppPublisherURL=$AppUrl
DefaultDirName={autopf}\$AppDisplayName
DefaultGroupName=$AppDisplayName
DisableProgramGroupPage=yes
PrivilegesRequired=lowest
ArchitecturesAllowed=$architectures
ArchitecturesInstallIn64BitMode=$architectures
ChangesEnvironment=yes
OutputDir=$DistDir
OutputBaseFilename=$bundleName-setup
Compression=lzma2
SolidCompression=yes
WizardStyle=modern

[Files]
Source: "$bundleDir\bin\$AppName.exe"; DestDir: "{app}\bin"; Flags: ignoreversion
Source: "$bundleDir\README.md"; DestDir: "{app}"; Flags: ignoreversion

[Icons]
Name: "{group}\$AppDisplayName"; Filename: "{app}\bin\$AppName.exe"
Name: "{group}\Uninstall $AppDisplayName"; Filename: "{uninstallexe}"

[Tasks]
Name: "addtopath"; Description: "Add $AppName to the PATH"

[Registry]
Root: HKCU; Subkey: "Environment"; ValueType: expandsz; ValueName: "Path"; ValueData: "{olddata};{app}\bin"; Tasks: addtopath; Check: NeedsAddPath(ExpandConstant('{app}\bin'))

[Code]
function NeedsAddPath(Dir: string): Boolean;
var
  Paths: string;
begin
  if not RegQueryStringValue(HKEY_CURRENT_USER, 'Environment', 'Path', Paths) then
  begin
    Result := True;
    exit;
  end;
  Result := Pos(';' + Lowercase(Dir) + ';', ';' + Lowercase(Paths) + ';') = 0;
end;

procedure CurUninstallStepChanged(CurUninstallStep: TUninstallStep);
var
  Paths, Dir: string;
  Index: Integer;
begin
  if CurUninstallStep <> usPostUninstall then exit;
  if not RegQueryStringValue(HKEY_CURRENT_USER, 'Environment', 'Path', Paths) then exit;
  Dir := ExpandConstant('{app}\bin');
  Index := Pos(';' + Lowercase(Dir) + ';', ';' + Lowercase(Paths) + ';');
  if Index = 0 then exit;
  if Index = 1 then
    Delete(Paths, 1, Length(Dir) + 1)
  else
    Delete(Paths, Index - 1, Length(Dir) + 1);
  RegWriteExpandStringValue(HKEY_CURRENT_USER, 'Environment', 'Path', Paths);
end;
"@
        Set-Content -Path $issPath -Value $iss -Encoding UTF8
        & $iscc /Qp $issPath
    }
    $setup = Join-Path $DistDir "$bundleName-setup.exe"
    if (Test-Path $setup) { $artifacts += $setup }

    Remove-Item $WorkDir -Recurse -Force

    # Checksums for everything produced by this run.
    $sumsPath = Join-Path $DistDir "SHA256SUMS-windows-$arch.txt"
    $artifacts |
        ForEach-Object { '{0}  {1}' -f (Get-FileHash $_ -Algorithm SHA256).Hash.ToLower(), (Split-Path $_ -Leaf) } |
        Set-Content -Path $sumsPath -Encoding ASCII

    Write-Host ""
    Write-Host 'Release artifacts:'
    foreach ($artifact in $artifacts) { Write-Host "  $artifact" }
    Write-Host "  $sumsPath"
}
finally {
    Pop-Location
}
