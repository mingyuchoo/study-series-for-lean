#!/usr/bin/env pwsh
[CmdletBinding()]
param(
    [Parameter(ValueFromRemainingArguments = $true)]
    [string[]]$AppArgs = @()
)

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$ScriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
$ProjectRoot = Split-Path -Parent $ScriptDir

if (-not (Get-Command lake -ErrorAction SilentlyContinue)) {
    Write-Error "Error: 'lake' was not found on PATH. Please install Lean 4 via elan."
    exit 1
}

function Invoke-Step {
    param(
        [Parameter(Mandatory = $true)]
        [string]$Label,
        [Parameter(Mandatory = $true)]
        [scriptblock]$Command
    )

    Write-Host "==> $Label"
    & $Command
    if ($LASTEXITCODE -ne 0) {
        throw "Step failed ($Label) with exit code $LASTEXITCODE."
    }
}

Push-Location $ProjectRoot
try {
    $MathlibOlean = [System.IO.Path]::Combine(
        $ProjectRoot, '.lake', 'packages', 'mathlib', '.lake', 'build', 'lib', 'lean', 'Mathlib.olean'
    )
    if (-not (Test-Path -LiteralPath $MathlibOlean)) {
        Invoke-Step -Label '[0/5] Fetching Mathlib cache...' -Command {
            lake exe cache get
        }
    }

    Invoke-Step -Label '[1/5] Formatting code...' -Command {
        lake exe lean-fmt format
    }

    Invoke-Step -Label '[2/5] Linting code...' -Command {
        lake exe lean-fmt check --fix
        if ($LASTEXITCODE -ne 0) { return }
        lake lint
        if ($LASTEXITCODE -ne 0) { return }
        lake exe batteries/runLinter MyMathlibProject
    }

    Invoke-Step -Label '[3/5] Building project...' -Command {
        lake build
    }

    Invoke-Step -Label '[4/5] Running tests...' -Command {
        lake test
    }

    Invoke-Step -Label '[5/5] Running application...' -Command {
        if ($AppArgs.Count -gt 0) {
            lake exe mymathlibproject @AppArgs
        } else {
            lake exe mymathlibproject
        }
    }
}
finally {
    Pop-Location
}
