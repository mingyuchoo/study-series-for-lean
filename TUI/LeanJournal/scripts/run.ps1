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
    Invoke-Step -Label '[1/6] Formatting code...' -Command {
        lake exe lean-fmt format
    }

    Invoke-Step -Label '[2/6] Linting code...' -Command {
        lake exe lean-fmt check --fix
        if ($LASTEXITCODE -ne 0) { return }
        lake lint
    }

    Invoke-Step -Label '[3/6] Building project...' -Command {
        lake build
    }

    Invoke-Step -Label '[4/6] Running tests...' -Command {
        lake test
    }

    Invoke-Step -Label '[5/6] Checking coverage of the pure layers...' -Command {
        lake exe coverage
    }

    Invoke-Step -Label '[6/6] Running application...' -Command {
        if ($AppArgs.Count -gt 0) {
            lake exe leanjournal @AppArgs
        } else {
            lake exe leanjournal
        }
    }
}
finally {
    Pop-Location
}
