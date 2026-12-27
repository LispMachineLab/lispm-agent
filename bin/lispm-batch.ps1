# Copyright (C) 2026  Ryan.K
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# lispm-batch.ps1: run a LispM agent turn headlessly in batch Emacs on Windows.

$ErrorActionPreference = 'Stop'

foreach ($a in $args) {
    if ($a -eq '-h' -or $a -eq '--help') {
        Write-Output @"
Usage: lispm-batch [OPTIONS] [PROMPT...]

Run a LispM agent turn headlessly in batch Emacs and record per-call token
and prompt-cache telemetry compatible with FrontierHarness (Harbor / Pier).

Options:
  -p, --prompt TEXT          Task instruction to execute
  -f, --prompt-file FILE     Read task instruction from FILE
  -C, --cwd DIR              Agent root directory (default: current directory)
  -m, --model MODEL          Model or LiteLLM `<provider>/<model>' string
      --provider NAME        Provider route (openai, anthropic, fireworks_ai,
                             moonshot, openrouter, together_ai, deepseek)
      --api API              Protocol (`openai' or `anthropic')
      --url BASE_URL         API base URL override
      --key-env VAR          Environment variable holding the API key
      --max-steps N          Maximum model steps in the turn (default: 60)
      --max-tokens N         Maximum output tokens per response (default: 64000)
      --effort LEVEL         Reasoning effort (low, medium, high, xhigh, max)
      --timeout SECONDS      Wall-clock timeout in seconds (default: 1800)
  -o, --output-dir DIR       Write lispm-calls.jsonl, lispm-usage.json,
                             result.json and session.org to DIR
      --calls-file FILE      Write per-call JSONL telemetry to FILE
      --usage-file FILE      Write cumulative usage JSON to FILE
      --result-file FILE     Write final run result JSON to FILE
      --transcript-file FILE Copy the Org session transcript to FILE
      --json                 Print final result JSON to stdout instead of reply
  -h, --help                 Show this help message
"@
        exit 0
    }
}

$scriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
$rootDir = Split-Path -Parent $scriptDir
$parentDir = Split-Path -Parent $rootDir
$lispmRoot = Split-Path -Parent $parentDir

function Resolve-Emacs {
    if (-not [string]::IsNullOrWhiteSpace($env:EMACS)) {
        return $env:EMACS
    }
    foreach ($name in @('emacs.exe', 'emacs')) {
        $cmd = Get-Command $name -ErrorAction SilentlyContinue
        if ($cmd) { return $cmd.Source }
    }
    $candidates = @(
        (Join-Path $env:LOCALAPPDATA 'Programs\Emacs\bin\emacs.exe'),
        'C:\msys64\ucrt64\bin\emacs.exe',
        'C:\msys64\mingw64\bin\emacs.exe'
    )
    if (-not [string]::IsNullOrWhiteSpace($env:ProgramFiles)) {
        $pfEmacs = Get-ChildItem -Path $env:ProgramFiles -Filter 'emacs*' -Directory -ErrorAction SilentlyContinue |
            ForEach-Object { Join-Path $_.FullName 'bin\emacs.exe' }
        $candidates += $pfEmacs
    }
    foreach ($c in $candidates) {
        if (-not [string]::IsNullOrWhiteSpace($c) -and (Test-Path -LiteralPath $c -PathType Leaf)) {
            return $c
        }
    }
    return 'emacs.exe'
}

$emacs = Resolve-Emacs
$uiLisp = if ($env:UI_LISP) { $env:UI_LISP } else { Join-Path $parentDir 'lispm-ui' }
$agentsLisp = if ($env:AGENTS_LISP) { $env:AGENTS_LISP } else { Join-Path $parentDir 'lispm-agents\lisp' }
$kernelDir = if ($env:LISPM_KERNEL) { $env:LISPM_KERNEL } else { Join-Path $parentDir 'lispm-kernel' }
$kernelLisp = if ($env:KERNEL_LISP) { $env:KERNEL_LISP } else { Join-Path $kernelDir 'lisp' }

$authLisp = $env:AUTH_LISP
if ([string]::IsNullOrWhiteSpace($authLisp)) {
    $authLisp = Join-Path $parentDir 'lispm-auth'
    if (-not (Test-Path -LiteralPath $authLisp -PathType Container)) {
        $compDirs = @(
            (Join-Path $lispmRoot 'user\lispm-desktop-components'),
            $(if ($env:LISPM_HOME) { Join-Path $env:LISPM_HOME 'user\lispm-desktop-components' }),
            $(if ($env:USERPROFILE) { Join-Path $env:USERPROFILE '.lispm\user\lispm-desktop-components' })
        )
        foreach ($comp in $compDirs) {
            if ([string]::IsNullOrWhiteSpace($comp) -or -not (Test-Path -LiteralPath $comp -PathType Container)) { continue }
            $latest = Get-ChildItem -LiteralPath $comp -Filter 'lispm-auth-*' -Directory -ErrorAction SilentlyContinue |
                Sort-Object Name | Select-Object -Last 1
            if ($latest) {
                $authLisp = $latest.FullName
                break
            }
        }
    }
}

$pkgDir = $env:LISPM_PACKAGE_USER_DIR
if ([string]::IsNullOrWhiteSpace($pkgDir)) {
    $repoDeps = Join-Path $rootDir '.deps'
    if (Test-Path -LiteralPath $repoDeps -PathType Container) {
        $pkgDir = $repoDeps
    } else {
        $elpaDirs = @(
            (Join-Path $lispmRoot 'user\elpa'),
            $(if ($env:LISPM_HOME) { Join-Path $env:LISPM_HOME 'user\elpa' }),
            $(if ($env:USERPROFILE) { Join-Path $env:USERPROFILE '.lispm\user\elpa' })
        )
        foreach ($elpa in $elpaDirs) {
            if (-not [string]::IsNullOrWhiteSpace($elpa) -and (Test-Path -LiteralPath $elpa -PathType Container)) {
                $pkgDir = $elpa
                break
            }
        }
    }
}

if ([string]::IsNullOrWhiteSpace($env:LISPM_KERNEL_PROGRAM)) {
    foreach ($kexe in @(
        (Join-Path $kernelDir 'build\lispm-kernel.exe'),
        (Join-Path $kernelDir 'target\release\lispm-kernel.exe')
    )) {
        if (Test-Path -LiteralPath $kexe -PathType Leaf) {
            $env:LISPM_KERNEL_PROGRAM = $kexe
            break
        }
    }
}

$emacsArgs = [System.Collections.Generic.List[string]]::new()
$emacsArgs.Add('-Q')
$emacsArgs.Add('--batch')
if (-not [string]::IsNullOrWhiteSpace($pkgDir)) {
    $env:LISPM_BATCH_PKG_DIR = $pkgDir
    $emacsArgs.Add('--eval')
    $emacsArgs.Add('(progn (require (quote package)) (setq package-user-dir (getenv (symbol-name (quote LISPM_BATCH_PKG_DIR)))) (package-initialize))')
}
foreach ($lp in @($uiLisp, $authLisp, $agentsLisp, $kernelLisp, (Join-Path $rootDir 'lisp'))) {
    $emacsArgs.Add('-L')
    $emacsArgs.Add($lp)
}
$emacsArgs.Add('-l')
$emacsArgs.Add('lispm')
$emacsArgs.Add('-f')
$emacsArgs.Add('lispm-batch-main')
$emacsArgs.Add('--')
foreach ($a in $args) {
    $emacsArgs.Add([string]$a)
}

& $emacs @emacsArgs
exit $LASTEXITCODE
