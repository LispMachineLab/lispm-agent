# Copyright (C) 2026  Ryan.K
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# lispm-tool.ps1: call the tools LispM serves an agent on Windows.

$ErrorActionPreference = 'Stop'
[Console]::InputEncoding = [System.Text.UTF8Encoding]::new($false)
[Console]::OutputEncoding = [System.Text.UTF8Encoding]::new($false)

Add-Type -AssemblyName System.Net.Http

if ($args.Count -ge 1 -and ($args[0] -eq '-h' -or $args[0] -eq '--help')) {
    Write-Output "lispm-tool               who you are among the agents, and the tools"
    Write-Output "lispm-tool NAME [INPUT]  call the tool NAME; INPUT is a JSON object,"
    Write-Output "                         or - to read it from standard input"
    exit 0
}

function Fail([string]$Message, [int]$Code = 2) {
    [Console]::Error.WriteLine("lispm-tool: $Message")
    exit $Code
}

function Get-LispmBaseDirs {
    $dirs = [System.Collections.Generic.List[string]]::new()
    foreach ($candidate in @($env:HOME, $env:USERPROFILE, $env:APPDATA)) {
        if (-not [string]::IsNullOrWhiteSpace($candidate)) {
            $p = Join-Path $candidate '.lispm'
            if (-not $dirs.Contains($p)) { $dirs.Add($p) }
        }
    }
    return $dirs
}

function Test-PidAlive([string]$PidText) {
    if ([string]::IsNullOrWhiteSpace($PidText)) { return $true }
    $pidNum = 0
    if (-not [int]::TryParse($PidText.Trim(), [ref]$pidNum) -or $pidNum -le 0) {
        return $false
    }
    try {
        $null = Get-Process -Id $pidNum -ErrorAction Stop
        return $true
    } catch {
        return $false
    }
}

function Normalize-Dir([string]$Path) {
    if ([string]::IsNullOrWhiteSpace($Path)) { return '' }
    try { $full = [System.IO.Path]::GetFullPath($Path) } catch { $full = $Path }
    return $full.TrimEnd('\', '/').Replace('\', '/')
}

$Directory = Normalize-Dir (Get-Location).Path
if ($Directory.Contains("`n") -or $Directory.Contains("`r")) {
    Fail 'working directory contains newline'
}

function Resolve-ServerFile {
    if (-not [string]::IsNullOrWhiteSpace($env:LISPM_TOOL_SERVER)) {
        return $env:LISPM_TOOL_SERVER
    }
    $peerDirs = [System.Collections.Generic.List[string]]::new()
    if (-not [string]::IsNullOrWhiteSpace($env:LISPM_PEERS)) {
        $peerDirs.Add($env:LISPM_PEERS)
    } else {
        foreach ($base in (Get-LispmBaseDirs)) {
            $peerDirs.Add((Join-Path $base 'peers'))
        }
    }
    foreach ($pdir in $peerDirs) {
        if (-not (Test-Path -LiteralPath $pdir -PathType Container)) { continue }
        foreach ($item in (Get-ChildItem -LiteralPath $pdir -Filter '*=*' -File -ErrorAction SilentlyContinue)) {
            $idx = $item.Name.IndexOf('=')
            if ($idx -le 0) { continue }
            $varName = $item.Name.Substring(0, $idx)
            $val = $item.Name.Substring($idx + 1)
            if ($varName -notmatch '^[A-Za-z_][A-Za-z0-9_]*$') { continue }
            $current = [Environment]::GetEnvironmentVariable($varName)
            if (-not [string]::IsNullOrEmpty($current)) {
                $encoded = $current.Replace('%', '%25').Replace(':', '%3A')
                if ($encoded -eq $val) {
                    return $item.FullName
                }
            }
        }
    }

    if (-not [string]::IsNullOrWhiteSpace($env:LISPM_MCP_SERVER)) {
        if (Test-Path -LiteralPath $env:LISPM_MCP_SERVER -PathType Leaf) {
            return $env:LISPM_MCP_SERVER
        }
        return $null
    }

    $serverDirs = [System.Collections.Generic.List[string]]::new()
    if (-not [string]::IsNullOrWhiteSpace($env:LISPM_MCP_SERVERS)) {
        $serverDirs.Add($env:LISPM_MCP_SERVERS)
    } else {
        foreach ($base in (Get-LispmBaseDirs)) {
            $serverDirs.Add((Join-Path $base 'mcp-servers'))
        }
    }

    $bestFile = $null
    $bestLen = -1
    $firstFile = $null
    $dirLower = $Directory.ToLowerInvariant()

    foreach ($sdir in $serverDirs) {
        if (-not (Test-Path -LiteralPath $sdir -PathType Container)) { continue }
        foreach ($item in (Get-ChildItem -LiteralPath $sdir -Filter '*.server' -File -ErrorAction SilentlyContinue | Sort-Object Name)) {
            $lines = @(Get-Content -LiteralPath $item.FullName -Encoding UTF8 -ErrorAction SilentlyContinue | ForEach-Object { $_.Trim() })
            if ($lines.Count -lt 2) { continue }
            $u = $lines[0]; $t = $lines[1]
            $p = if ($lines.Count -ge 3) { $lines[2] } else { '' }
            $r = if ($lines.Count -ge 4) { $lines[3] } else { '' }
            if ([string]::IsNullOrWhiteSpace($u) -or [string]::IsNullOrWhiteSpace($t)) { continue }
            if (-not (Test-PidAlive $p)) { continue }
            if (-not [string]::IsNullOrWhiteSpace($env:LISPM_MCP_INSTANCE)) {
                $inst = $env:LISPM_MCP_INSTANCE
                if ($item.Name -eq $inst -or $item.Name -eq "$inst.server" -or $item.Name.StartsWith("$inst-") -or $p -eq $inst) {
                    return $item.FullName
                }
                continue
            }
            if ($null -eq $firstFile) { $firstFile = $item.FullName }
            if (-not [string]::IsNullOrWhiteSpace($r)) {
                $rClean = (Normalize-Dir $r).ToLowerInvariant()
                $matched = ($dirLower -eq $rClean) -or $dirLower.StartsWith("$rClean/")
                if ($matched -and $rClean.Length -gt $bestLen) {
                    $bestFile = $item.FullName
                    $bestLen = $rClean.Length
                }
            }
        }
    }

    if ($null -ne $bestFile) { return $bestFile }
    if ($null -ne $firstFile) { return $firstFile }
    foreach ($base in (Get-LispmBaseDirs)) {
        $outside = Join-Path $base 'mcp-server'
        if (Test-Path -LiteralPath $outside -PathType Leaf) { return $outside }
    }
    return $null
}

$serverFile = Resolve-ServerFile
if ([string]::IsNullOrWhiteSpace($serverFile) -or -not (Test-Path -LiteralPath $serverFile -PathType Leaf)) {
    Fail 'LispM serves this agent nothing: LispM has stopped'
}
$lines = @(Get-Content -LiteralPath $serverFile -Encoding UTF8 -ErrorAction SilentlyContinue | ForEach-Object { $_.Trim() })
if ($lines.Count -lt 2 -or [string]::IsNullOrWhiteSpace($lines[0]) -or [string]::IsNullOrWhiteSpace($lines[1])) {
    Fail "cannot read $serverFile"
}
$url = $lines[0]
$token = $lines[1]
if ($token.Contains("`n") -or $token.Contains("`r")) {
    Fail "invalid token in $serverFile"
}

$handler = [System.Net.Http.HttpClientHandler]::new()
$handler.UseProxy = $false
$client = [System.Net.Http.HttpClient]::new($handler)
$client.Timeout = [System.Threading.Timeout]::InfiniteTimeSpan

try {
    if ($args.Count -eq 0) {
        $req = [System.Net.Http.HttpRequestMessage]::new([System.Net.Http.HttpMethod]::Get, "$url/tools")
        $req.Headers.TryAddWithoutValidation('Authorization', "Bearer $token") | Out-Null
        $req.Headers.TryAddWithoutValidation('X-LispM-Directory', $Directory) | Out-Null
        try {
            $resp = $client.SendAsync($req).GetAwaiter().GetResult()
        } catch {
            exit 2
        }
        $body = $resp.Content.ReadAsStringAsync().GetAwaiter().GetResult()
        [Console]::Out.Write($body)
        if ($resp.IsSuccessStatusCode) { exit 0 } else { exit 2 }
    }

    $name = [string]$args[0]
    if ($name -notmatch '^[A-Za-z0-9_.-]+$') {
        Fail "not the name of a tool: $name"
    }
    if ($args.Count -lt 2) {
        $inputJson = '{}'
    } elseif ($args[1] -eq '-') {
        $inputJson = [Console]::In.ReadToEnd()
    } else {
        $inputJson = [string]$args[1]
    }

    $req = [System.Net.Http.HttpRequestMessage]::new([System.Net.Http.HttpMethod]::Post, "$url/call/$name")
    $req.Headers.TryAddWithoutValidation('Authorization', "Bearer $token") | Out-Null
    $req.Headers.TryAddWithoutValidation('X-LispM-Directory', $Directory) | Out-Null
    $req.Content = [System.Net.Http.StringContent]::new($inputJson, [System.Text.UTF8Encoding]::new($false), 'application/json')
    try {
        $resp = $client.SendAsync($req).GetAwaiter().GetResult()
    } catch {
        exit 2
    }
    $body = $resp.Content.ReadAsStringAsync().GetAwaiter().GetResult()
    [Console]::Out.WriteLine($body.TrimEnd("`r", "`n"))
    if ([int]$resp.StatusCode -eq 200) { exit 0 } else { exit 1 }
} finally {
    $client.Dispose()
    $handler.Dispose()
}
