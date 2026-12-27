# Copyright (C) 2026  Ryan.K
# SPDX-License-Identifier: AGPL-3.0-or-later
#
# lispm-mcp.ps1: LispM, the user's Emacs, as an MCP server over stdio on Windows.

$ErrorActionPreference = 'Stop'
[Console]::InputEncoding = [System.Text.UTF8Encoding]::new($false)
[Console]::OutputEncoding = [System.Text.UTF8Encoding]::new($false)

Add-Type -AssemblyName System.Net.Http

function Fail([string]$Message) {
    [Console]::Error.WriteLine("lispm-mcp: $Message")
    exit 2
}

function Test-HeaderValue([string]$Name, [string]$Value) {
    if ($null -ne $Value -and ($Value.Contains("`n") -or $Value.Contains("`r"))) {
        Fail "invalid $Name header value (contains newline)"
    }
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
    try {
        $full = [System.IO.Path]::GetFullPath($Path)
    } catch {
        $full = $Path
    }
    return $full.TrimEnd('\', '/').Replace('\', '/')
}

$Directory = Normalize-Dir (Get-Location).Path
Test-HeaderValue 'directory' $Directory

function Resolve-ServerFile {
    if (-not [string]::IsNullOrWhiteSpace($env:LISPM_MCP_SERVER)) {
        return $env:LISPM_MCP_SERVER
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
            $u = $lines[0]
            $t = $lines[1]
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
        $fallback = Join-Path $base 'mcp-server'
        if (Test-Path -LiteralPath $fallback -PathType Leaf) {
            return $fallback
        }
    }
    $defaultBase = if (-not [string]::IsNullOrWhiteSpace($env:USERPROFILE)) { $env:USERPROFILE } else { $env:APPDATA }
    return (Join-Path (Join-Path $defaultBase '.lispm') 'mcp-server')
}

function Read-ServerDescriptor {
    $file = Resolve-ServerFile
    if (-not (Test-Path -LiteralPath $file -PathType Leaf)) {
        Fail "no LispM serves agents outside it: $file names none"
    }
    $lines = @(Get-Content -LiteralPath $file -Encoding UTF8 -ErrorAction SilentlyContinue | ForEach-Object { $_.Trim() })
    if ($lines.Count -lt 2 -or [string]::IsNullOrWhiteSpace($lines[0]) -or [string]::IsNullOrWhiteSpace($lines[1])) {
        Fail "no LispM serves agents outside it: $file names none"
    }
    Test-HeaderValue 'token' $lines[1]
    return @{ Url = $lines[0]; Token = $lines[1] }
}

$handler = [System.Net.Http.HttpClientHandler]::new()
$handler.UseProxy = $false
$client = [System.Net.Http.HttpClient]::new($handler)
$client.Timeout = [System.Threading.Timeout]::InfiniteTimeSpan

$Session = ''
$InitMessage = ''

function Invoke-McpPost([string]$Payload) {
    $desc = Read-ServerDescriptor
    $req = [System.Net.Http.HttpRequestMessage]::new([System.Net.Http.HttpMethod]::Post, "$($desc.Url)/mcp")
    $req.Headers.TryAddWithoutValidation('Authorization', "Bearer $($desc.Token)") | Out-Null
    $req.Headers.TryAddWithoutValidation('X-LispM-Directory', $Directory) | Out-Null
    $req.Headers.TryAddWithoutValidation('Accept', 'application/json, text/event-stream') | Out-Null
    if (-not [string]::IsNullOrEmpty($Session)) {
        Test-HeaderValue 'session' $Session
        $req.Headers.TryAddWithoutValidation('Mcp-Session-Id', $Session) | Out-Null
    }
    $req.Content = [System.Net.Http.StringContent]::new($Payload, [System.Text.UTF8Encoding]::new($false), 'application/json')
    try {
        $resp = $client.SendAsync($req).GetAwaiter().GetResult()
    } catch {
        Fail "LispM did not answer at $($desc.Url)"
    }
    $body = $resp.Content.ReadAsStringAsync().GetAwaiter().GetResult()
    $opened = ''
    $vals = $null
    if ($resp.Headers.TryGetValues('Mcp-Session-Id', [ref]$vals)) {
        foreach ($v in $vals) { $opened = $v.Trim() }
    }
    return @{ Status = [int]$resp.StatusCode; Body = $body; SessionId = $opened }
}

function Send-Bye {
    if ([string]::IsNullOrEmpty($Session)) { return }
    try {
        $desc = Read-ServerDescriptor
        $cts = [System.Threading.CancellationTokenSource]::new(2000)
        $req = [System.Net.Http.HttpRequestMessage]::new([System.Net.Http.HttpMethod]::Delete, "$($desc.Url)/mcp")
        $req.Headers.TryAddWithoutValidation('Authorization', "Bearer $($desc.Token)") | Out-Null
        $req.Headers.TryAddWithoutValidation('X-LispM-Directory', $Directory) | Out-Null
        $req.Headers.TryAddWithoutValidation('Mcp-Session-Id', $Session) | Out-Null
        $null = $client.SendAsync($req, $cts.Token).GetAwaiter().GetResult()
    } catch {
        # Best-effort shutdown
    }
}

try {
    while ($null -ne ($line = [Console]::In.ReadLine())) {
        if ([string]::IsNullOrWhiteSpace($line)) { continue }
        $res = Invoke-McpPost $line
        if (-not [string]::IsNullOrEmpty($res.SessionId)) {
            $Session = $res.SessionId
            $InitMessage = $line
        } elseif ($res.Status -eq 404 -and -not [string]::IsNullOrEmpty($InitMessage)) {
            $Session = ''
            $initRes = Invoke-McpPost $InitMessage
            if ([string]::IsNullOrEmpty($initRes.SessionId)) {
                Fail "LispM did not take this agent again (HTTP $($initRes.Status))"
            }
            $Session = $initRes.SessionId
            $null = Invoke-McpPost '{"jsonrpc":"2.0","method":"notifications/initialized"}'
            $res = Invoke-McpPost $line
        }
        if (-not [string]::IsNullOrEmpty($res.Body)) {
            [Console]::Out.WriteLine($res.Body)
            [Console]::Out.Flush()
        } elseif ($res.Status -lt 200 -or $res.Status -ge 300) {
            Fail "LispM refused the message (HTTP $($res.Status))"
        }
    }
} finally {
    Send-Bye
    $client.Dispose()
    $handler.Dispose()
}
