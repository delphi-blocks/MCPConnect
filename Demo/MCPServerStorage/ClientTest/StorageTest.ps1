<#
.SYNOPSIS
    End-to-end check of Demo/MCPServerStorage over HTTP.

.DESCRIPTION
    Starts MCPStorageServer.exe (unless -NoStart), drives every storage feature
    through the raw 2026-07-28 HTTP contract, checks each answer, and stops the
    server again. Exits with 1 when any check fails.

    What it covers:
      * authentication: no token is refused with 401
      * the shared notes: put, read from another user, list, TTL expiry, delete
      * the per-user profile: alice's is hers, bob sees none, guest (a token
        accepted without a subject) is refused, clear
      * the response cache: tools/list hits, exchange_rate cached per caller,
        a guest never cached (bypass), cache_invalidate
      * storage_info: the owner key per caller
      * with -Persistence: a FileTree restart that keeps alice's profile

.PARAMETER Exe
    The server executable. Default: ..\..\MCPStorageServer.exe (where the
    project builds it).

.PARAMETER Port
    The port to start the server on, and to talk to. Default: 8091

.PARAMETER Store
    The store to start the server with: memory or filetree. Default: memory,
    so every run starts empty. (A null store keeps nothing, so most of these
    checks could not pass on it.)

.PARAMETER NoStart
    Talk to a server that is already running on -Port instead of starting one
    (start it with -store memory, or the checks that expect empty storage may
    fail).

.PARAMETER Persistence
    Also restart a FileTree server and check that a profile survives it. Writes
    to MCPStorageServer.storage next to the executable, and removes the profile
    at the end.

.EXAMPLE
    pwsh ./StorageTest.ps1

.EXAMPLE
    pwsh ./StorageTest.ps1 -Persistence
#>
[CmdletBinding()]
param(
    [string]$Exe = (Join-Path $PSScriptRoot '..\..\MCPStorageServer.exe'),
    [int]$Port = 8091,
    [ValidateSet('memory', 'filetree')][string]$Store = 'memory',
    [switch]$NoStart,
    [switch]$Persistence
)

$ErrorActionPreference = 'Stop'
Add-Type -AssemblyName System.Net.Http -ErrorAction SilentlyContinue

$Url = "http://localhost:$Port/"
$ProtocolVersion = '2026-07-28'
$script:Http = [System.Net.Http.HttpClient]::new()
$script:Http.Timeout = [TimeSpan]::FromSeconds(30)
$script:Failures = 0
$script:Passes = 0
$script:Server = $null

# --- the wire ---------------------------------------------------------------

function Send-Mcp {
    param(
        [Parameter(Mandatory)][string]$Method,
        [System.Collections.IDictionary]$Params,
        [string]$Name,
        [string]$Token
    )

    if ($null -eq $Params) { $Params = [ordered]@{} }
    $Params['_meta'] = [ordered]@{
        'io.modelcontextprotocol/protocolVersion'    = $ProtocolVersion
        'io.modelcontextprotocol/clientCapabilities' = [ordered]@{}
    }

    $json = ([ordered]@{
        jsonrpc = '2.0'
        id      = [int](Get-Random -Minimum 1 -Maximum 100000)
        method  = $Method
        params  = $Params
    } | ConvertTo-Json -Depth 32 -Compress)

    $request = [System.Net.Http.HttpRequestMessage]::new([System.Net.Http.HttpMethod]::Post, $Url)
    $request.Content = [System.Net.Http.StringContent]::new($json, [System.Text.Encoding]::UTF8, 'application/json')
    $request.Headers.Add('MCP-Protocol-Version', $ProtocolVersion)
    $request.Headers.Add('Mcp-Method', $Method)
    $request.Headers.Add('Accept', 'application/json, text/event-stream')
    if ($Name) { $request.Headers.Add('Mcp-Name', $Name) }
    if ($Token) { $request.Headers.Add('Authorization', "Bearer $Token") }

    $response = $script:Http.SendAsync($request).GetAwaiter().GetResult()
    $text = $response.Content.ReadAsStringAsync().GetAwaiter().GetResult()

    # A server may answer either way when the client accepts both: plain JSON, or an event stream whose last data
    # line is the response (any before it are notifications)
    $payload = $text
    if ($response.Content.Headers.ContentType -and $response.Content.Headers.ContentType.MediaType -eq 'text/event-stream') {
        $payload = ($text -split "`r?`n" | Where-Object { $_ -like 'data:*' } | Select-Object -Last 1) -replace '^data:\s?', ''
    }

    $parsed = $null
    if (-not [string]::IsNullOrWhiteSpace($payload)) {
        try { $parsed = $payload | ConvertFrom-Json } catch { $parsed = $null }
    }
    [pscustomobject]@{ Status = [int]$response.StatusCode; Body = $text; Json = $parsed }
}

function Invoke-Tool {
    param(
        [Parameter(Mandatory)][string]$Token,
        [Parameter(Mandatory)][string]$Name,
        [System.Collections.IDictionary]$Arguments
    )
    if ($null -eq $Arguments) { $Arguments = [ordered]@{} }

    $watch = [System.Diagnostics.Stopwatch]::StartNew()
    $response = Send-Mcp -Method 'tools/call' -Name $Name -Token $Token -Params ([ordered]@{
        name      = $Name
        arguments = $Arguments
    })
    $watch.Stop()

    $text = $null
    $isError = $false
    if ($response.Json -and $response.Json.PSObject.Properties['result']) {
        $text = $response.Json.result.content[0].text
        $isError = [bool]$response.Json.result.isError
    }
    elseif ($response.Json -and $response.Json.PSObject.Properties['error']) {
        $text = $response.Json.error.message
        $isError = $true
    }
    [pscustomobject]@{ Text = $text; IsError = $isError; Ms = $watch.ElapsedMilliseconds; Status = $response.Status }
}

function Get-Stat([string]$Token, [string]$Operation, [string]$Column) {
    $columns = @{ hits = 1; misses = 2; stores = 3; bypasses = 4; errors = 5 }
    $table = (Invoke-Tool -Token $Token -Name 'cache_stats').Text
    $line = ($table -split "`r?`n") | Where-Object { $_ -match "^$Operation\s" } | Select-Object -First 1
    if (-not $line) { return -1 }
    [int](($line -split '\s+')[$columns[$Column]])
}

# --- reporting --------------------------------------------------------------

function Write-Section([string]$Title) {
    Write-Host ''
    Write-Host "== $Title" -ForegroundColor Cyan
}

function Check([string]$What, [bool]$Condition, [string]$Detail = '') {
    if ($Condition) {
        $script:Passes++
        Write-Host "  [ok]   $What" -ForegroundColor Green
    }
    else {
        $script:Failures++
        Write-Host "  [FAIL] $What" -ForegroundColor Red
        if ($Detail) { Write-Host "         $Detail" -ForegroundColor DarkGray }
    }
}

# --- the server -------------------------------------------------------------

function Start-Server([string]$StoreKind) {
    if (-not (Test-Path $Exe)) { throw "Server not found: $Exe (build Demo/MCPServerStorage first)" }
    # The server's console output goes to a file rather than a window of its own: no window pops up, the script's
    # handles are not inherited (a host waiting on them would never return), and the log is there to read when a
    # check fails
    $script:ServerLog = Join-Path ([System.IO.Path]::GetTempPath()) 'MCPStorageServer.test.log'
    $script:Server = Start-Process -FilePath $Exe -ArgumentList @('-store', $StoreKind, '-port', $Port) `
        -PassThru -NoNewWindow -RedirectStandardOutput $script:ServerLog -RedirectStandardError "$($script:ServerLog).err"

    # Ready when it answers at all - a 401 without a token is an answer
    for ($i = 0; $i -lt 50; $i++) {
        Start-Sleep -Milliseconds 200
        if ($script:Server.HasExited) { break }
        try {
            $null = Send-Mcp -Method 'server/discover'
            return
        }
        catch { }
    }
    throw "The server did not start on port $Port; its output is in $($script:ServerLog)"
}

function Stop-Server {
    if ($script:Server -and -not $script:Server.HasExited) {
        Stop-Process -Id $script:Server.Id -Force
        $script:Server.WaitForExit()
    }
    $script:Server = $null
}

# --- the checks -------------------------------------------------------------

function Test-Authentication {
    Write-Section 'Authentication'
    $r = Send-Mcp -Method 'tools/list'
    Check 'no token is refused with 401' ($r.Status -eq 401) "status $($r.Status)"

    $r = Send-Mcp -Method 'tools/list' -Token 'mallory'
    Check 'an unknown token is refused with 401' ($r.Status -eq 401) "status $($r.Status)"

    $r = Send-Mcp -Method 'tools/list' -Token 'alice'
    $names = @($r.Json.result.tools | ForEach-Object { $_.name })
    Check 'alice lists the eleven tools' ($names.Count -eq 11) ($names -join ', ')
}

function Test-Notes {
    Write-Section 'Shared notes (raw values, TTL, enumeration)'

    $r = Invoke-Tool -Token 'alice' -Name 'note_put' -Arguments ([ordered]@{ name = 'release'; text = 'ship on Friday' })
    Check 'alice stores a note' (-not $r.IsError) $r.Text

    $r = Invoke-Tool -Token 'bob' -Name 'note_get' -Arguments ([ordered]@{ name = 'release' })
    Check 'bob reads the note alice wrote (notes are shared)' ($r.Text -eq 'ship on Friday') $r.Text

    $r = Invoke-Tool -Token 'guest' -Name 'note_get' -Arguments ([ordered]@{ name = 'release' })
    Check 'guest reads it too: shared storage needs no identity' ($r.Text -eq 'ship on Friday') $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'note_put' -Arguments ([ordered]@{ name = 'bad name!'; text = 'x' })
    Check 'an invalid name is a tool error' $r.IsError $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'note_put' -Arguments ([ordered]@{ name = 'otp'; text = '123456'; ttl_seconds = 2 })
    Check 'a note with a 2 second TTL is stored' (-not $r.IsError) $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'note_get' -Arguments ([ordered]@{ name = 'otp' })
    Check 'it reads back with its expiry' ($r.Text -match '^123456' -and $r.Text -match 'expires in') $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'note_list'
    Check 'note_list names both notes' ($r.Text -match 'release' -and $r.Text -match 'otp') $r.Text

    Start-Sleep -Seconds 3
    $r = Invoke-Tool -Token 'alice' -Name 'note_get' -Arguments ([ordered]@{ name = 'otp' })
    Check 'after its TTL the note is gone' ($r.Text -match '^No note') $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'note_list'
    Check 'and no longer listed' ($r.Text -notmatch 'otp') $r.Text

    $r = Invoke-Tool -Token 'bob' -Name 'note_delete' -Arguments ([ordered]@{ name = 'release' })
    Check 'bob deletes the note' ($r.Text -match '^Deleted') $r.Text

    $r = Invoke-Tool -Token 'bob' -Name 'note_delete' -Arguments ([ordered]@{ name = 'release' })
    Check 'deleting it again reports nothing to delete' ($r.Text -match '^There was no note') $r.Text
}

function Test-Profile {
    Write-Section 'Per-user profile (typed values, TMCPIdentity)'

    $r = Invoke-Tool -Token 'alice' -Name 'profile_set' -Arguments ([ordered]@{
        display_name = 'Alice'; language = 'it'; units = 'metric' })
    Check 'alice saves her profile' (-not $r.IsError) $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'profile_get'
    Check 'alice reads it back' ($r.Text -match 'Display name: Alice' -and $r.Text -match 'Language: it') $r.Text

    $r = Invoke-Tool -Token 'bob' -Name 'profile_get'
    Check 'bob does not see it: the profile is per user' ($r.Text -match '^No profile') $r.Text

    $null = Invoke-Tool -Token 'bob' -Name 'profile_set' -Arguments ([ordered]@{ display_name = 'Bob' })
    $r = Invoke-Tool -Token 'bob' -Name 'profile_get'
    Check 'an omitted argument takes the tool''s default (en, metric)' `
        ($r.Text -match 'Language: en' -and $r.Text -match 'Units: metric') $r.Text
    $null = Invoke-Tool -Token 'bob' -Name 'profile_clear'

    $r = Invoke-Tool -Token 'guest' -Name 'profile_set' -Arguments ([ordered]@{ display_name = 'Guest' })
    Check 'guest (no subject) is refused with a tool error' $r.IsError $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'profile_set' -Arguments ([ordered]@{ display_name = 'Alice'; units = 'furlongs' })
    Check 'an invalid unit is a tool error' $r.IsError $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'storage_info'
    Check 'storage_info gives alice an owner key' ($r.Text -match 'Owner key: u_[0-9a-f]{64}') $r.Text

    $r = Invoke-Tool -Token 'guest' -Name 'storage_info'
    Check 'and guest none' ($r.Text -match 'Owner key: none') $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'profile_clear'
    Check 'alice clears her profile' ($r.Text -eq 'Profile deleted') $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'profile_get'
    Check 'and it is gone' ($r.Text -match '^No profile') $r.Text
}

function Test-Cache {
    Write-Section 'Response cache'

    $before = Get-Stat 'alice' 'ListTools' 'hits'
    $null = Send-Mcp -Method 'tools/list' -Token 'alice'
    $null = Send-Mcp -Method 'tools/list' -Token 'alice'
    $after = Get-Stat 'alice' 'ListTools' 'hits'
    Check 'a repeated tools/list is a cache hit' ($after -ge $before + 2) "hits $before -> $after"

    $arguments = [ordered]@{ from = 'EUR'; to = 'USD' }
    $first = Invoke-Tool -Token 'alice' -Name 'exchange_rate' -Arguments $arguments
    Check 'exchange_rate runs the slow way the first time' ($first.Ms -ge 1800) "$($first.Ms) ms: $($first.Text)"

    $second = Invoke-Tool -Token 'alice' -Name 'exchange_rate' -Arguments $arguments
    Check 'the same call again is answered from the cache' ($second.Ms -lt 1000) "$($second.Ms) ms"
    Check 'with the very same answer, computed-at time included' ($second.Text -eq $first.Text) $second.Text

    $other = Invoke-Tool -Token 'alice' -Name 'exchange_rate' -Arguments ([ordered]@{ from = 'EUR'; to = 'GBP' })
    Check 'other arguments are another entry' ($other.Ms -ge 1800) "$($other.Ms) ms"

    $bob = Invoke-Tool -Token 'bob' -Name 'exchange_rate' -Arguments $arguments
    Check 'bob has a partition of his own: his first call runs' ($bob.Ms -ge 1800) "$($bob.Ms) ms"

    $bypassBefore = Get-Stat 'alice' 'CallTool' 'bypasses'
    $guest1 = Invoke-Tool -Token 'guest' -Name 'exchange_rate' -Arguments $arguments
    $guest2 = Invoke-Tool -Token 'guest' -Name 'exchange_rate' -Arguments $arguments
    Check 'guest is never cached: both calls run' ($guest1.Ms -ge 1800 -and $guest2.Ms -ge 1800) `
        "$($guest1.Ms) ms, $($guest2.Ms) ms"
    $bypassAfter = Get-Stat 'alice' 'CallTool' 'bypasses'
    Check 'and both count as bypasses' ($bypassAfter -ge $bypassBefore + 2) "bypasses $bypassBefore -> $bypassAfter"

    $r = Invoke-Tool -Token 'alice' -Name 'cache_invalidate'
    Check 'cache_invalidate answers' (-not $r.IsError) $r.Text

    $third = Invoke-Tool -Token 'alice' -Name 'exchange_rate' -Arguments $arguments
    Check 'after invalidating, the call runs again' ($third.Ms -ge 1800) "$($third.Ms) ms"
}

function Test-Persistence {
    Write-Section 'FileTree persistence across a restart'

    Stop-Server
    Start-Server 'filetree'

    $r = Invoke-Tool -Token 'alice' -Name 'profile_set' -Arguments ([ordered]@{ display_name = 'Alice'; language = 'en' })
    Check 'alice saves a profile on the FileTree store' (-not $r.IsError) $r.Text

    Stop-Server
    Start-Server 'filetree'

    $r = Invoke-Tool -Token 'alice' -Name 'profile_get'
    Check 'after a restart it is still there' ($r.Text -match 'Display name: Alice') $r.Text

    $r = Invoke-Tool -Token 'alice' -Name 'profile_clear'
    Check 'and is cleared again' ($r.Text -eq 'Profile deleted') $r.Text
}

# --- run --------------------------------------------------------------------

try {
    if (-not $NoStart) { Start-Server $Store }
    Write-Host "Testing $Url" -ForegroundColor Cyan

    Test-Authentication
    Test-Notes
    Test-Profile
    Test-Cache
    if ($Persistence) {
        if ($NoStart) { Write-Host 'Skipping persistence: it restarts the server, which -NoStart forbids' }
        else { Test-Persistence }
    }
}
finally {
    if (-not $NoStart) { Stop-Server }
}

Write-Host ''
$color = if ($script:Failures -eq 0) { 'Green' } else { 'Red' }
Write-Host "$($script:Passes) passed, $($script:Failures) failed" -ForegroundColor $color
exit [int]($script:Failures -gt 0)
