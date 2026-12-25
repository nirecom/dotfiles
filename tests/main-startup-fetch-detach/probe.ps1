# Child-process probe for tests/main-startup-fetch-detach.Tests.ps1; never run it directly.
# Tests: install/win/profile.ps1
# Tags: git-fetch, console-mode, fixture, pwsh-required, scope:common
# It runs in a PowerShell that owns a hidden console, so the terminal running Pester is never touched,
# and hands its observations back as JSON; every assertion lives in the .Tests.ps1 file.
param([string]$Role, [string]$ProfilePath, [string]$Work, [string]$Out)
if ($Role -notin 'host', 'pipe', 'wiring') { Write-Error 'run through main-startup-fetch-detach.Tests.ps1'; exit 1 }

$engine = (Get-Process -Id $PID).Path
$result = [ordered]@{ version = "$($PSVersionTable.PSVersion)"; error = ''; missing = @() }

Get-ChildItem env: | Where-Object { $_.Name -like 'GIT_*' -or $_.Name -in 'GCM_INTERACTIVE', 'SSH_AUTH_SOCK', 'SSH_ASKPASS', 'XDG_CONFIG_HOME' } |
    ForEach-Object { Remove-Item -LiteralPath "env:$($_.Name)" }
$env:HOME = "$Work\home"
$env:GIT_CONFIG_NOSYSTEM = '1'
$env:GIT_CONFIG_GLOBAL = "$Work\gitconfig"

function Save-Result { [System.IO.File]::WriteAllText($Out, (ConvertTo-Json -InputObject $result -Depth 8)) }
function Add-Case([string]$Name, [scriptblock]$Body) {
    try { $result[$Name] = & $Body } catch { $result[$Name] = @{ error = "$_ $($_.ScriptStackTrace)" } }
}

$tokens = $null; $parseErrors = $null
$ast = [System.Management.Automation.Language.Parser]::ParseFile($ProfilePath, [ref]$tokens, [ref]$parseErrors)
$definitions = @($ast.FindAll({ param($n) $n -is [System.Management.Automation.Language.FunctionDefinitionAst] -and
    $n.Name -in 'Start-StartupFetch', 'Wait-StartupFetch' }, $true))
$result.missing = @('Start-StartupFetch', 'Wait-StartupFetch' | Where-Object { @($definitions | ForEach-Object { $_.Name }) -notcontains $_ })
$implemented = $result.missing.Count -eq 0

if ($Role -eq 'wiring') {
    $gitIf = @($ast.EndBlock.Statements | Where-Object {
        $_ -is [System.Management.Automation.Language.IfStatementAst] -and $_.Clauses[0].Item1.Extent.Text -match 'Get-Command git\b' })
    if ($gitIf.Count -ne 1) { $result.error = "expected 1 'if (Get-Command git ...)' statement, found $($gitIf.Count)"; Save-Result; return }
    $block = [scriptblock]::Create($gitIf[0].Extent.Text)

    # Start-Process is faked too, so code that bypasses the functions never launches a real git.
    function Start-StartupFetch { param($RepoPath, $GitPath)
        $events.Add([ordered]@{ kind = 'start'; path = "$RepoPath"; keys = (@($PSBoundParameters.Keys | Sort-Object) -join ',') })
        if ($failing -ne '<start>') { [pscustomobject]@{ Path = "$RepoPath" } }
    }
    function Wait-StartupFetch { param($Process, $RepoPath, $TimeoutMs)
        $events.Add([ordered]@{ kind = 'wait'; path = "$RepoPath"; processPath = "$($Process.Path)"; keys = (@($PSBoundParameters.Keys | Sort-Object) -join ',') })
        ($null -ne $Process) -and ("$RepoPath" -ne "$Work\$failing")
    }
    function Start-Process { $events.Add([ordered]@{ kind = 'raw-start-process'; path = "$args" })
        [pscustomobject]@{ ExitCode = 0 } | Add-Member -MemberType ScriptMethod -Name WaitForExit -Value { $true } -PassThru
    }
    function git { $events.Add([ordered]@{ kind = 'git'; path = "$($args[1])"; verb = (@($args | Select-Object -Skip 2) -join ' ') }); $global:LASTEXITCODE = 0 }

    $repos = 'dotfiles', 'agents', 'fornix-agent', 'extra repo'
    foreach ($name in $repos) { $null = New-Item -ItemType Directory -Force "$Work\$name\.git" }
    $null = New-Item -ItemType Directory -Force "$Work\home\.config\dotfiles"
    Set-Content "$Work\home\.config\dotfiles\fetch-repos.txt" -Value '# comment', 'extra repo' -Encoding ASCII
    Set-Variable -Name HOME -Value "$Work\home" -Force
    $DotfilesDir = "$Work\dotfiles"; $AgentsDir = "$Work\agents"; $FornixAgentDir = "$Work\fornix-agent"

    foreach ($failing in @('<none>', '<start>') + $repos) {
        $events = New-Object 'System.Collections.Generic.List[object]'
        Add-Case $failing {
            $o = @(& { . $block } *>&1)
            [ordered]@{
                events   = $events.ToArray()
                warnings = @($o | Where-Object { $_ -is [System.Management.Automation.WarningRecord] } | ForEach-Object { $_.Message })
                errors   = @($o | Where-Object { $_ -is [System.Management.Automation.ErrorRecord] } | ForEach-Object { "$_" })
            }
        }
    }
    Save-Result
    return
}

if ($implemented) { foreach ($d in $definitions) { . ([scriptblock]::Create($d.Extent.Text)) } }

# Every stub is a directory holding a git.cmd, so the same stub serves -GitPath and PATH lookup.
function New-Stub([string]$Name, [string[]]$Lines) {
    $null = New-Item -ItemType Directory -Force "$Work\stubs\$Name"
    Set-Content "$Work\stubs\$Name\git.cmd" -Value (@('@echo off', '>"%~dp0args.txt" echo %*') + $Lines) -Encoding ASCII
    "$Work\stubs\$Name\git.cmd"
}
function Invoke-Control([string]$Stub) {
    $p = Start-Process -FilePath $Stub -ArgumentList 'fetch' -NoNewWindow -PassThru
    if (-not $p.WaitForExit(20000)) { $p.Kill(); throw 'control stub did not finish' }
}
function Invoke-Fetch([hashtable]$Start, [hashtable]$Wait = @{ TimeoutMs = 20000 }) {
    $s = @(Start-StartupFetch @Start *>&1 | Where-Object { $null -ne $_ })
    $process = $s | Where-Object { $_ -is [System.Diagnostics.Process] } | Select-Object -First 1
    $clock = [System.Diagnostics.Stopwatch]::StartNew()
    $w = @(Wait-StartupFetch -Process $process -RepoPath $Start.RepoPath @Wait *>&1)
    $ms = $clock.ElapsedMilliseconds
    [ordered]@{
        started    = $null -ne $process
        startNoise = @($s | Where-Object { $_ -isnot [System.Diagnostics.Process] -and $_ -isnot [System.Management.Automation.WarningRecord] } | ForEach-Object { "$_" })
        returned   = @($w | Where-Object { $_ -isnot [System.Management.Automation.WarningRecord] } | ForEach-Object { if ($null -eq $_) { 'null' } else { "$($_.GetType().Name):$_" } }) -join ','
        warnings   = @($s + $w | Where-Object { $_ -is [System.Management.Automation.WarningRecord] } | ForEach-Object { $_.Message })
        ms         = $ms
        exited     = ($null -eq $process) -or $process.WaitForExit(2000)
    }
}
$repo = "$Work\stub repo"

if ($Role -eq 'pipe') {
    $control = New-Stub 'pipe-control' 'echo CTRL-OUT', 'echo CTRL-ERR 1>&2'
    $detached = New-Stub 'pipe-detached' 'echo DET-OUT', 'echo DET-ERR 1>&2'
    Invoke-Control $control
    if ($implemented) { Add-Case 'fetch' { Invoke-Fetch @{ RepoPath = $repo; GitPath = $detached } } }
    $result.outputRedirected = [Console]::IsOutputRedirected
    Save-Result
    return
}

try {
    $native = @"
[DllImport("kernel32.dll", SetLastError=true)] public static extern System.IntPtr CreateFile(string n, uint a, uint s, System.IntPtr p, uint d, uint f, System.IntPtr t);
[DllImport("kernel32.dll")] public static extern bool GetConsoleMode(System.IntPtr h, out uint m);
[DllImport("kernel32.dll")] public static extern bool SetConsoleMode(System.IntPtr h, uint m);
[DllImport("kernel32.dll")] public static extern uint GetConsoleProcessList(uint[] list, uint count);
"@
    Add-Type -Namespace StartupFetch -Name Native -MemberDefinition $native
    # The control case zeroes this console's input mode; refuse to go on when anyone else shares it.
    $sharers = [StartupFetch.Native]::GetConsoleProcessList((New-Object 'uint32[]' 8), 8)
    if ($sharers -ne 1) { throw "the probe does not own its console (attached processes: $sharers)" }
    $conin = [StartupFetch.Native]::CreateFile('CONIN$', [uint32]3221225472, 3, [IntPtr]::Zero, 3, 0, [IntPtr]::Zero)
    function Get-Mode { $m = [uint32]0; if (-not [StartupFetch.Native]::GetConsoleMode($conin, [ref]$m)) { throw 'GetConsoleMode failed' }; $m }
    function Get-ScreenText {
        $size = $Host.UI.RawUI.BufferSize
        $rect = New-Object System.Management.Automation.Host.Rectangle 0, 0, ($size.Width - 1), ([Math]::Min($size.Height, 200) - 1)
        -join ($Host.UI.RawUI.GetBufferContents($rect) | ForEach-Object { $_.Character })
    }

    Set-Content "$Work\set-mode.ps1" -Encoding ASCII -Value @(
        'param([string]$OutFile)'
        "Add-Type -Namespace StartupFetch -Name Native -MemberDefinition '$native'"
        '$h = [StartupFetch.Native]::CreateFile(''CONIN$'', [uint32]3221225472, 3, [IntPtr]::Zero, 3, 0, [IntPtr]::Zero)'
        'Set-Content $OutFile "set=$([StartupFetch.Native]::SetConsoleMode($h, 0))"')
    $setMode = "`"$engine`" -NoProfile -NonInteractive -ExecutionPolicy Bypass -File `"$Work\set-mode.ps1`" `"%~dp0mode.txt`""
    $modeControl = New-Stub 'mode-control' 'echo CTRL-OUT', 'echo CTRL-ERR 1>&2', $setMode
    $modeDetached = New-Stub 'mode-detached' 'echo DET-OUT', 'echo DET-ERR 1>&2', $setMode

    if ($implemented) {
        Add-Case 'console' {
            $before = Get-Mode
            $c = Invoke-Fetch @{ RepoPath = $repo; GitPath = $modeDetached }
            $c.before = $before; $c.after = Get-Mode; $c.screen = Get-ScreenText
            $c.stub = [string](Get-Content "$Work\stubs\mode-detached\mode.txt")
            [void][StartupFetch.Native]::SetConsoleMode($conin, $before)
            $c
        }
    }
    Add-Case 'consoleControl' {
        $before = Get-Mode
        Invoke-Control $modeControl
        $c = [ordered]@{ before = $before; after = Get-Mode; screen = Get-ScreenText; stub = [string](Get-Content "$Work\stubs\mode-control\mode.txt") }
        [void][StartupFetch.Native]::SetConsoleMode($conin, $before)
        $c
    }

    $captured = @(& $engine -NoProfile -NonInteractive -ExecutionPolicy Bypass -File $PSCommandPath -Role pipe -ProfilePath $ProfilePath -Work $Work -Out "$Work\pipe.json" 2>&1 | ForEach-Object { "$_" })
    $result.pipeCaptured = $captured -join "`n"
    $result.pipe = [System.IO.File]::ReadAllText("$Work\pipe.json") | ConvertFrom-Json

    # Real git fixture: a bare remote, a seed that advances it, and a clone whose path has a space.
    $git = (Get-Command git -CommandType Application | Select-Object -First 1).Source
    function Invoke-FixtureGit {
        $o = & $git @args 2>&1
        if ($LASTEXITCODE -ne 0) { throw "fixture git $args failed: $o" }
        $o | ForEach-Object { "$_" }
    }
    function Get-RefState {
        [ordered]@{
            remote    = Invoke-FixtureGit -C "$Work\remote.git" rev-parse main
            tracking  = Invoke-FixtureGit -C "$Work\clone repo" rev-parse refs/remotes/origin/main
            fetchHead = [string](Get-Content "$Work\clone repo\.git\FETCH_HEAD" -ErrorAction SilentlyContinue | Select-Object -First 1)
        }
    }
    function Add-RemoteCommit { $null = Invoke-FixtureGit -C "$Work\seed" commit -q --allow-empty -m next; $null = Invoke-FixtureGit -C "$Work\seed" push -q origin main }
    Add-Case 'fixture' {
        Set-Content "$Work\gitconfig" -Encoding ASCII -Value '[user]', 'name = test', 'email = test@example.com', '[init]', 'defaultBranch = main', '[core]', 'hooksPath = /dev/null'
        $null = Invoke-FixtureGit init -q --bare "$Work\remote.git"
        $null = Invoke-FixtureGit -C "$Work\remote.git" config core.hooksPath /dev/null
        $null = Invoke-FixtureGit init -q "$Work\seed"
        $null = Invoke-FixtureGit -C "$Work\seed" config core.hooksPath /dev/null
        $null = Invoke-FixtureGit -C "$Work\seed" remote add origin "$Work\remote.git"
        Add-RemoteCommit
        $null = Invoke-FixtureGit clone -q "$Work\remote.git" "$Work\clone repo"
        $null = Invoke-FixtureGit -C "$Work\clone repo" config core.hooksPath /dev/null
        [System.IO.File]::WriteAllText("$Work\noisy-upload.sh", "#!/bin/sh`nhead -c 300000 /dev/zero | tr '\0' x >&2`n: >`"`$0.ran`"`nexec git-upload-pack `"`$@`"`n")
        $null = Invoke-FixtureGit -C "$Work\clone repo" config remote.origin.uploadpack "sh '$($Work -replace '\\', '/')/noisy-upload.sh'"
        Add-RemoteCommit
        Get-RefState
    }

    if ($implemented) {
        foreach ($suffix in '', '\') {
            Add-Case "realFetch$suffix" {
                Add-RemoteCommit
                Remove-Item "$Work\noisy-upload.sh.ran", "$Work\clone repo\.git\FETCH_HEAD" -ErrorAction SilentlyContinue
                $c = Invoke-Fetch @{ RepoPath = "$Work\clone repo$suffix"; GitPath = $git }
                $c.noisy = Test-Path "$Work\noisy-upload.sh.ran"
                $c.refs = Get-RefState
                $c
            }
        }

        $null = New-Item -ItemType Directory -Force "$Work\win-ssh\System32\OpenSSH", "$Work\win-nossh\System32"
        Set-Content "$Work\win-ssh\System32\OpenSSH\ssh.exe" -Value 'placeholder' -Encoding ASCII
        $envStub = New-Stub 'env' 'set >"%~dp0env.txt"'
        $names = 'GIT_TERMINAL_PROMPT', 'GCM_INTERACTIVE', 'GIT_ASKPASS', 'GIT_SSH_COMMAND', 'SSH_AUTH_SOCK'
        foreach ($root in 'win-ssh', 'win-nossh') {
            Add-Case "env-$root" {
                Remove-Item "$Work\stubs\env\env.txt" -ErrorAction SilentlyContinue
                $realRoot = $env:SystemRoot
                try {
                    foreach ($n in $names) { Set-Item "env:$n" "parent-$n" }
                    $env:SystemRoot = "$Work\$root"
                    $before = @(Get-ChildItem env: | Sort-Object Name | ForEach-Object { "$($_.Name)=$($_.Value)" }) -join "`n"
                    $c = Invoke-Fetch @{ RepoPath = $repo; GitPath = $envStub }
                    $after = @(Get-ChildItem env: | Sort-Object Name | ForEach-Object { "$($_.Name)=$($_.Value)" }) -join "`n"
                } finally {
                    $env:SystemRoot = $realRoot
                    foreach ($n in $names) { Remove-Item "env:$n" -ErrorAction SilentlyContinue }
                }
                $c.parentUnchanged = $before -ceq $after
                $lines = @(Get-Content "$Work\stubs\env\env.txt" | ForEach-Object { "$_" })
                foreach ($n in $names) {
                    $hit = $lines | Where-Object { $_ -like "$n=*" } | Select-Object -First 1
                    $c[$n] = if ($null -eq $hit) { '<unset>' } else { $hit.Substring($n.Length + 1) }
                }
                $c
            }
        }

        [System.IO.File]::WriteAllText("$Work\big.txt", (('x' * 98 + "`r`n") * 3000))
        $big = New-Stub 'big' "type `"$Work\big.txt`"", "type `"$Work\big.txt`" 1>&2", '>"%~dp0done.txt" echo done'
        Add-Case 'big' { $c = Invoke-Fetch @{ RepoPath = $repo; GitPath = $big }; $c.finished = Test-Path "$Work\stubs\big\done.txt"; $c }

        $fail = New-Stub 'fail' 'echo fatal: STUB-ERROR-BODY 1>&2', 'exit 128'
        Add-Case 'fail' { $c = Invoke-Fetch @{ RepoPath = $repo; GitPath = $fail }; $c.screen = Get-ScreenText; $c }

        $sleep = New-Stub 'sleep' "`"$env:SystemRoot\System32\ping.exe`" -n 9 127.0.0.1 >nul 2>&1"
        Add-Case 'timeoutShort' { Invoke-Fetch @{ RepoPath = $repo; GitPath = $sleep } @{ TimeoutMs = 500 } }
        Add-Case 'timeoutDefault' { Invoke-Fetch @{ RepoPath = $repo; GitPath = $sleep } @{} }

        Add-Case 'noExe' { Invoke-Fetch @{ RepoPath = $repo; GitPath = "$Work\stubs\nonexistent\git.exe" } }
        Add-Case 'nullProcess' { @{ returned = @(Wait-StartupFetch -Process $null -RepoPath $repo *>&1 | ForEach-Object { "$($_.GetType().Name):$_" }) -join ',' } }

        $null = New-Stub 'path' 'exit 0'
        Add-Case 'path' {
            $realPath = $env:PATH
            try {
                $env:PATH = "$Work\stubs\path;$realPath"
                $c = Invoke-Fetch @{ RepoPath = $repo }
            } finally { $env:PATH = $realPath }
            $c.stubArgs = [string](Get-Content "$Work\stubs\path\args.txt" -ErrorAction SilentlyContinue)
            $c
        }
    }
} catch { $result.error = "$_ $($_.ScriptStackTrace)" }
Save-Result
