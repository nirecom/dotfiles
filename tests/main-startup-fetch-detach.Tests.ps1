# Test: startup git fetch runs detached from the console and non-interactively
# Tests: install/win/profile.ps1
# Tags: git-fetch, console-mode, non-interactive, batchmode, fixture, pwsh-required, scope:common
# TL3 gap (what this test does NOT catch):
# - Several real ssh.exe processes racing for the console input mode of one terminal
# - Real auth prompts (passphrase, host key) and a real Git Credential Manager window
# Closest-to-action mitigation: this gap is checked at WORKFLOW_USER_VERIFIED preflight
# via bin/check-verification-gate.sh category: pwsh-required.

BeforeDiscovery {
    # The console and Win32 behaviour under test exists on Windows only.
    $engines = @()
    if ($env:OS -eq 'Windows_NT') {
        $engines = @('powershell.exe', 'pwsh.exe' |
            Where-Object { Get-Command $_ -CommandType Application -ErrorAction SilentlyContinue } |
            ForEach-Object { @{ Engine = $_ } })
    }
    $repoNames = 'dotfiles', 'agents', 'fornix-agent', 'extra repo'
    $wiringCases = @(foreach ($e in $engines) { foreach ($n in $repoNames) { @{ Engine = $e.Engine; Failing = $n } } })
}

BeforeAll {
    $script:ProfilePs1 = Join-Path (Split-Path -Parent $PSScriptRoot) 'install\win\profile.ps1'
    $script:RepoNames = 'dotfiles', 'agents', 'fornix-agent', 'extra repo'
    $script:Runs = @{}

    if ($env:OS -eq 'Windows_NT') {
        $probe = Join-Path $PSScriptRoot 'main-startup-fetch-detach\probe.ps1'
        $jobs = foreach ($engine in 'powershell.exe', 'pwsh.exe') {
            if (-not (Get-Command $engine -CommandType Application -ErrorAction SilentlyContinue)) { continue }
            foreach ($role in 'host', 'wiring') {
                $work = Join-Path $TestDrive "$($engine -replace '\.exe$')-$role"
                $null = New-Item -ItemType Directory -Force (Join-Path $work 'home')
                $line = "-NoProfile -NonInteractive -ExecutionPolicy Bypass -File `"$probe`" -Role $role -ProfilePath `"$script:ProfilePs1`" -Work `"$work`" -Out `"$work\result.json`""
                # The working directory is outside $TestDrive so a stub outliving its timeout cannot lock it.
                $p = Start-Process -FilePath $engine -ArgumentList $line -WindowStyle Hidden -WorkingDirectory ([System.IO.Path]::GetTempPath()) -PassThru
                @{ Key = "$engine/$role"; Process = $p; Work = $work }
            }
        }
        $deadline = [DateTime]::UtcNow.AddSeconds(90)
        foreach ($job in $jobs) {
            $left = [Math]::Max(0, [int]($deadline - [DateTime]::UtcNow).TotalMilliseconds)
            $finished = $job.Process.WaitForExit($left)
            if (-not $finished) { try { $job.Process.Kill() } catch { Write-Verbose "$_" } }
            $data = $null
            if (Test-Path "$($job.Work)\result.json") { $data = [System.IO.File]::ReadAllText("$($job.Work)\result.json") | ConvertFrom-Json }
            $script:Runs[$job.Key] = @{ Data = $data; Finished = $finished; Work = $job.Work }
        }
    }

    function Get-Run([string]$Key) {
        $run = $script:Runs[$Key]
        if (-not $run.Finished) { throw "probe $Key did not finish in time" }
        if ($null -eq $run.Data) { throw "probe $Key wrote no result" }
        if ($run.Data.error) { throw "probe $Key failed: $($run.Data.error)" }
        $run
    }

    # One recorded case; the message names the missing functions while profile.ps1 lacks them.
    function Get-Case([string]$Key, [string]$Name, [switch]$Control) {
        $run = Get-Run $Key
        if (-not $Control -and @($run.Data.missing).Count -gt 0) { throw "profile.ps1 does not define: $(@($run.Data.missing) -join ', ')" }
        $case = $run.Data.$Name
        if ($null -eq $case) { throw "probe $Key has no case '$Name'" }
        if ($case.PSObject.Properties['error'] -and $case.error) { throw "case '$Name' threw: $($case.error)" }
        $case
    }

    function Assert-Success($Case) {
        $Case.returned | Should -BeExactly 'Boolean:True' -Because "warnings were: $(@($Case.warnings) -join ' / ')"
        @($Case.warnings).Count | Should -Be 0
        @($Case.startNoise).Count | Should -Be 0
    }

    function Assert-OneWarning($Case, [string]$Warning) {
        $Case.returned | Should -BeExactly 'Boolean:False'
        @($Case.warnings).Count | Should -Be 1
        @($Case.warnings)[0] | Should -BeExactly $Warning
        @($Case.startNoise).Count | Should -Be 0
    }
}

AfterAll {
    # Git object files are read-only, which Pester's own TestDrive cleanup cannot delete.
    foreach ($run in $script:Runs.Values) { Remove-Item -LiteralPath $run.Work -Recurse -Force }
}

Describe 'startup fetch functions on <Engine>' -Tag 'target:install/win/profile.ps1' -ForEach $engines {
    BeforeAll {
        $key = "$Engine/host"
        $work = $script:Runs[$key].Work
        $repo = "$work\stub repo"
    }

    Context 'controls and fixtures' {
        It 'control: a fetch sharing the console changes the console input mode' {
            $c = Get-Case $key 'consoleControl' -Control
            $c.stub | Should -Be 'set=True'
            $c.after | Should -Not -Be $c.before
        }

        It 'control: a fetch sharing the console leaks stdout and stderr to the screen' {
            $c = Get-Case $key 'consoleControl' -Control
            $c.screen | Should -Match 'CTRL-OUT'
            $c.screen | Should -Match 'CTRL-ERR'
        }

        It 'control: a fetch sharing the console leaks stdout and stderr to a pipe' {
            $data = (Get-Run $key).Data
            $data.pipe.outputRedirected | Should -BeTrue
            $data.pipeCaptured | Should -Match 'CTRL-OUT'
            $data.pipeCaptured | Should -Match 'CTRL-ERR'
        }

        It 'fixture: the clone starts behind its local remote' {
            $c = Get-Case $key 'fixture' -Control
            $c.remote | Should -Match '^[0-9a-f]{40}$'
            $c.tracking | Should -Match '^[0-9a-f]{40}$'
            $c.tracking | Should -Not -Be $c.remote
        }
    }

    Context 'console isolation' {
        It 'leaves the console input mode unchanged' {
            $c = Get-Case $key 'console'
            Assert-Success $c
            $c.stub | Should -Be 'set=True'
            $c.after | Should -Be $c.before
        }

        It 'shows no fetch output on the screen' {
            (Get-Case $key 'console').screen | Should -Not -Match 'DET-(OUT|ERR)'
        }

        It 'sends no fetch output into a pipe' {
            $null = Get-Case $key 'console'
            $data = (Get-Run $key).Data
            Assert-Success $data.pipe.fetch
            $data.pipeCaptured | Should -Not -Match 'DET-(OUT|ERR)'
        }

        It 'finishes a fetch that writes 600KB' {
            $c = Get-Case $key 'big'
            Assert-Success $c
            $c.finished | Should -BeTrue
        }
    }

    Context 'non-interactive environment' {
        It 'forces every prompt off in the child when Windows OpenSSH exists' {
            $c = Get-Case $key 'env-win-ssh'
            $c.GIT_TERMINAL_PROMPT | Should -BeExactly '0'
            $c.GCM_INTERACTIVE | Should -BeExactly 'never'
            $c.GIT_ASKPASS | Should -BeExactly ''
            $c.GIT_SSH_COMMAND | Should -BeExactly "$("$work\win-ssh" -replace '\\', '/')/System32/OpenSSH/ssh.exe -o BatchMode=yes"
            $c.SSH_AUTH_SOCK | Should -BeExactly '<unset>'
        }

        It 'keeps the ssh settings of the parent when Windows OpenSSH is absent' {
            $c = Get-Case $key 'env-win-nossh'
            $c.GIT_TERMINAL_PROMPT | Should -BeExactly '0'
            $c.GCM_INTERACTIVE | Should -BeExactly 'never'
            $c.GIT_ASKPASS | Should -BeExactly ''
            $c.GIT_SSH_COMMAND | Should -BeExactly 'parent-GIT_SSH_COMMAND'
            $c.SSH_AUTH_SOCK | Should -BeExactly 'parent-SSH_AUTH_SOCK'
        }

        It 'never changes the environment of the parent shell' {
            (Get-Case $key 'env-win-ssh').parentUnchanged | Should -BeTrue
            (Get-Case $key 'env-win-nossh').parentUnchanged | Should -BeTrue
        }
    }

    Context 'failures' {
        It 'reports a failing fetch with one warning and no git error body' {
            $c = Get-Case $key 'fail'
            Assert-OneWarning $c "git fetch failed (exit 128): $repo"
            $c.screen | Should -Not -Match 'STUB-ERROR-BODY'
        }

        It 'cuts off a hanging fetch at -TimeoutMs with one warning' {
            $c = Get-Case $key 'timeoutShort'
            Assert-OneWarning $c "git fetch timed out after 3s: $repo"
            $c.ms | Should -BeLessThan 2500
            $c.exited | Should -BeTrue -Because 'the timed out process must be killed'
        }

        It 'cuts off a hanging fetch after 3 seconds by default' {
            $c = Get-Case $key 'timeoutDefault'
            Assert-OneWarning $c "git fetch timed out after 3s: $repo"
            $c.ms | Should -BeGreaterThan 2500
            $c.ms | Should -BeLessThan 6500
        }

        It 'reports a git that cannot start with one warning in total' {
            $c = Get-Case $key 'noExe'
            $c.started | Should -BeFalse
            Assert-OneWarning $c "git fetch could not start: $repo"
        }

        It 'returns $false silently for a $null process' {
            (Get-Case $key 'nullProcess').returned | Should -BeExactly 'Boolean:False'
        }
    }

    Context 'git invocation' {
        It 'runs the first git on PATH when -GitPath is omitted' {
            $c = Get-Case $key 'path'
            Assert-Success $c
            $c.stubArgs | Should -Match "^-C `"$([regex]::Escape($repo))`" fetch\b"
        }

        It 'updates the refs of a real clone, path with a space<Label>' -ForEach @(
            @{ Label = ''; Suffix = '' }
            @{ Label = ' and a trailing backslash'; Suffix = '\' }
        ) {
            $c = Get-Case $key "realFetch$Suffix"
            Assert-Success $c
            $c.noisy | Should -BeTrue
            $c.refs.tracking | Should -Be $c.refs.remote
            $c.refs.fetchHead | Should -Match "^$($c.refs.remote)"
        }
    }
}

Describe 'startup fetch wiring on <Engine>' -Tag 'target:install/win/profile.ps1' -ForEach $engines {
    BeforeAll {
        $key = "$Engine/wiring"
        $expected = @($script:RepoNames | ForEach-Object { Join-Path $script:Runs[$key].Work $_ } | Sort-Object)
    }

    It 'launches the four repos, without -GitPath, before the first wait' {
        $events = @((Get-Case $key '<none>').events)
        $starts = @($events | Where-Object kind -EQ 'start')
        @($starts.path | Sort-Object) | Should -Be $expected -Because 'every fetch must go through Start-StartupFetch'
        @($starts.keys | Sort-Object -Unique) | Should -Be 'RepoPath'
        @($events | Select-Object -First 4).kind | Should -Be @('start', 'start', 'start', 'start')
        @($events | Where-Object kind -EQ 'raw-start-process').Count | Should -Be 0
    }

    It 'waits for the same four repos without -TimeoutMs' {
        $waits = @((Get-Case $key '<none>').events | Where-Object kind -EQ 'wait')
        @($waits.path | Sort-Object) | Should -Be $expected -Because 'every fetch must go through Wait-StartupFetch'
        @($waits.keys | Sort-Object -Unique) | Should -Be 'Process,RepoPath'
        foreach ($w in $waits) { $w.processPath | Should -Be $w.path }
    }

    It 'merges every repo when all fetches succeed' {
        $c = Get-Case $key '<none>'
        $merged = @($c.events | Where-Object { $_.kind -eq 'git' -and $_.verb -like 'merge --ff-only*' })
        @($merged.path | Sort-Object) | Should -Be $expected
        @($c.warnings).Count | Should -Be 0
        @($c.errors).Count | Should -Be 0
    }

    It 'merges nothing and adds no warning when no fetch could start' {
        $c = Get-Case $key '<start>'
        @($c.events | Where-Object kind -EQ 'start').Count | Should -Be 4
        @($c.events | Where-Object kind -EQ 'git').Count | Should -Be 0
        @($c.warnings).Count | Should -Be 0
        @($c.errors).Count | Should -Be 0
    }
}

Describe 'startup fetch wiring on <Engine> when <Failing> fails' -Tag 'target:install/win/profile.ps1' -ForEach $wiringCases {
    It 'skips the merge of that repo only and adds no warning' {
        $key = "$Engine/wiring"
        $c = Get-Case $key $Failing
        $expected = @($script:RepoNames | Where-Object { $_ -ne $Failing } | ForEach-Object { Join-Path $script:Runs[$key].Work $_ } | Sort-Object)
        $merged = @($c.events | Where-Object { $_.kind -eq 'git' -and $_.verb -like 'merge --ff-only*' })
        @($merged.path | Sort-Object) | Should -Be $expected
        @($c.warnings).Count | Should -Be 0
        @($c.errors).Count | Should -Be 0
    }
}

Describe 'startup fetch structure of profile.ps1' -Tag 'target:install/win/profile.ps1' {
    BeforeAll {
        $tokens = $null; $parseErrors = $null
        $ast = [System.Management.Automation.Language.Parser]::ParseFile($script:ProfilePs1, [ref]$tokens, [ref]$parseErrors)
        $definitions = @($ast.EndBlock.Statements | Where-Object {
            $_ -is [System.Management.Automation.Language.FunctionDefinitionAst] -and $_.Name -in 'Start-StartupFetch', 'Wait-StartupFetch' })
        $gitIf = @($ast.EndBlock.Statements | Where-Object {
            $_ -is [System.Management.Automation.Language.IfStatementAst] -and $_.Clauses[0].Item1.Extent.Text -match 'Get-Command git\b' })
        function Test-OutsideDefinition($Node) {
            -not @($definitions | Where-Object { $Node.Extent.StartOffset -ge $_.Extent.StartOffset -and $Node.Extent.EndOffset -le $_.Extent.EndOffset })
        }
    }

    It 'defines both functions before the git statement' {
        $gitIf.Count | Should -Be 1
        @($definitions.Name | Sort-Object) | Should -Be @('Start-StartupFetch', 'Wait-StartupFetch') -Because 'profile.ps1 must define both at top level'
        foreach ($d in $definitions) { $d.Extent.EndOffset | Should -BeLessThan $gitIf[0].Extent.StartOffset }
    }

    It 'never waits for or kills a process outside the two functions' {
        $calls = @($ast.FindAll({ param($n) $n -is [System.Management.Automation.Language.InvokeMemberExpressionAst] -and
            $n.Member.Extent.Text -in 'WaitForExit', 'Kill' }, $true) | Where-Object { Test-OutsideDefinition $_ })
        @($calls | ForEach-Object { "L$($_.Extent.StartLineNumber): $($_.Extent.Text)" }) | Should -BeNullOrEmpty
    }

    It 'never launches git through Start-Process outside the two functions' {
        $calls = @($ast.FindAll({ param($n) $n -is [System.Management.Automation.Language.CommandAst] -and
            $n.GetCommandName() -eq 'Start-Process' -and $n.Extent.Text -match '\bgit\b' }, $true) | Where-Object { Test-OutsideDefinition $_ })
        @($calls | ForEach-Object { "L$($_.Extent.StartLineNumber): $($_.Extent.Text)" }) | Should -BeNullOrEmpty
    }
}
