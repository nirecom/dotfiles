# Shell Startup Flow

## Linux/macOS (Zsh)

```
login
  → .zshrc
    → source detectos.sh (sets $OSDIST, $ISWSL, $ISM1)
    → source .profile_common (aliases, PATH, tool init)
    → Zinit plugins (autosuggestions, syntax-highlighting, completions)
    → Starship prompt
```

## Linux/macOS (Bash)

```
login
  → .bash_profile
    → source detectos.sh
    → source .profile_common
    → PS1 with __git_ps1
    → git auto-pull (fast-forward only, first shell only)
      → Skipped when CLAUDECODE is set and stdout is not a TTY (Claude Code's
        Bash tool always runs non-interactively — no benefit to the session-sync
        fetch there). No effect on Windows-native Claude Code bridging into WSL2
        (CLAUDECODE does not propagate into that shell).
      → If diverged (force push): prompt y/N to reset (marker file skips)
      → All merge output, diverged notices and reset output go to stderr, never
        stdout: tools that snapshot the profile's stdout (e.g. AI coding CLIs)
        would otherwise capture the text and corrupt values such as PATH.
```

## Windows PowerShell (PS5 / PS7)

```
PowerShell startup
  → Microsoft.PowerShell_profile.ps1 (symlink → install/win/profile.ps1)
    → ssh-agent start + load all keys ($HOME\.ssh\id_*)
    → git fetch + merge --ff-only (auto-pull dotfiles, agents, fornix-agent and
      the repos in ~/.config/dotfiles/fetch-repos.txt)
      → Fetches run in parallel, each detached from the console: ssh children
        sharing it can leave its input mode at 0, which breaks `git add -p`.
      → Fetches never prompt (ssh, git credentials, Git Credential Manager),
        because a detached prompt would be invisible.
      → A fetch that fails or exceeds its 3s wait prints one warning naming the
        repo and skips its merge. The git error text is not shown; run
        `git fetch` by hand to see it.
    → Repair broken file symlinks (atomic save detection, ~20ms)
    → ~/.local/bin PATH addition
    → Starship prompt init
    → fnm init (try/catch for SAC App Control)
```

## QNAP NAS

```
SSH login (shell: /bin/sh)
  → ~/.profile (symlink → .profile_qnap)
    → exec bash -l (dynamic path resolution: command -v bash)
      → ~/.bash_profile
        → source detectos.sh (OSDIST=qnap)
        → source .profile_common (Entware PATH, aliases, git-prompt)
        → PS1 (raw readline markers \001/\002 for ANSI escape handling)
```
