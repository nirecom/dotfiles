#!/usr/bin/env bash
# Tests: install/deployed-sources.txt
# Tags: installer, deployed-sources, symlink, pwsh-not-required, scope:common
# Test: install/deployed-sources.txt declares how the installers deploy each repo source.
# Verifies the row format, the role names, the declared paths, and that every symlink source is declared.
set -euo pipefail

DOTFILES_DIR="$(cd "$(dirname "$0")/.." && pwd)"
DECL_REL="install/deployed-sources.txt"
DECL="$DOTFILES_DIR/$DECL_REL"
ERRORS=0
pass() { echo "  PASS: $1"; }
fail() { echo "  FAIL: $1"; ERRORS=$((ERRORS + 1)); }
# report <name> <problems>: pass when <problems> is empty.
report() { if [[ -z "$2" ]]; then pass "$1"; else fail "$1:"; printf '%s' "$2" | sed 's/^/      /'; fi; }

# with_slash: append / to each repo-relative path on stdin that is a directory.
with_slash() {
    local rel
    while IFS= read -r rel; do
        if [[ -d "$DOTFILES_DIR/$rel" ]]; then echo "$rel/"; else echo "$rel"; fi
    done
}

# sh_sources <file...>: sources a shell script links; a comment line is skipped.
sh_sources() {
    sed -nE 's#^[^\#]*(^|[[:space:];&|(])(link_file|ln[[:space:]]+-[[:alpha:]]*s[[:alpha:]]*)[[:space:]]+"?\$(DOTFILES_DIR|\{DOTFILES_DIR\})"?/([^"[:space:];]+).*#\4#p' "$@"
}
# ps_sources <file...>: sources the PowerShell link script names.
ps_sources() {
    sed -nE -e "s#^[^\#]*(^|[^\$[:alnum:]_])Source[[:space:]]*=[[:space:]]*[\"']([^\"'\$]+)[\"'].*#\2#p" \
        -e "s#^[[:space:]]*\\\$profileSource[[:space:]]*=[[:space:]]*Join-Path[[:space:]]+\\\$DotfilesDir[[:space:]]+[\"']([^\"'\$]+)[\"'].*#\1#p" "$@" | tr '\\' '/'
}

# link_sources: every repo-relative symlink source named in the link scripts.
link_sources() {
    {
        local script
        while IFS= read -r script; do sh_sources "$script"; done < <(find "$DOTFILES_DIR" -name '*.sh' \( -path "$DOTFILES_DIR/install/*" -o -path "$DOTFILES_DIR/install.sh" \))
        ps_sources "$DOTFILES_DIR/install/win/dotfileslink.ps1"
    } | with_slash | sort -u
}

echo "=== deployed-sources declaration tests ==="

echo ""
echo "--- the extractors read each normal spelling and skip comments ---"
got="$(printf '%s\n' 'link_file "$DOTFILES_DIR/a" x' '    ln -sf "${DOTFILES_DIR}/b" x' 'true && ln -s "$DOTFILES_DIR"/c x' \
    'if ok; then ln -sfn $DOTFILES_DIR/d x; fi' '#link_file "$DOTFILES_DIR/commented" x' 'ok # ln -s "$DOTFILES_DIR/commented" x' | sh_sources | tr '\n' ' ')"
if [[ "$got" == "a b c d " ]]; then pass "shell spellings"; else fail "shell spellings: got '$got'"; fi
got="$(printf '%s\n' '    @{ Source = "a"; Dest = "x" }' "    @{Source='b'; Dest='x'}" '    @{ Dest = "x"; Source = "c" }' \
    '$profileSource  =  Join-Path $DotfilesDir "d\e"' '# @{ Source = "commented" }' | ps_sources | tr '\n' ' ')"
if [[ "$got" == "a b c d/e " ]]; then pass "PowerShell spellings"; else fail "PowerShell spellings: got '$got'"; fi

echo ""
echo "--- symlink sources are found in the link scripts ---"
SOURCES="$(link_sources)"
missing=""
for want in .zshrc .profile_qnap filetype.vim .config/git/ .config/starship-powershell.toml install/win/profile.ps1; do
    grep -qxF -- "$want" <<< "$SOURCES" || missing+="$want"$'\n'
done
report "one source of every link script is extracted" "$missing"

echo ""
echo "--- $DECL_REL ---"
if [[ -f "$DECL" ]]; then
    pass "$DECL_REL exists"
else
    fail "$DECL_REL does not exist"
    echo ""
    echo "FAILED: $ERRORS error(s)"
    exit 1
fi

bad_format="" bad_role="" bad_path="" bad_slash="" links="" own_role="" rows=0
while read -r role rel kind rest || [[ -n "$role" ]]; do
    [[ -z "$role" || "$role" == \#* ]] && continue
    rows=$((rows + 1))
    bare="/${rel%/}/"
    if [[ -n "$rest" || ! "$kind" =~ ^(required|optional)$ || "$bare" == *//* || "$bare" == */./* || "$bare" == */../* || "$rel" == *\\* || "$rel" == [A-Za-z]:* ]]; then
        bad_format+="$role $rel $kind $rest"$'\n'
        continue
    fi
    case "$role" in
        settings-base|settings-extension|copy-source|apply-source|symlink-source) ;;
        launcher-source|launcher-list|runtime-data|docs|unreached) ;;
        *) bad_role+="$role $rel"$'\n' ;;
    esac
    [[ "$kind" == optional || -e "$DOTFILES_DIR/$rel" ]] || bad_path+="$rel"$'\n'
    if [[ -d "$DOTFILES_DIR/$rel" && "$rel" != */ ]]; then bad_slash+="$rel"$'\n'; fi
    if [[ "$rel" == */ && -f "$DOTFILES_DIR/${rel%/}" ]]; then bad_slash+="$rel"$'\n'; fi
    if [[ "$role" == symlink-source ]]; then links+="$rel"$'\n'; fi
    if [[ "$rel" == "$DECL_REL" ]]; then own_role+="$role "; fi
done < <(tr -d '\r' < "$DECL")

if [[ "$rows" -gt 0 ]]; then pass "the declaration has rows"; else fail "the declaration has no rows"; fi
report "every row is <role> <path> <required|optional>" "$bad_format"
report "every role is known" "$bad_role"
report "every required path exists" "$bad_path"
report "a declared directory ends with / and a declared file does not" "$bad_slash"

undeclared=""
while IFS= read -r src; do
    grep -qxF -- "$src" <<< "$links" || undeclared+="$src"$'\n'
done <<< "$SOURCES"
report "every symlink source is declared symlink-source" "$undeclared"

if [[ "$own_role" == "runtime-data " ]]; then
    pass "$DECL_REL declares itself runtime-data"
else
    fail "$DECL_REL must declare itself runtime-data once, got '$own_role'"
fi

echo ""
if [[ "$ERRORS" -eq 0 ]]; then
    echo "All deployed-sources tests passed."
    exit 0
else
    echo "FAILED: $ERRORS error(s)"
    exit 1
fi
