#!/usr/bin/env bash
# Test Rez with its pinned versions, the newest packages and newer R versions.
# GitHub runs it: .github/workflows/monthly.yml, and push.yml with the pinned versions only
set -euo pipefail

usage() {
    cat <<'HELP'
monthly.sh - test Rez with its pinned versions, the newest packages and newer R versions.

Usage:
    tools/monthly.sh COMMAND [ARGS]
    versions         what to test, as JSON: "R DATE" of the pins, the pinned R and every newer one with yesterday's packages
    test [R DATE]    run all tests on this computer with R and the CRAN snapshot of DATE (default: the pins);
                     the log goes to tools/results/monthly
    check [R DATE]   run the check of CRAN on Rez (tools/cran.sh) in the same way (default: the pinned R with
                     yesterday's packages)
    report FOLDER    what failed, from the logs in FOLDER
    -h, --help       show this help

Notes:
    1. test installs uvr if it is missing, and the R version with uvr. All else is in a temporary folder: the pins in
       DESCRIPTION and the packages of this computer stay as they are.
    2. A newer R that uvr does not have for this system yet is skipped. A package that is missing is a failure.
    3. check fails with an ERROR or a WARNING. A NOTE is only in the log.

Example:
    tools/monthly.sh test 4.6.2 2026-12-23

See also:
    tools/rez.sh upgrade, tools/cran.sh
HELP
}

die() { echo "monthly.sh: $*" >&2; exit 1; }
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
cd "$root"
pin() { sed -n "s|^Config/Rez/$1: *||p" DESCRIPTION; }

# GNU, else macOS
yesterday() { date -u -d yesterday +%F 2>/dev/null || date -u -v-1d +%F; }

cmd_versions() {
    local r major list yesterday v out
    r=$(pin r-version)
    major=${r%%.*}
    yesterday=$(yesterday)
    list=$(curl -fsSL --retry 3 "https://cran.r-project.org/src/base/R-$major/") || die "cannot read the R versions of CRAN"
    # there is no folder for the next major version until it is released
    list+=$(curl -fsSL "https://cran.r-project.org/src/base/R-$((major+1))/" 2>/dev/null || true)
    out="\"$r $(pin cran-snapshot)\",\"$r $yesterday\""
    # the versions after the pinned one
    for v in $({ grep -oE 'R-[0-9]+\.[0-9]+\.[0-9]+\.tar\.gz' <<< "$list" | sed -E 's/^R-|\.tar\.gz$//g'; echo "$r"; } | sort -uV | sed "1,/^${r//./\\.}\$/d"); do
        out+=",\"$v $yesterday\""
    done
    echo "[$out]"
}

install_uvr() {
    export PATH="$HOME/.local/bin:$PATH"
    if type -P uvr >/dev/null; then return; fi
    mkdir -p "$HOME/.local/bin"
    if [[ ${OS:-} == Windows_NT ]]; then
        curl -fsSL --retry 3 -o "$tmp/uvr.zip" https://github.com/nbafrank/uvr/releases/latest/download/uvr-x86_64-pc-windows-msvc.zip
        # the tar of Windows reads zip files; not every Git Bash has unzip
        "$(cygpath "$SYSTEMROOT")/System32/tar.exe" -xf "$(cygpath -m "$tmp/uvr.zip")" -C "$(cygpath -m "$HOME/.local/bin")"
    else
        curl -fsSL --retry 3 https://raw.githubusercontent.com/nbafrank/uvr/main/install.sh | sh
    fi
}

# what: test or check
run() {
    local what=$1 r=$2 date=$3 out rscript folder=$tmp
    install_uvr || { echo "NOT READY: uvr cannot be installed"; return 1; }
    if ! out=$(uvr r install "$r" 2>&1); then
        echo "$out"
        # only a newer R may be missing, and only for this reason, not eg, a failed download
        if [[ $r != "$(pin r-version)" && $out == *"not published for your platform"* ]]; then
            echo "RESULT skipped: uvr does not have R $r for this system yet"
            # shown on the page of the run, without a mail
            if [[ -n ${GITHUB_ACTIONS:-} ]]; then echo "::warning title=R $r skipped on $RUNNER_OS::not available from uvr yet, so not tested"; fi
            return
        fi
        echo "NOT READY: uvr cannot install R $r"
        return 1
    fi
    rscript=$HOME/.uvr/r-versions/$r/bin/Rscript
    mkdir "$tmp/Rez" "$tmp/lib"
    tar -cf - DESCRIPTION NAMESPACE LICENSE R man inst vignettes tests tools/*.R tools/cran.sh | tar -xf - -C "$tmp/Rez"
    sed -e "s|^Config/Rez/r-version:.*|Config/Rez/r-version: $r|" -e "s|^Config/Rez/cran-snapshot:.*|Config/Rez/cran-snapshot: $date|" DESCRIPTION > "$tmp/Rez/DESCRIPTION"
    # R on Windows does not know the paths of bash
    if [[ ${OS:-} == Windows_NT ]]; then folder=$(cygpath -m "$tmp"); fi
    export R_LIBS=$folder/lib R_PROFILE_USER=$folder/none
    # the R for Linux looks for tar in /usr/bin/gtar, which Debian and Ubuntu do not have
    if [[ $OSTYPE == linux* ]]; then export TAR=tar; fi
    "$rscript" "$folder/Rez/tools/deps.R" || return 1
    if [[ $what == check ]]; then PATH=$(dirname "$rscript"):$PATH bash "$tmp/Rez/tools/cran.sh" --date "$date" || return 1
    else "$rscript" "$folder/Rez/tools/test.R" || return 1; fi
    echo "RESULT passed"
}

# what, R and DATE
logged() {
    [[ ${2:-} =~ ^[0-9]+\.[0-9]+\.[0-9]+$ && ${3:-} =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}$ ]] || die "$1 needs R and DATE, eg, 4.6.2 2026-12-23"
    local name="R $2, packages of $3"
    if [[ $1 == check ]]; then name="CRAN check, $name"; fi
    mkdir -p tools/results/monthly
    tmp=$(mktemp -d)
    trap 'rm -rf "$tmp"' EXIT
    run "$@" 2>&1 | tee "tools/results/monthly/$name.log"
}

cmd_test() {
    [[ $# -gt 0 ]] || set -- "$(pin r-version)" "$(pin cran-snapshot)"
    logged test "$@"
}

cmd_check() {
    [[ $# -gt 0 ]] || set -- "$(pin r-version)" "$(yesterday)"
    logged check "$@"
}

cmd_report() {
    [[ -d ${1:-} ]] || die "report needs the FOLDER with the logs"
    local log
    find "$1" -name '*.log' | sort | while IFS= read -r log; do
        if grep -qE '^RESULT (passed|skipped)' "$log"; then continue; fi
        # GitHub puts the logs of each system into a folder with its name
        printf '### %s: %s\n```\n' "$(basename "$(dirname "$log")")" "$(basename "$log" .log)"
        grep -E '^(failed:|NOT READY|Error|.*NOT IN SNAPSHOT|.*cases passed|── (Failure|Error)|\* checking .*(ERROR|WARNING)$|Status:)' "$log" | cut -c1-500 | sort -u | head -40 || tail -20 "$log"
        printf '```\n'
    done
}

case "${1:-help}" in
    versions|test|check|report) c=$1; shift
        if [[ ${1:-} == -h || ${1:-} == --help ]]; then usage; exit; fi
        "cmd_$c" "$@" ;;
    help|-h|--help) usage ;;
    *) usage >&2; exit 2 ;;
esac
