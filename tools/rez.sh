#!/usr/bin/env bash
# Test Rez, record its accepted results, and move it to newer dependencies. See -h.
set -euo pipefail

usage() {
    cat <<'HELP'
rez.sh - test Rez on the pinned R and packages, and upgrade it to newer ones.

Usage:
    tools/rez.sh COMMAND [ARGS]
    setup [MACHINE...]    install the pinned R where it is missing (default: vmm vmw orb)
    test                  install the pinned dependencies and Rez, run all tests on vmm (macOS), and on vmw and orb only
                          those that depend on the system (test-os.R). After every change, about 3 minutes
    test --all            all tests on vmm, vmw and orb. Before publishing, about 9 minutes
    test MACHINE...       all tests on these machines; "test local" takes about half a minute, publish.sh runs it
    test -f AREA [--all | MACHINE...]
                          only the test files with AREA in their name, eg, stats (default: vmm)
    baseline NAME...      accept the new results of these cases from the last test on vmm (--all for all)
    document [MACHINE]    regenerate NAMESPACE and man/ with the pinned roxygen2 (default: vmm)
    upgrade [DATE]        move Rez to the packages of DATE (default: yesterday): pin that CRAN snapshot and test with it
    help                  this help
    version               print the version of Rez
    -h, --help            show this help

Notes:
    1. The pin is in DESCRIPTION only: Config/Rez/r-version and Config/Rez/cran-snapshot.
    2. MACHINE is a testkit machine, started if needed (testkit list), or "local" for this computer.
       "local" installs the pinned packages into this computer's own R library, and tests in a temporary folder and library.
    3. A new or reset machine needs only: setup, then test. setup uses the installers of CRAN on macOS (arm64, needs sudo
       without password) and Windows, and on Linux the portable build of Posit in the testkit folder, without admin rights.
    4. test leaves the results of each machine in tools/results/MACHINE.
       Look at a difference before accepting it with baseline: git diff shows what was accepted.
    5. The machines are tested one after the other. vmw is the slowest: its R is made for Intel and emulated.
    6. upgrade tests with --all. It does not change the R version (edit DESCRIPTION, then setup), nor the Rez
       installed on this computer (publish.sh). If it fails, fix the code and run test again, or go back with: upgrade OLD_DATE.

Example:
    tools/rez.sh upgrade 2027-06-01
    tools/rez.sh test
    tools/rez.sh test -f stats vmw
    tools/rez.sh baseline scatter
HELP
}

die() { echo "rez.sh: $*" >&2; exit 1; }
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
cd "$root"
results=tools/results
machines_all=(vmm vmw orb)
pin() { sed -n "s|^Config/Rez/$1: *||p" DESCRIPTION; }

machine_os() {
    testkit list | awk -v m="$1" 'NR==1 {for (i=1; i<=NF; i++) if ($i=="OS") os=i} $1==m {print $os}'
}

# what a test needs of this folder, as a tar file
pack() { COPYFILE_DISABLE=1 tar --no-xattrs --exclude .DS_Store --exclude "$results" -cf "$1" DESCRIPTION NAMESPACE LICENSE R man inst tests tools; }

# copy the package to the testkit folder of a machine, as Rez/
push() {
    local m=$1 tmp
    tmp=$(mktemp -d)
    pack "$tmp/Rez.tar"
    testkit put "$m" "$tmp/Rez.tar" >/dev/null
    rm -r "$tmp"
    if [[ $(machine_os "$m") == windows ]]; then
        testkit run "$m" --plain $'if exist Rez rmdir /s /q Rez\nmkdir Rez\ntar -xf Rez.tar -C Rez'
    else
        testkit run "$m" --plain 'rm -rf Rez && mkdir Rez && tar -xf Rez.tar -C Rez'
    fi
}

# run Rscript with these arguments on a machine, in the folder that has Rez/
rscript() {
    local m=$1 v; shift
    v=$(pin r-version)
    if [[ $(machine_os "$m") == windows ]]; then
        # the installer picks either folder, depending on the processor
        testkit run "$m" --plain "@echo off
set \"RS=\"
for %%D in (\"%ProgramFiles%\" \"%ProgramFiles(x86)%\") do if exist \"%%~D\\R\\R-$v\\bin\\Rscript.exe\" set \"RS=%%~D\\R\\R-$v\\bin\\Rscript.exe\"
if not defined RS echo R $v is not installed, run: tools/rez.sh setup $m& exit /b 1
\"%RS%\" $*"
    else
        # on Linux setup puts R in the testkit folder. That R looks for tar in /usr/bin/gtar, which Debian does not have
        testkit run "$m" --plain "export PATH=\$PWD/R-$v/bin:/usr/local/bin:\$PATH LANG=en_US.UTF-8 TAR=tar
command -v Rscript >/dev/null || { echo 'R $v is not installed, run: tools/rez.sh setup $m'; exit 1; }
Rscript $*"
    fi
}

# Rscript of this computer, without the user's .Rprofile: it can load the installed Rez, which would be tested instead of this one
rscript_local() { R_PROFILE_USER="$root/$results/none" Rscript "$@"; }

test_on() {
    local m=$1 filter=$2 status=0 tmp
    if [[ $m == local ]]; then
        # in a copy, as on the other machines: tests may leave files, eg, Rplots.pdf
        tmp=$(mktemp -d)
        mkdir "$tmp/Rez"
        pack "$tmp/Rez.tar"
        tar -xf "$tmp/Rez.tar" -C "$tmp/Rez"
        rscript_local "$tmp/Rez/tools/deps.R" && REZ_RESULTS="$root/$results/local" rscript_local "$tmp/Rez/tools/test.R" $filter || status=1
        rm -r "$tmp"
        return $status
    fi
    push "$m"
    rscript "$m" Rez/tools/deps.R || return 1
    rscript "$m" Rez/tools/test.R $filter || status=1
    rm -rf "${results:?}/$m"
    testkit get "$m" Rez-results "$results/$m" >/dev/null || status=1
    return $status
}

known() {
    local m
    for m in "$@"; do
        [[ $m == local || -n $(machine_os "$m") ]] || die "unknown machine: $m (see testkit list)"
    done
}

start() {
    local m
    known "$@"
    for m in "$@"; do
        [[ $m == local ]] && continue
        testkit run "$m" --plain 'echo ok' >/dev/null 2>&1 && continue
        # win is a second account on vmw
        if [[ $m == win ]]; then testkit start vmw; else testkit start "$m"; fi >/dev/null
    done
}

setup_on() {
    local m=$1 v
    v=$(pin r-version)
    if rscript "$m" -e '"cat(R.version.string)"' 2>/dev/null | grep -qF "R version $v "; then
        echo "$m: R $v is installed"
        return
    fi
    echo "$m: installing R $v"
    case "$(machine_os "$m")" in
        macos) testkit run "$m" --plain "set -e
curl -fsSL -o R.pkg https://cran.r-project.org/bin/macosx/sonoma-arm64/base/R-$v-arm64.pkg
sudo -n installer -pkg R.pkg -target / >/dev/null
rm R.pkg" ;;
        # old/ has the current version as well
        windows) testkit run "$m" --plain "@echo off
curl -fsSL -o R-setup.exe https://cran.r-project.org/bin/windows/base/old/$v/R-$v-win.exe || exit /b 1
start /wait R-setup.exe /VERYSILENT /SUPPRESSMSGBOXES /NORESTART || exit /b 1
del R-setup.exe" ;;
        linux) testkit run "$m" --plain "set -e
case \$(uname -m) in aarch64) arch=-arm64 ;; *) arch= ;; esac
rm -rf R-new && mkdir R-new
curl -fsSL https://cdn.posit.co/r/manylinux_2_34/R-$v-manylinux_2_34\$arch.tar.gz | tar -xz -C R-new
rm -rf R-$v && mv R-new/$v R-$v && rmdir R-new" ;;
    esac || return 1
    rscript "$m" -e '"cat(R.version.string)"' | grep -F "R version $v "
}

cmd_setup() {
    [[ $# -gt 0 ]] || set -- "${machines_all[@]}"
    local m failed=()
    start "$@"
    for m in "$@"; do
        [[ $m != local ]] || die "install R on this computer yourself, see README.md"
        setup_on "$m" || failed+=("$m")
    done
    [[ ${#failed[@]} -eq 0 ]] || die "failed on: ${failed[*]}"
}

cmd_test() {
    local all= filter= m job log jobs=() failed=()
    while [[ ${1:-} == -* ]]; do
        case $1 in
            --all) all=1; shift ;;
            -f) [[ ${2:-} =~ ^[A-Za-z0-9-]+$ ]] || die "test -f needs an AREA, eg, stats"
                filter=$2; shift 2 ;;
            *) die "unknown option: $1 (see -h)" ;;
        esac
    done
    [[ -z $all || $# -eq 0 ]] || die "--all or MACHINE, not both"
    if [[ $# -gt 0 ]]; then jobs=("$@")
    elif [[ -n $all ]]; then jobs=("${machines_all[@]}")
    elif [[ -n $filter ]]; then jobs=(vmm)
    # what depended on the system so far was all in test-os.R
    else jobs=(vmm vmw:os orb:os); fi
    known "${jobs[@]%:*}"
    mkdir -p "$results"
    # one after the other: together they take longer, as the memory of this computer is too small for all
    for job in "${jobs[@]}"; do
        m=${job%:*}; [[ $job == *:* ]] && filter=${job#*:}
        log=$results/$m.log
        echo "== $m: ${filter:-all} tests"
        start "$m"
        # in the background, because set -e does not work in a function before ||
        test_on "$m" "$filter" >"$log" 2>&1 &
        wait $! || failed+=("$job")
        cat "$log"
    done
    [[ ${#failed[@]} -eq 0 ]] || die "failed on: ${failed[*]}"
    echo "passed on: ${jobs[*]}"
}

cmd_baseline() {
    [[ $# -gt 0 ]] || die "name the cases to accept, or --all"
    local n from=$results/vmm to=tests/testthat/golden
    [[ -d $from ]] || die "no results, run first: tools/rez.sh test vmm"
    mkdir -p "$to"
    if [[ $1 == --all ]]; then
        cp "$from"/*.txt "$to/"
        return
    fi
    for n in "$@"; do
        [[ -f $from/$n.txt ]] || die "no result for case: $n"
        cp "$from/$n.txt" "$to/"
    done
}

cmd_document() {
    local m=${1:-vmm} tmp
    if [[ $m == local ]]; then
        rscript_local tools/deps.R && rscript_local -e "roxygen2::roxygenise('.')"
        return
    fi
    start "$m"
    push "$m"
    rscript "$m" Rez/tools/deps.R
    rscript "$m" -e "\"roxygen2::roxygenise('Rez')\""
    tmp=$(mktemp -d)
    testkit get "$m" Rez "$tmp/Rez" >/dev/null
    [[ -s $tmp/Rez/NAMESPACE ]] || die "no NAMESPACE came back from $m"
    rsync -rc --delete "$tmp/Rez/man/" man/
    cp "$tmp/Rez/NAMESPACE" "$tmp/Rez/DESCRIPTION" .
    rm -r "$tmp"
}

cmd_upgrade() {
    local old date
    old=$(pin cran-snapshot)
    date=${1:-$(Rscript --vanilla -e 'cat(format(Sys.Date()-1))')}
    [[ $date =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}$ ]] || die "not a date (YYYY-MM-DD): $date"
    curl -fsIL -o /dev/null "https://packagemanager.posit.co/cran/$date/src/contrib/PACKAGES.gz" || die "no snapshot for $date"
    sed "s|^Config/Rez/cran-snapshot:.*|Config/Rez/cran-snapshot: $date|" DESCRIPTION >DESCRIPTION.new
    mv DESCRIPTION.new DESCRIPTION
    echo "snapshot: $old -> $date"
    # as a command of its own, because set -e does not work in a function before ||
    tools/rez.sh test --all || die "fix the code and run: tools/rez.sh test --all, or go back: tools/rez.sh upgrade $old"
}

case "${1:-help}" in
    setup|test|baseline|document|upgrade)
        c=$1; shift
        if [[ ${1:-} == -h || ${1:-} == --help ]]; then usage; exit; fi
        "cmd_$c" "$@" ;;
    help|-h|--help) usage ;;
    version|--version) sed -n 's/^Version: *//p' DESCRIPTION ;;
    *) usage >&2; exit 2 ;;
esac
