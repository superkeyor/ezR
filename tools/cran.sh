#!/usr/bin/env bash
# Make the version of Rez for CRAN, and run the check of CRAN on it. See -h.
set -euo pipefail

usage() {
    cat <<'HELP'
cran.sh - make the version of Rez for CRAN, and run the check of CRAN on it.

Usage:
    tools/cran.sh [--online] [--date DATE]
    --online       also check what needs the servers of CRAN: links, spelling, the versions already on CRAN. Before submitting
    --date DATE    the CRAN snapshot for the lists of packages (default: the one in DESCRIPTION)
    -h, --help     show this help

Notes:
    1. It is Rez without R/os.R and R/os-setup.R, the tools for this computer, and without the packages that only they need.
       It is made new each time in tools/results/cran: never edit it there.
    2. The file to submit is tools/results/cran/Rez_VERSION.tar.gz. This script submits nothing.
    3. It fails with an ERROR or a WARNING. A NOTE is only shown.
    4. It has no tests. Run them on the full Rez: tools/rez.sh test --all

Example:
    tools/cran.sh --online

See also:
    tools/rez.sh, tools/monthly.sh check
HELP
}

die() { echo "cran.sh: $*" >&2; exit 1; }
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
online=false
date=$(sed -n 's|^Config/Rez/cran-snapshot: *||p' "$root/DESCRIPTION")
while [[ $# -gt 0 ]]; do
    case $1 in
        --online) online=true; shift ;;
        --date) [[ ${2:-} =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}$ ]] || die "--date needs a date, eg, 2026-12-23"; date=$2; shift 2 ;;
        -h|--help|help) usage; exit ;;
        *) die "unknown option: $1 (see -h)" ;;
    esac
done

out=$root/tools/results/cran
rm -rf "$out"
mkdir -p "$out"
# R on Windows does not know the paths of bash
if [[ ${OS:-} == Windows_NT ]]; then out=$(cygpath -m "$out"); fi
# the check asks each repository for its list of packages. The snapshot answers for all, but only CRAN itself knows
# the names that are taken. The user's .Rprofile is not read
snapshot=https://packagemanager.posit.co/cran/$date
cran=$snapshot
if $online; then cran=https://cran.r-project.org; fi
echo "options(repos=c(CRAN='$cran', BioCsoft='$snapshot', BioCann='$snapshot', BioCexp='$snapshot'))" > "$out/repos.R"
export R_PROFILE_USER=$out/repos.R _R_CHECK_CRAN_INCOMING_=$online

Rscript "$root/tools/cran.R" "$out"
cd "$out"
Rscript -e 'roxygen2::roxygenise("Rez")'
R CMD build --no-manual Rez
R CMD check --as-cran --no-manual Rez_*.tar.gz || true
status=$(grep '^Status:' Rez.Rcheck/00check.log) || die "the check did not finish"
if grep -qE 'ERROR|WARNING' <<< "$status"; then die "$status"; fi
echo "to submit: $(ls "$out"/Rez_*.tar.gz)"
