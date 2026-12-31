#!/usr/bin/env bash
# Make the version of Rez for CRAN, and run the check of CRAN on it. See -h.
set -euo pipefail

usage() {
    cat <<'HELP'
cran.sh - make the version of Rez for CRAN, and run the check of CRAN on it.

Usage:
    tools/cran.sh [--online | --submit] [--date DATE]
    --online       also check what needs the servers of CRAN: links, spelling, the versions already on CRAN. Before submitting
    --submit       run all tests and the check with --online, show what is on CRAN, ask, and upload it. publish.sh --cran runs this
    --date DATE    the CRAN snapshot for the lists of packages (default: the one in DESCRIPTION)
    -h, --help     show this help

Notes:
    1. It is Rez without R/os.R and R/os-setup.R, the tools for this computer, and without the packages that only they need.
       It is made new each time in tools/results/cran: never edit it there.
    2. The file to submit is tools/results/cran/Rez_VERSION.tar.gz. Nothing is submitted without --submit and your y.
    3. It fails with an ERROR or a WARNING. A NOTE is only shown.
    4. It has no tests. Run them on the full Rez: tools/rez.sh test --all
    5. After --submit, CRAN sends a link to the maintainer: click it, or nothing happens. Then CRAN checks the package on Windows
       and Linux, and answers by email. A new or archived package is also looked at by a person.
    6. An archived package is submitted in the same way, with a higher version and a message that says what was fixed.
    7. Submit when CRAN asks for it or for something new, at most every 1-2 months. CRAN is closed around the new year.

Example:
    tools/cran.sh --online
    tools/cran.sh --submit

See also:
    publish.sh --cran, tools/rez.sh, tools/monthly.sh check
HELP
}

die() { echo "cran.sh: $*" >&2; exit 1; }
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
online=false
submit=false
date=$(sed -n 's|^Config/Rez/cran-snapshot: *||p' "$root/DESCRIPTION")
while [[ $# -gt 0 ]]; do
    case $1 in
        --online) online=true; shift ;;
        --submit) online=true; submit=true; shift ;;
        --date) [[ ${2:-} =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}$ ]] || die "--date needs a date, eg, 2026-12-23"; date=$2; shift 2 ;;
        -h|--help|help) usage; exit ;;
        *) die "unknown option: $1 (see -h)" ;;
    esac
done

# state: new, on CRAN or archived; last: the newest version that CRAN has or had; about: a line for the user
on_cran() {
    local page
    # without -f, an error of the network would look like a package that is not there
    get() { curl -sSL --retry 3 -w '\n%{http_code}' "https://cran.r-project.org/$1"; }
    page=$(get web/packages/Rez/DESCRIPTION) || die "cannot reach CRAN"
    case ${page##*$'\n'} in
        200)
            state="on CRAN"
            last=$(sed -n 's/^Version: *//p' <<< "$page")
            about="version $last is on CRAN since $(sed -n 's|^Date/Publication: *\([0-9-]*\).*|\1|p' <<< "$page")"
            return ;;
        404) ;;
        *) die "CRAN answers with an error, try again later" ;;
    esac
    page=$(get src/contrib/Archive/Rez/) || die "cannot reach CRAN"
    case ${page##*$'\n'} in
        200)
            state=archived
            last=$(grep -oE 'Rez_[0-9.-]+\.tar\.gz' <<< "$page" | sed 's/^Rez_//; s/\.tar\.gz$//' | sort -uV | tail -n1)
            about="version $last was archived. $(get web/packages/Rez/index.html | sed 's/<[^>]*>//g' | grep -iE '^ *archived on' || true)" ;;
        404) state=new; last=; about="Rez was never on CRAN" ;;
        *) die "CRAN answers with an error, try again later" ;;
    esac
}

if $submit; then
    [[ -t 0 ]] || die "--submit asks before it uploads: run it in a terminal"
    version=$(sed -n 's/^Version: *//p' "$root/DESCRIPTION")
    on_cran
    echo "CRAN: $about"
    if [[ -n $last && $(printf '%s\n' "$last" "$version" | sort -V | tail -n1) == "$last" ]]; then
        die "CRAN needs a version above $last: change Version in DESCRIPTION, eg, to $(date +%Y.%-m.%-d)"
    fi
    "$root/tools/rez.sh" test --all || die "not submitted: a test failed"
fi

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

$submit || exit 0
file=$(ls "$out"/Rez_*.tar.gz)
# the maintainer, as in the package
{ read -r name; read -r email; } < <(Rscript -e 'm = Filter(function(p) "cre" %in% p$role, eval(parse(text=read.dcf("Rez/DESCRIPTION", "Authors@R"))))[[1]]; cat(paste(m$given,m$family), m$email, sep="\n"); cat("\n")')
echo
echo "Rez $version. CRAN: $about"
echo "CRAN sends the link to confirm to $email"
echo "$status"
case $state in
    new) message="This is a new submission." ;;
    archived)
        read -r -p "Message to CRAN, what was fixed since it was archived: " message
        [[ -n $message ]] || die "not submitted: CRAN wants to know what was fixed" ;;
    *) read -r -p "Message to CRAN (Enter for none): " message ;;
esac
read -r -p "Submit to CRAN? (y/N) " answer
[[ $answer == [yY]* ]] || { echo "Not submitted."; exit 0; }

# the form of https://cran.r-project.org/submit.html, as devtools::submit_cran fills it in: upload, then submit
url=https://xmpalantir.wu.ac.at/cransubmit/index2.php
by_hand="upload $file yourself at https://cran.r-project.org/submit.html"
post() { curl -sSL -o "$out/answer.html" -w '%{url_effective}' --fail --form-string "name=$name" --form-string "email=$email" "$@" "$url"; }
page=$(post --form-string pkg_id= --form-string "comment=$message" -F "uploaded_file=@$file;type=application/x-gzip" --form-string "upload=Upload package") \
    || die "not submitted, CRAN may be closed or down. Try later, or $by_hand"
id=$(sed -nE 's/.*[?&]pkg_id=([^&]+).*/\1/p' <<< "$page")
[[ -n $id ]] || die "not submitted, CRAN did not take the file (see $out/answer.html). Try later, or $by_hand"
page=$(post --form-string "pkg_id=$id" --form-string policy_check=1/ --form-string "submit=Submit package") || page=
[[ $page =~ [?\&]submit=1(\&|$) ]] || die "uploaded, but not submitted (see $out/answer.html). Try again, or $by_hand"
echo "Submitted. Now click the link in the email of CRAN to $email, otherwise nothing happens."
