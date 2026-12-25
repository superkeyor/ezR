#!/usr/bin/env bash
# Install ezR with its own R (uvr) on macOS or Linux, or upgrade it. See -h.
set -euo pipefail

usage() {
    cat <<'HELP'
Install R and ezR with all its packages, at the versions ezR is tested with, in ~/uvr/rho.

Usage: install.sh [--default] [-r VERSION] [-d DATE] [-s SOURCE] [PACKAGE...]
       install.sh --upgrade [-r VERSION] [-d DATE]

  PACKAGE               Extra package(s): CRAN name or user/repo.
  --default             Make this the R of the terminal: put R and Rscript into ~/.local/bin.
  --upgrade             Move ~/uvr/rho to the R, packages and ezR of the newest ezR.
  -r, --r VERSION       R version (default: the one ezR is tested with).
  -d, --date DATE       CRAN snapshot YYYY-MM-DD (default: the one ezR is tested with).
  -s, --source SOURCE   ezR from user/repo[@ref] or a local folder (default: superkeyor/ezR).
  -h, --help            Show this help.

Notes:
  1. It uses uvr (https://github.com/nbafrank/uvr), which is installed if missing. No admin rights are needed.
  2. An R you already have is not touched and stays the R of the terminal without --default. RStudio uses the new one;
     change that in Tools > Global Options > General > R version.
  3. A second run changes nothing. If the setup failed midway, delete ~/uvr/rho and run it again.
  4. --upgrade goes back to the old versions if it fails. It removes packages that ezR no longer needs, and keeps those
     you added.

Example:
  curl -fsSL https://raw.githubusercontent.com/superkeyor/ezR/master/inst/install.sh | bash
  curl -fsSL https://raw.githubusercontent.com/superkeyor/ezR/master/inst/install.sh | bash -s -- --default brms
HELP
}

die() { echo "Error: $*" >&2; exit 1; }

# value of KEY = "VALUE" in the uvr.toml of rho
toml() { sed -n "s/^$1 = \"\(.*\)\".*/\1/p" "$dir/uvr.toml"; }

# rver, date: what ezR from $1 (user/repo[@ref] or a local folder) is tested with
read_pins() {
    local desc ref=HEAD
    if [[ -d $1 ]]; then
        desc=$(cat "$1/DESCRIPTION")
    else
        if [[ $1 == *@* ]]; then ref=${1#*@}; fi
        desc=$(curl -fsSL "https://raw.githubusercontent.com/${1%@*}/$ref/DESCRIPTION")
    fi || die "could not read the DESCRIPTION of $1"
    rver=$(sed -n 's|^Config/ezR/r-version: *||p' <<< "$desc")
    date=$(sed -n 's|^Config/ezR/cran-snapshot: *||p' <<< "$desc")
    [[ -n $rver && -n $date ]] || die "no R version and snapshot date in the DESCRIPTION of $1"
}

install_r() {
    local log
    log=$(uvr r install "$1" 2>&1) || die "uvr could not install R $1: $log"
}

# read_pins, but -r and -d come first
choose_pins() {
    local have_r=$rver have_date=$date
    if [[ -z $rver || -z $date ]]; then
        read_pins "$1"
        rver=${have_r:-$rver} date=${have_date:-$date}
    fi
}

create() {
    choose_pins "$src"
    echo "Installing R $rver and the packages of $date to $dir ..."
    install_r "$rver"
    mkdir -p "$dir"
    cd "$dir"
    uvr init -q --bare --here rho --r-version "$rver"
    printf '\n[resolution]\nexclude-newer = "%s"\n' "$date" >> uvr.toml
    uvr add -q "$src" ${pkgs[@]+"${pkgs[@]}"} || die "setup failed, see above; $dir is left for you to inspect"
}

upgrade() {
    local ref given=$rver$date
    cd "$dir"
    # where ezR is from: { git = "user/repo", rev = "ref" } or { path = "folder" }
    src=$(sed -nE 's/^ezR = \{.*(git|path) = "([^"]*)".*/\2/p' uvr.toml)
    ref=$(sed -nE 's/^ezR = \{.*rev = "([^"]*)".*/\1/p' uvr.toml)
    choose_pins "${src:-superkeyor/ezR}${ref:+@$ref}"
    echo "R $(toml r_version) -> $rver, packages of $(toml exclude-newer) -> $date"
    install_r "$rver"
    cp uvr.toml uvr.toml.old
    cp uvr.lock uvr.lock.old
    sed -e "s/^r_version = .*/r_version = \"$rver\"/" -e "s/^exclude-newer = .*/exclude-newer = \"$date\"/" uvr.toml.old > uvr.toml
    # update leaves packages that are no longer needed, sync removes them
    if ! { uvr update && uvr sync; }; then
        mv uvr.toml.old uvr.toml
        mv uvr.lock.old uvr.lock
        uvr sync >/dev/null 2>&1 || true
        die "upgrade failed, see above; the old versions are back"
    fi
    rm uvr.toml.old uvr.lock.old
    if [[ -n $given ]]; then return; fi
    # GitHub can deliver the old DESCRIPTION for some minutes after a push
    src="$dir/.uvr/library/ezR"
    read_pins "$src"
    [[ $rver == "$(toml r_version)" && $date == "$(toml exclude-newer)" ]] || echo "NOTE: the new ezR wants R $rver and the packages of $date: run the upgrade again in some minutes." >&2
}

# R and Rscript in ~/.local/bin start the R of rho
write_commands() {
    local cmd file mark="# made by the install.sh of ezR"
    for cmd in R Rscript; do
        file="$HOME/.local/bin/$cmd"
        if [[ -e $file || -L $file ]] && ! grep -qF "$mark" "$file" 2>/dev/null; then
            echo "NOTE: $file is not from ezR and was left alone, so it stays the $cmd of the terminal." >&2
            continue
        fi
        # an upgrade follows only where they were wanted before
        if (( ! default )) && [[ ! -e $file ]]; then continue; fi
        # R_LIBS_USER: also for --vanilla, which skips the startup files
        printf '#!/bin/sh\n%s\nR_LIBS_USER="${R_LIBS_USER:-%s}" exec "%s" "$@"\n' "$mark" "$dir/.uvr/library" "$(dirname "$r")/$cmd" > "$file.new"
        chmod +x "$file.new"
        mv "$file.new" "$file"
    done
}

main() {
    local dir="$HOME/uvr/rho" src=superkeyor/ezR rver="" date="" default=0 upgrade=0 r installer
    local -a pkgs=()
    while (( $# )); do
        case "$1" in
            -h|--help) usage; return ;;
            --default) default=1; shift ;;
            --upgrade) upgrade=1; shift ;;
            -r|--r|-d|--date|-s|--source)
                (( $# > 1 )) || die "option $1 requires a value"
                case "$1" in
                    -r|--r) rver=$2 ;;
                    -d|--date) date=$2 ;;
                    *) src=$2 ;;
                esac
                shift 2 ;;
            -*) die "unknown option $1, see -h" ;;
            *) pkgs+=("$1"); shift ;;
        esac
    done
    [[ -z $rver || $rver =~ ^[0-9]+\.[0-9]+\.[0-9]+$ ]] || die "R version $rver is not of the form X.Y.Z"
    [[ -z $date || $date =~ ^[0-9]{4}-[0-9]{2}-[0-9]{2}$ ]] || die "date $date is not of the form YYYY-MM-DD"
    if [[ -d $src ]]; then src=$(cd "$src" && pwd); fi

    export PATH="$HOME/.local/bin:$PATH"
    # those of an activated project would send the packages there
    unset R_HOME RHOME R_LIBS R_LIBS_USER R_LIBS_SITE UVR_PROJECT UVR_LIBRARY
    if ! type -P uvr >/dev/null; then
        installer=$(curl -fsSL https://raw.githubusercontent.com/nbafrank/uvr/main/install.sh) || die "could not download uvr"
        sh -s <<< "$installer" >/dev/null || die "could not install uvr"
    fi

    if (( upgrade )); then
        [[ -f $dir/uvr.toml ]] || die "$dir does not exist yet, run this without --upgrade"
        upgrade
    elif [[ -d $dir/.uvr/library/ezR ]]; then
        echo "$dir exists already: its packages stay as they are (--upgrade for newer ones, \`uvr add\` there for more)."
    elif [[ -e $dir ]]; then
        die "an unfinished setup is in $dir; delete that folder and run this again"
    else
        create
    fi

    r=$(cd "$dir" && uvr r find)
    write_commands
    cd "$HOME"
    R_LIBS="$dir/.uvr/library" "$r" --no-init-file --no-echo -e 'ezR::ez.setup(); cat(R.version.string, "with ezR", format(packageVersion("ezR")), "\n")'
    echo "Done: $r"
}

# on one line: --upgrade replaces this file while it runs
main "$@"; exit
