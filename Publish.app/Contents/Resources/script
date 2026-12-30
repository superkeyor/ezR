#!/usr/bin/env bash
# Test Rez on this computer, commit and push it, and update the Rez installed here. See -h.

usage() {
    cat <<'HELP'
publish.sh - test Rez on this computer, commit everything as "update", push, and update the Rez installed here.

Usage:
    bash publish.sh [--no-test]
    --no-test     publish without the tests, for an urgent fix
    -h, --help    show this help

Notes:
    1. If the package does not load or a test fails, nothing is committed, pushed or installed.
    2. After the push, GitHub runs all tests on macOS, Windows and Linux, and mails if one fails.
    3. It stops without doing anything if nothing is uncommitted.

See also:
    tools/rez.sh test --all
HELP
}

test=1
case "${1:-}" in
    -h|--help) usage; exit ;;
    --no-test) test= ;;
    # macOS may start an app with an argument of its own, -psn_...
    ''|-psn_*) ;;
    *) usage >&2; exit 2 ;;
esac

source ~/.bash_profile

csd=$( cd "$( dirname "${BASH_SOURCE[0]}" )" && pwd )
# hack app
if [[ "$csd" == *.app/Contents/Resources ]]
then
    parentdir="$(dirname "$(pwd)")"
    parentdir="$(dirname "$parentdir")"
    csd="$(dirname "$parentdir")"
else
    csd=$csd
fi
# hack app done
package=$(basename "$csd")
cd $csd

if [[ -z $(git status -s) ]]
then
    echo "Tree is clean, no need to do anything, exiting..."
    exit
else
# stop here if the package does not load or a test fails, before anything is published
tools/rez.sh document local || exit 1
if [[ -n $test ]]; then
    tools/rez.sh test local || { echo "Not published: a test failed, see tools/results/local.log. To publish anyway: bash publish.sh --no-test"; exit 1; }
fi

# cd ..
# R --vanilla CMD INSTALL --no-multiarch --with-keep.source $package

cd $csd
git add -A 
git commit -m 'update' || exit 1
git push origin master || { echo "Committed, but not pushed. Run git push, then inst/install.sh --upgrade"; exit 1; }

# install directly from github
if [[ -f ~/uvr/rho/uvr.toml ]]; then
    # the versions from here: GitHub can deliver the old DESCRIPTION for some minutes after the push
    pin() { sed -n "s|^Config/Rez/$1: *||p" DESCRIPTION; }
    bash inst/install.sh --upgrade -r "$(pin r-version)" -d "$(pin cran-snapshot)"
else
    # upgrade='never': keep the pinned packages
    Rscript -e "remotes::install_github('superkeyor/Rez@master', INSTALL_opts = c('--no-multiarch', '--with-keep.source'), force = TRUE, upgrade = 'never')"
fi
fi

# tips about git push
# 1) use https (no git ssh)
# 2) Tell Git to use osxkeychain using the global credential.helper config by running (in the project folder):
#    git config --global credential.helper osxkeychain  
#    if credential-osxkeychain not installed, see https://help.github.com/articles/caching-your-github-password-in-git/
# 3) The next time you clone an HTTPS URL that requires a password, you'll be prompted for your username and password, 
#    and to grant access to the OSX keychain. After this, the username and password are stored in your keychain and 
#    you won't be required to type them in to Git again.
