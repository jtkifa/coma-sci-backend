#!/bin/bash
# Export cl-cairoplot, hershey-fonts-jk and cl-ez-gtk-server from this
# monorepo's committed HEAD
# into working copies of their GitHub repositories, and commit there as jetmonk.
# Nothing is pushed.  (Not itself published: it names monorepo paths.)
#
#   publish-github.sh DEST "commit message"
#
# DEST holds the working copies DEST/cl-cairoplot, DEST/hershey-fonts-jk and
# DEST/cl-ez-gtk-server:
# existing clones of the GitHub repositories are updated (a new commit with
# the current files); missing ones are created empty on branch master.
# Afterwards, in each:  git push origin master
set -euo pipefail

DEST=${1:?usage: publish-github.sh DEST "commit message"}
MESSAGE=${2:?usage: publish-github.sh DEST "commit message"}
ROOT=$(git -C "$(dirname "$0")" rev-parse --show-toplevel)
NAME=jetmonk
EMAIL=47283218+jetmonk@users.noreply.github.com

# tracked files of monorepo directory PREFIX (at HEAD) into TARGET, with
# STRIP leading path components removed
extract() {
    local prefix=$1 target=$2 strip=$3
    git -C "$ROOT" archive HEAD "$prefix" | tar -x -C "$target" --strip-components="$strip"
}

prepare() {
    local repo=$1 dir=$DEST/$1
    mkdir -p "$dir"
    if [ ! -d "$dir/.git" ]; then
        git -C "$dir" init -q -b master
        git -C "$dir" remote add origin "git@github.com:jetmonk/$repo.git"
        # push with the jetmonk key only (~/.ssh/config's github.com entry
        # would offer another account's key first)
        git -C "$dir" config core.sshCommand \
            "ssh -F /dev/null -i ~/.ssh/id_github_jetmonk -o IdentitiesOnly=yes"
    fi
    # start from an empty tree, so files deleted here are deleted there
    git -C "$dir" rm -rq --ignore-unmatch . >/dev/null
    find "$dir" -mindepth 1 -maxdepth 1 ! -name .git -exec rm -rf {} +
}

commit() {
    local dir=$DEST/$1
    git -C "$dir" add -A
    if git -C "$dir" diff --cached --quiet; then
        echo "$1: no changes"
    else
        GIT_AUTHOR_NAME=$NAME GIT_AUTHOR_EMAIL=$EMAIL \
        GIT_COMMITTER_NAME=$NAME GIT_COMMITTER_EMAIL=$EMAIL \
            git -C "$dir" commit -q -m "$MESSAGE"
        echo "$1: $(git -C "$dir" log --oneline -1)"
    fi
}

prepare cl-cairoplot
extract jlib/cl-cairoplot "$DEST/cl-cairoplot" 2
rm -f "$DEST/cl-cairoplot/CLAUDE.md" "$DEST/cl-cairoplot/publish-github.sh"
commit cl-cairoplot

prepare hershey-fonts-jk
extract jlib/jk-hershey "$DEST/hershey-fonts-jk" 2
extract jlib/cl-cairo-hershey-fonts "$DEST/hershey-fonts-jk" 1
commit hershey-fonts-jk

prepare cl-ez-gtk-server
extract jlib/cl-ez-gtk-server "$DEST/cl-ez-gtk-server" 2
commit cl-ez-gtk-server
