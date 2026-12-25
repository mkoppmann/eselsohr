#!/usr/bin/env bash
# Open and merge pull requests for the branch rewrite.
#
#   list                                  show the open pull requests, their gate, and failed nightly runs
#   macos                                 push this branch and test it on macOS, or show the result
#   images DIRECTORY                      push this branch and the PNG files for its description, and print their addresses
#   open [--draft] TITLE FILE [LABEL...]  push this branch and open its pull request, or update it
#   ready NUMBER                          end the draft state of a pull request
#   merge NUMBER                          rebase-merge a pull request whose gate is green
#
# FILE contains the description. AGENTS.md limits its length and that of the commit messages.
# An open pull request is ready to merge as soon as its gate is green,
# unless it is a draft or has the label blocked. Those from forks are left alone.
set -euo pipefail

repo=mkoppmann/eselsohr
base=rewrite
limit=3
export LC_ALL=C.UTF-8
cd "$(dirname "$0")/.."

die() {
    echo "$*" >&2
    exit 1
}

# Print the number, commit, branch, state, and title of each open pull request.
pulls() {
    gh api "repos/$repo/pulls?state=open&base=$base&per_page=100" --jq '
        .[] | select(.head.repo.full_name == "'"$repo"'")
        | [.number, .head.sha, .head.ref,
           (if .draft then "draft" elif any(.labels[]; .name == "blocked") then "blocked" else "ready" end),
           .title] | @tsv'
}

# The gate job only appears after the jobs it needs have ended.
# It doesn't include the workflow nix, but a pull request that started this one also waits for it.
gate() { # COMMIT
    local gate nix
    gate=$(gh api "repos/$repo/commits/$1/check-runs?per_page=100" --jq '
        [.check_runs[] | select(.app.slug == "github-actions")]
        | length as $checks
        | map(select(.name == "gate")) | max_by(.started_at)
        | if $checks == 0 then "missing"
          elif .status != "completed" then "running"
          elif .conclusion == "success" then "green"
          else "red" end')
    if [ "$gate" = green ]; then
        nix=$(gh api "repos/$repo/actions/workflows/nix.yml/runs?head_sha=$1" --jq '
            [.workflow_runs[] | select(.event != "workflow_dispatch")] | max_by(.created_at) // empty
            | if .status != "completed" then "running"
              elif .conclusion == "success" then "green"
              else "red" end')
    fi
    echo "${nix:-$gate}"
}

# Print the last run on rewrite of each workflow outside of gate if it failed.
# A pull request from a fork can also come from a branch named rewrite.
nightly() {
    local workflow
    for workflow in advisories macos nix; do
        gh api "repos/$repo/actions/workflows/$workflow.yml/runs?branch=$base&status=completed&per_page=20" --jq '
            [.workflow_runs[] | select(.event != "pull_request")][0] // empty
            | select(.conclusion | IN("success", "cancelled") | not)
            | "\(.name) on '"$base"': \(.conclusion), \(.html_url)"'
    done
}

list() {
    local open number commit state title gate conflict
    nightly
    open=$(pulls)
    [ -n "$open" ] || return 0
    while IFS=$'\t' read -r number commit _ state title; do
        gate=$(gate "$commit")
        conflict=$(gh api "repos/$repo/pulls/$number" --jq 'if .mergeable == false then ", in conflict" else "" end')
        echo "#$number: $state, gate $gate$conflict: $title"
    done <<<"$open"
}

# Print this branch if it may be pushed.
topic_branch() {
    local branch
    [ -z "$(git status --porcelain)" ] || die "Commit or remove the remaining changes first."
    branch=$(git symbolic-ref --short HEAD)
    case $branch in
        rewrite | main | openspec-migration) die "$branch is not the branch of a pull request." ;;
    esac
    echo "$branch"
}

# GitHub deletes merged branches, and --force-with-lease fails on the leftover reference.
# Fetching instead would accept commits that someone else pushed to this branch.
push() { # BRANCH or COMMIT:REF
    git remote prune origin >/dev/null
    git push --quiet --force-with-lease --set-upstream origin "$1"
}

macos() {
    [ $# -eq 0 ] || usage
    local branch commit workflow=repos/$repo/actions/workflows/macos.yml run
    branch=$(topic_branch)
    commit=$(git rev-parse HEAD)
    run=$(gh api "$workflow/runs?head_sha=$commit&per_page=1" --jq '
        .workflow_runs[] | "\(.conclusion // .status): \(.html_url)"')
    if [ -n "$run" ]; then
        echo "$run"
        return
    fi
    push "$branch"
    gh api "$workflow/dispatches" -f ref="$branch" --silent
    echo "The run takes about three minutes, or up to 15 after a change of the pins. Schedule a check that calls this command again."
}

# The images belong to a commit that the branch contains only for a moment, so that rewrite never contains them.
# GitHub still serves such a commit, but doesn’t promise for how long.
images() {
    [ $# -eq 1 ] || usage
    local branch commit file index files=("$1"/*.png)
    [ -s "${files[0]}" ] || die "$1 contains no PNG files."
    branch=$(topic_branch)

    index=$(mktemp -d)
    export GIT_INDEX_FILE=$index/index
    git read-tree HEAD
    for file in "${files[@]}"; do
        git update-index --add --cacheinfo "100644,$(git hash-object -w "$file"),screenshots/${file##*/}"
    done
    commit=$(git commit-tree "$(git write-tree)" -p HEAD -m Screenshots)
    unset GIT_INDEX_FILE
    rm -r "$index"

    push "$commit:refs/heads/$branch"
    push "$branch" || die "$branch may still contain the images on GitHub. Call this command again before it is merged."
    printf "https://raw.githubusercontent.com/$repo/$commit/screenshots/%s\n" "${files[@]##*/}"
}

# Count the words on standard input, without HTML tags, comments, and bare punctuation.
words() {
    awk '{ gsub(/<[^>]*>/, ""); for (i = 1; i <= NF; i++) if ($i ~ /[[:alnum:]]/) n++ } END { print n + 0 }'
}

# Refuse texts that are longer than people want to read.
check_lengths() { # DESCRIPTION
    local commits commit subject count long=""
    count=$(words <"$1")
    [ "$count" -le 150 ] || long+="The description has $count words, but the limit is 150."$'\n'
    git fetch --quiet origin "$base"
    # Commits of another pull request that this branch contains may have been rebased onto the base meanwhile.
    commits=$(git rev-list --no-merges --right-only --cherry-pick FETCH_HEAD...HEAD)
    for commit in $commits; do
        subject=$(git log -1 --format=%s "$commit")
        [ ${#subject} -lt 52 ] || long+="“${subject}” has ${#subject} characters, but the limit is 51."$'\n'
        count=$(git log -1 --format=%b "$commit" | words)
        [ "$count" -le 50 ] || long+="The body of “${subject}” has $count words, but the limit is 50."$'\n'
    done
    [ -z "$long" ] || die "${long}Keep the reason and leave out the rest, see “Writing” in AGENTS.md."
}

remind() { # NUMBER
    echo "The event that CI has finished may not arrive, so schedule a check in five minutes:"
    echo "scripts/pull-request.sh merge $1"
}

open() {
    local draft=false
    if [ "${1:-}" = --draft ]; then
        draft=true
        shift
    fi
    [ $# -ge 2 ] || usage
    local title=$1 description=$2 branch open existing="" active=0 number commit head state stored
    shift 2
    local labels=("$@")
    [ -s "$description" ] || die "$description is missing or empty."
    branch=$(topic_branch)
    check_lengths "$description"

    open=$(pulls)
    while IFS=$'\t' read -r number commit head state _; do
        if [ "$head" = "$branch" ]; then
            existing=$number
        elif [ -n "$number" ]; then
            [ "$state" = blocked ] || active=$((active + 1))
            if [ "$state" != ready ] && git merge-base --is-ancestor "$commit" HEAD 2>/dev/null; then
                echo "This branch contains #$number, which isn't ready, so it is blocked too."
                labels+=(blocked)
            fi
        fi
    done <<<"$open"
    if [ -z "$existing" ] && [ "$active" -ge "$limit" ]; then
        list >&2
        die "$limit pull requests are in progress. Merge one that is ready and green, or wait."
    fi

    push "$branch"
    if [ -n "$existing" ]; then
        number=$existing
        gh api -X PATCH "repos/$repo/pulls/$number" -f title="$title" -F body=@"$description" --silent
    else
        number=$(gh api "repos/$repo/pulls" -f title="$title" -f head="$branch" -f base="$base" \
            -F draft="$draft" -F body=@"$description" --jq .number)
    fi
    echo "https://github.com/$repo/pull/$number"
    # A link with a long address can arrive as code, while an additional blank line changes nothing.
    if stored=$(gh api "repos/$repo/pulls/$number" --jq .body); then
        diff --ignore-blank-lines <(printf '%s\n' "$(<"$description")") <(printf '%s\n' "$stored") ||
            echo "GitHub stored another description. Shorten a changed link, for example to 12 characters of its commit, and call this command again." >&2
    else
        echo "The stored description could not be compared with $description." >&2
    fi
    if [ ${#labels[@]} -gt 0 ]; then
        gh api "repos/$repo/issues/$number/labels" "${labels[@]/#/-flabels[]=}" --silent
    fi
    gh api "repos/$repo/issues/$number/assignees" -f 'assignees[]=mkoppmann' --silent
    remind "$number"
}

# GitHub only offers this through GraphQL, which cloud sessions replace with this path.
ready() {
    [ $# -eq 1 ] || usage
    gh api -X POST "repos/$repo/pulls/$1/ccr/ready_for_review" --silent
    remind "$1"
}

merge() {
    [ $# -eq 1 ] || usage
    local number=$1 commit problem gate
    IFS=$'\t' read -r commit problem < <(gh api "repos/$repo/pulls/$number" --jq '[
        .head.sha,
        (if .state != "open" then "is \(if .merged then "merged" else "closed" end)"
         elif .base.ref != "'"$base"'" then "targets \(.base.ref)"
         elif .head.repo.full_name != "'"$repo"'" then "comes from a fork"
         elif .draft then "is a draft"
         elif any(.labels[]; .name == "blocked") then "is blocked"
         elif .mergeable == false then "has conflicts"
         else "" end)] | @tsv')
    [ -z "$problem" ] || die "#$number $problem."
    gate=$(gate "$commit")
    [ "$gate" = green ] || die "The gate of #$number is $gate on ${commit:0:7}."
    gh api -X PUT "repos/$repo/pulls/$number/merge" -f merge_method=rebase -f sha="$commit" --jq .message
}

usage() {
    sed -n '4,9s/^# *//p' "$0" >&2
    exit 2
}

case ${1:-} in
    list | macos | images | open | ready | merge) "$@" ;;
    *) usage ;;
esac
