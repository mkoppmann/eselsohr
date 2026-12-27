#!/usr/bin/env bash
# Open and merge pull requests for the default branch.
#
#   list                                  show the open pull requests, their gate, and failed nightly runs
#   macos                                 update this branch on GitHub and test it on macOS, or show the result
#   images DIRECTORY                      push this branch and the PNG files for its description, and print their addresses
#   open [--draft] TITLE FILE [LABEL...]  push this branch and open its pull request, or update it
#   ready NUMBER                          end the draft state of a pull request
#   block NUMBER                          keep a pull request from being merged
#   merge NUMBER                          rebase-merge a pull request whose gate is green
#
# FILE contains the description. AGENTS.md limits its length and that of the commit messages.
# open also refuses a commit whose formatting, lints, or specs fail in scripts/check.sh.
# After open and ready, GitHub merges the pull request once its gate is green, unless it is a draft or blocked.
# GitHub neither waits for the workflows advisories, nix, and release nor knows the label blocked, so call merge if a pull request starts one of them,
# and block instead of setting the label.
# Pull requests from forks are left alone.
set -euo pipefail

repo=mkoppmann/eselsohr
base=main
limit=3
# These workflows start only for some pull requests, and gate doesn’t include them.
optional="advisories nix release"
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
# A pull request also waits for the optional workflows that it started.
gate() { # COMMIT
    local gate workflow
    gate=$(gh api "repos/$repo/commits/$1/check-runs?per_page=100" --jq '
        [.check_runs[] | select(.app.slug == "github-actions")]
        | length as $checks
        | map(select(.name == "gate")) | max_by(.started_at)
        | if $checks == 0 then "missing"
          elif .status != "completed" then "running"
          elif .conclusion == "success" then "green"
          else "red" end')
    for workflow in $optional; do
        [ "$gate" = green ] || break
        gate=$(runs "$workflow" "$1" '
            map(select(.event != "workflow_dispatch")) | max_by(.created_at) // empty
            | if .conclusion == "success" then "green"
              elif .status != "completed" then "running"
              else "red" end') || gate=unknown
        gate=${gate:-green}
    done
    echo "$gate"
}

# Apply FILTER to the runs of a workflow for a commit.
# If GitHub filters by the commit, it can miss a run that started minutes ago, and otherwise it only shows the last hundred.
runs() { # WORKFLOW COMMIT FILTER
    local query run
    for query in per_page=100 "head_sha=$2"; do
        run=$(gh api "repos/$repo/actions/workflows/$1.yml/runs?$query" --jq '
            [.workflow_runs[] | select(.head_sha == "'"$2"'")] | '"$3") || return 1
        [ -z "$run" ] || break
    done
    echo "$run"
}

# Print the last run on the default branch of each workflow outside of gate if it failed or hit its time limit.
# GitHub calls such a run cancelled, like one that a newer run replaces, but only a replaced run ends after the newer one was created.
# A pull request from a fork can also come from a branch with this name.
nightly() {
    local workflow
    for workflow in advisories macos nix; do
        gh api "repos/$repo/actions/workflows/$workflow.yml/runs?branch=$base&per_page=20" --jq '
            [.workflow_runs[] | select(.event != "pull_request")] as $runs
            | [range($runs | length) as $i | $runs[$i]
               | select(.status == "completed")
               | select(.conclusion != "cancelled" or $i == 0 or $runs[$i - 1].created_at > .updated_at)][0] // empty
            | select(.conclusion != "success")
            | (if .conclusion == "cancelled" then "out of time or stopped by hand" else .conclusion end) as $result
            | "\(.name) on '"$base"': \($result), \(.html_url)"'
    done
}

list() {
    local open number commit state title gate notes
    nightly
    open=$(pulls)
    [ -n "$open" ] || return 0
    while IFS=$'\t' read -r number commit _ state title; do
        gate=$(gate "$commit")
        notes=$(gh api "repos/$repo/pulls/$number" --jq '
            (if .auto_merge then ", merges automatically" else "" end)
            + (if .mergeable == false then ", in conflict" else "" end)')
        echo "#$number: $state, gate $gate$notes: $title"
    done <<<"$open"
}

# Print this branch if it may be pushed.
topic_branch() {
    local branch
    [ -z "$(git status --porcelain)" ] || die "Commit or remove the remaining changes first."
    branch=$(git symbolic-ref --short HEAD)
    [ "$branch" != "$base" ] || die "$branch is not the branch of a pull request."
    echo "$branch"
}

# GitHub deletes merged branches, and --force-with-lease fails on the leftover reference.
# Fetching instead would accept commits that someone else pushed to this branch.
# Nothing new may be merged before open or ready has looked at it.
push() { # BRANCH or COMMIT:REF
    local numbers number
    numbers=$(gh api "repos/$repo/pulls?state=open&head=${repo%/*}:${1#*:refs/heads/}" --jq '.[].number')
    for number in $numbers; do
        stop_merge "$number"
    done
    git remote prune origin >/dev/null
    git push --quiet --force-with-lease --set-upstream origin "$1"
}

macos() {
    [ $# -eq 0 ] || usage
    local branch run pushed
    branch=$(topic_branch)
    run=$(runs macos "$(git rev-parse HEAD)" '.[0] // empty | "\(.conclusion // .status): \(.html_url)"')
    if [ -n "$run" ]; then
        echo "$run"
        return
    fi
    pushed=$(git ls-remote origin "refs/heads/$branch")
    [ -n "$pushed" ] ||
        die "$branch isn’t on GitHub yet, where only the author can delete a branch. If your pull request will use it, call git push -u origin $branch first."
    push "$branch"
    gh api "repos/$repo/actions/workflows/macos.yml/dispatches" -f ref="$branch" --silent
    echo "The run takes about three minutes, or up to 15 after a change of the pins. Schedule a check that calls this command again."
}

# The images belong to a commit that the branch contains only for a moment, so that the default branch never contains them.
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

# Print a description without the footer “Generated by Claude Code”.
# In the cloud sessions, it gets added on the way, unless the file already ends with it.
without_footer() { # TEXT
    local text=$1 footer='[[:space:]]+---[[:space:]]+_Generated by \[Claude Code\]\([^)]*\)_[[:space:]]*$'
    [[ ! $text =~ $footer ]] || text=${text%"${BASH_REMATCH[0]}"}
    printf '%s\n' "$text"
}

# Print the last commit of a pull request, and what keeps it from being merged besides its checks.
inspect() { # NUMBER
    gh api "repos/$repo/pulls/$1" --jq '[
        .head.sha,
        (if .state != "open" then "is \(if .merged then "merged" else "closed" end)"
         elif .base.ref != "'"$base"'" then "targets \(.base.ref)"
         elif .head.repo.full_name != "'"$repo"'" then "comes from a fork"
         elif .draft then "is a draft"
         elif any(.labels[]; .name == "blocked") then "is blocked"
         elif .mergeable == false then "has conflicts"
         else "" end)] | @tsv'
}

# Tell whether a commit changes a path that starts an optional workflow. An error counts as yes.
starts_optional() { # COMMIT
    local workflow
    git fetch --quiet origin "+$base:refs/remotes/origin/$base" "$1" || return 0
    for workflow in $optional; do
        git show "origin/$base:.github/workflows/$workflow.yml" |
            awk '/^  [a-z]/ { inside = /pull_request:/ } inside && /^      - / { print ":(glob)" $2 }' |
            xargs git diff --quiet "origin/$base...$1" -- || return 0
    done
    return 1
}

# GitHub offers automatic merges and the end of a draft only through GraphQL, which cloud sessions replace with the paths below ccr.
stop_merge() { # NUMBER
    if [ "$(gh api "repos/$repo/pulls/$1" --jq '.auto_merge != null')" = true ]; then
        gh api -X DELETE "repos/$repo/pulls/$1/ccr/auto_merge" --silent
    fi
}

start_merge() { # NUMBER [COMMIT]
    local commit problem
    IFS=$'\t' read -r commit problem < <(inspect "$1")
    if [ -n "$problem" ]; then
        echo "Nobody merges #$1, because it $problem."
        return
    fi
    if ! starts_optional "${2:-$commit}"; then
        gh api -X PUT "repos/$repo/pulls/$1/ccr/auto_merge" -f merge_method=rebase --silent ||
            echo "GitHub doesn’t merge #$1 automatically." >&2
    fi
    echo "Schedule a check in five minutes, which merges #$1 if GitHub hasn’t:"
    echo "scripts/pull-request.sh merge $1"
}

open() {
    local draft=false
    if [ "${1:-}" = --draft ]; then
        draft=true
        shift
    fi
    [ $# -ge 2 ] || usage
    local title=$1 description=$2 branch checks open existing="" active=0 number commit head state stored
    shift 2
    local labels=("$@")
    [ -s "$description" ] || die "$description is missing or empty."
    branch=$(topic_branch)
    check_lengths "$description"
    checks=$({ scripts/check.sh quality && scripts/check.sh specs; } 2>&1) || die "$checks"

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
        diff --ignore-blank-lines <(without_footer "$(<"$description")") <(without_footer "$stored") ||
            echo "GitHub stored another description. Shorten a changed link, for example to 12 characters of its commit, and call this command again." >&2
    else
        echo "The stored description could not be compared with $description." >&2
    fi
    if [ ${#labels[@]} -gt 0 ]; then
        gh api "repos/$repo/issues/$number/labels" "${labels[@]/#/-flabels[]=}" --silent
    fi
    gh api "repos/$repo/issues/$number/assignees" -f 'assignees[]=mkoppmann' --silent
    # The answers of GitHub may not know the pushed commit yet.
    [ "$draft" = true ] || start_merge "$number" "$(git rev-parse HEAD)"
}

ready() {
    [ $# -eq 1 ] || usage
    gh api -X POST "repos/$repo/pulls/$1/ccr/ready_for_review" --silent
    start_merge "$1"
}

block() {
    [ $# -eq 1 ] || usage
    gh api "repos/$repo/issues/$1/labels" -f 'labels[]=blocked' --silent
    stop_merge "$1"
}

merge() {
    [ $# -eq 1 ] || usage
    local number=$1 commit problem gate
    IFS=$'\t' read -r commit problem < <(inspect "$number")
    [ -z "$problem" ] || die "#$number $problem."
    gate=$(gate "$commit")
    [ "$gate" = green ] || die "The gate of #$number is $gate on ${commit:0:7}."
    gh api -X PUT "repos/$repo/pulls/$number/merge" -f merge_method=rebase -f sha="$commit" --jq .message
}

usage() {
    sed -n 's/^#   //p' scripts/pull-request.sh >&2
    exit 2
}

case ${1:-} in
    list | macos | images | open | ready | block | merge) "$@" ;;
    *) usage ;;
esac
