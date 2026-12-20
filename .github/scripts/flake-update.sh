#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

NIX="${NIX:-nix}"
GH="${GH:-gh}"
GIT="${GIT:-git}"
LOCK_DIFF="${LOCK_DIFF:-$(cd "$(dirname "$0")" && pwd)/lock-diff.sh}"

MODE="${MODE:-schedule}"
case "$MODE" in
    schedule | refresh) ;;
    *)
        echo "::error::MODE must be 'schedule' or 'refresh', got '$MODE'" >&2
        exit 2
        ;;
esac

BRANCH="${BRANCH:-bot/flake-update}"
BASE="${BASE:-main}"
EXCLUDE_INPUTS="${EXCLUDE_INPUTS:-mugge}"
ASSIGNEE="${ASSIGNEE:-Gako358}"
LABELS="${LABELS:-bot,dependencies}"
RUN_URL="${RUN_URL:-}"
TODAY="${TODAY:-$(date -u +%F)}"
DRY_RUN="${DRY_RUN:-0}"
TRIGGER_SHA="${TRIGGER_SHA:-}"

if [ -z "${GITHUB_REPOSITORY:-}" ]; then
    echo "::error::GITHUB_REPOSITORY is required" >&2
    exit 2
fi
if [ "$DRY_RUN" != "1" ] && [ -z "${GH_TOKEN:-}" ]; then
    echo "::error::GH_TOKEN is required unless DRY_RUN=1" >&2
    exit 2
fi

do_action() {
    local desc="$1"
    shift
    if [ "$DRY_RUN" = "1" ]; then
        echo "DRY_RUN: $desc"
    else
        "$@"
    fi
}

query_open_pr() {
    "$GH" pr list --repo "$GITHUB_REPOSITORY" --head "$BRANCH" --base "$BASE" \
        --state open --json number --jq '.[0].number // empty'
}

run_lock_diff() {
    bash "$LOCK_DIFF" "$@"
}

IFS=',' read -ra label_list <<< "$LABELS"
edit_label_args=()
create_label_args=()
for label in "${label_list[@]}"; do
    edit_label_args+=(--add-label "$label")
    create_label_args+=(--label "$label")
done

read -ra exclude_arr <<< "$EXCLUDE_INPUTS"

open_pr="$(query_open_pr)"
if [ "$MODE" = "refresh" ] && [ -z "$open_pr" ]; then
    echo "No open bot PR for $BRANCH; refresh mode has nothing to do."
    exit 0
fi

if ! "$GIT" fetch origin "$BASE" "$BRANCH" 2>/dev/null; then
    "$GIT" fetch origin "$BASE"
fi
remote_sha="$("$GIT" rev-parse -q --verify "origin/$BRANCH" 2>/dev/null || true)"

if [ -n "$remote_sha" ]; then
    bad_shas=""
    while IFS= read -r sha; do
        [ -z "$sha" ] && continue
        if ! "$GIT" log -1 --format=%B "$sha" | grep -qxF 'Automated-by: flake-updater'; then
            bad_shas="${bad_shas}${bad_shas:+, }${sha:0:7}"
        fi
    done < <("$GIT" rev-list --no-merges "origin/$BASE..origin/$BRANCH")

    if [ -n "$bad_shas" ]; then
        echo "::warning::$BRANCH contains commits not created by the updater: $bad_shas" >&2
        if [ -n "$open_pr" ]; then
            msg="Skipped automatic refresh: \`$BRANCH\` contains commits not created by the updater: $bad_shas. Remove them or close the PR to resume updates."
            do_action "pr comment $open_pr" "$GH" pr comment "$open_pr" --repo "$GITHUB_REPOSITORY" --body "$msg"
        fi
        exit 0
    fi
fi

"$GIT" checkout -B "$BRANCH" "origin/$BASE"

old_lock="$(mktemp)"
cp flake.lock "$old_lock"

inputs=()
while IFS= read -r name; do
    [ -z "$name" ] && continue
    skip=0
    for ex in "${exclude_arr[@]}"; do
        if [ "$name" = "$ex" ]; then
            skip=1
            break
        fi
    done
    [ "$skip" -eq 0 ] && inputs+=("$name")
done < <(jq -r '.nodes.root.inputs | keys[]' flake.lock)

if ! "$NIX" flake update "${inputs[@]}"; then
    echo "::error::nix flake update failed" >&2
    exit 1
fi

if "$GIT" diff --quiet -- flake.lock; then
    if [ -n "$open_pr" ]; then
        do_action "pr close $open_pr" "$GH" pr close "$open_pr" --repo "$GITHUB_REPOSITORY" \
            --comment "Superseded: main already contains these input updates."
    fi
    exit 0
fi

rows_file="$(mktemp)"
run_lock_diff "$old_lock" flake.lock > "$rows_file"

msg_file="$(mktemp)"
{
    echo "chore(deps): update flake inputs"
    echo
    while IFS=$'\x1f' read -r name _ _ _ _ old_rev new_rev _ _ _; do
        printf -- '- %s: %s -> %s\n' "$name" "${old_rev:0:7}" "${new_rev:0:7}"
    done < <(tr '\t' $'\x1f' <"$rows_file")
    echo
    echo "Automated-by: flake-updater"
} > "$msg_file"

"$GIT" add flake.lock
"$GIT" commit -q -F "$msg_file"

if [ "$MODE" = "refresh" ]; then
    open_pr="$(query_open_pr)"
    if [ -z "$open_pr" ]; then
        echo "Open PR for $BRANCH disappeared before push; exiting."
        exit 0
    fi
fi

if ! do_action "push $BRANCH" "$GIT" push --force-with-lease="refs/heads/$BRANCH:$remote_sha" origin "HEAD:refs/heads/$BRANCH"; then
    echo "::error::push to $BRANCH failed (force-with-lease rejected)" >&2
    exit 1
fi

title="chore(deps): update flake inputs ($TODAY)"
body_file="$(mktemp)"
{
    echo "Automated weekly flake input update ([run]($RUN_URL))."
    echo
    echo "## Updated inputs"
    run_lock_diff --markdown "$old_lock" flake.lock
    echo
    echo "## Not updated"
    for ex in "${exclude_arr[@]}"; do
        # shellcheck disable=SC2016
        printf -- '- `%s` (excluded)\n' "$ex"
    done
    echo
    echo "Builds, closure diffs and the risk report are posted by the PR check as a comment. Merge manually after review."
    echo
    # shellcheck disable=SC2016
    printf 'This PR is rebuilt from the latest `main` whenever `main` changes `flake.lock`. Non-merge commits pushed to this branch pause automation. Last refresh: `%s` (`%s`, trigger `%s`).\n' \
        "$TODAY" "$MODE" "${TRIGGER_SHA:0:7}"
} > "$body_file"

if [ -n "$open_pr" ]; then
    do_action "pr edit $open_pr" "$GH" pr edit "$open_pr" --repo "$GITHUB_REPOSITORY" \
        --title "$title" --body-file "$body_file" "${edit_label_args[@]}"
elif [ "$MODE" = "schedule" ]; then
    do_action "pr create" "$GH" pr create --repo "$GITHUB_REPOSITORY" \
        --base "$BASE" --head "$BRANCH" --title "$title" --body-file "$body_file" \
        "${create_label_args[@]}" --assignee "$ASSIGNEE"
fi

if [ -n "${GITHUB_STEP_SUMMARY:-}" ]; then
    cat "$body_file" >> "$GITHUB_STEP_SUMMARY"
fi

exit 0
