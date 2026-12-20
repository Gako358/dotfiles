#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

usage() {
    echo "usage: sticky-comment.sh PR_NUMBER BODY_FILE" >&2
    exit 2
}

[ $# -eq 2 ] || usage
pr_number="$1"
orig_body_file="$2"
[ -r "$orig_body_file" ] || usage
[ -n "${GITHUB_REPOSITORY:-}" ] || usage
[ -n "${GH_TOKEN:-}" ] || usage

GH="${GH:-gh}"
MARKER="${MARKER:-<!-- dotfiles-ci:risk-report -->}"
export GH_TOKEN

work_dir="$(mktemp -d)"
trap 'rm -rf "$work_dir"' EXIT

first_line="$(head -n1 "$orig_body_file")"
if [ "$first_line" != "$MARKER" ]; then
    {
        printf '%s\n' "$MARKER"
        cat "$orig_body_file"
    } >"$work_dir/body"
    body_file="$work_dir/body"
else
    body_file="$orig_body_file"
fi

if ! comment_id="$("$GH" api --paginate "repos/$GITHUB_REPOSITORY/issues/$pr_number/comments" | jq -r --arg m "$MARKER" '.[] | select(.user.login == "github-actions[bot]" and (.body | startswith($m))) | .id' | head -n1)"; then
    echo "::error::sticky-comment: failed to list comments on PR $pr_number" >&2
    exit 1
fi

if [ -n "$comment_id" ]; then
    if ! "$GH" api --method PATCH "repos/$GITHUB_REPOSITORY/issues/comments/$comment_id" -F "body=@$body_file"; then
        echo "::error::sticky-comment: failed to update comment $comment_id" >&2
        exit 1
    fi
else
    if ! "$GH" api --method POST "repos/$GITHUB_REPOSITORY/issues/$pr_number/comments" -F "body=@$body_file"; then
        echo "::error::sticky-comment: failed to create comment on PR $pr_number" >&2
        exit 1
    fi
fi
