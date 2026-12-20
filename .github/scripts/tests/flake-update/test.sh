#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

SCRIPTS="$(cd "$(dirname "$0")/../.." && pwd)"
TESTDIR="$(cd "$(dirname "$0")" && pwd)"
SCRIPT="$SCRIPTS/flake-update.sh"
LOCK_DIFF_BIN="${TEST_LOCK_DIFF:-$SCRIPTS/lock-diff.sh}"

AUTHOR_NAME="Gako358"
AUTHOR_EMAIL="gako.footwork856@passinbox.com"
TITLE="chore(deps): update flake inputs (2026-01-15)"

TEST_TMP="$(mktemp -d)"
trap 'rm -rf "$TEST_TMP"' EXIT
mkdir -p "$TEST_TMP/home"
export HOME="$TEST_TMP/home" GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null

fail() {
    echo "FAIL: $1" >&2
    exit 1
}

assert_eq() {
    local expected="$1" actual="$2" msg="$3"
    if [ "$expected" != "$actual" ]; then
        echo "FAIL: $msg" >&2
        echo "  expected: [$expected]" >&2
        echo "  actual:   [$actual]" >&2
        exit 1
    fi
}

assert_contains() {
    local file="$1" pattern="$2" msg="$3"
    if ! grep -qF -- "$pattern" "$file"; then
        echo "FAIL: $msg (pattern not found: $pattern)" >&2
        echo "---- $file ----" >&2
        cat "$file" >&2
        exit 1
    fi
}

assert_not_contains() {
    local file="$1" pattern="$2" msg="$3"
    if grep -qF -- "$pattern" "$file"; then
        echo "FAIL: $msg (unexpected pattern found: $pattern)" >&2
        echo "---- $file ----" >&2
        cat "$file" >&2
        exit 1
    fi
}

assert_line() {
    local file="$1" line="$2" msg="$3"
    if ! grep -qxF -- "$line" "$file"; then
        echo "FAIL: $msg (line not found: $line)" >&2
        echo "---- $file ----" >&2
        cat "$file" >&2
        exit 1
    fi
}

assert_file_eq() {
    local expected="$1" actual="$2" msg="$3"
    if ! diff -u "$expected" "$actual" >&2; then
        echo "FAIL: $msg" >&2
        exit 1
    fi
}

gh_calls() {
    sed 's/--body-file [^ ]*/--body-file BODY/' "$1/gh-calls.log" > "$1/gh-calls.norm"
    echo "$1/gh-calls.norm"
}

expected_body() {
    sed "s/@MODE@/$1/" <<'EOF'
Automated weekly flake input update ([run](https://example.invalid/run/1)).

## Updated inputs
| Input | Change | From | To | Compare |
|---|---|---|---|---|
| nixpkgs | updated | `aaaaaaa` (2021-01-01) | `bbbbbbb` (2023-11-14) | https://github.com/nixos/nixpkgs/compare/aaaaaaaaaa1111111111111111111111111111...bbbbbbbbbb2222222222222222222222222222 |

## Not updated
- `mugge` (excluded)

Builds, closure diffs and the risk report are posted by the PR check as a comment. Merge manually after review.

This PR is rebuilt from the latest `main` whenever `main` changes `flake.lock`. Non-merge commits pushed to this branch pause automation. Last refresh: `2026-01-15` (`@MODE@`, trigger `deadbee`).
EOF
}

remote_branch_sha() {
    git ls-remote "$1" "refs/heads/$2" 2>/dev/null | cut -f1
}

new_sandbox() {
    local tmp
    tmp="$(mktemp -d)"
    mkdir -p "$tmp/bin"
    git init --bare -q -b main "$tmp/origin"
    git init -q -b main "$tmp/work"
    git -C "$tmp/work" config user.name "$AUTHOR_NAME"
    git -C "$tmp/work" config user.email "$AUTHOR_EMAIL"
    git -C "$tmp/work" remote add origin "$tmp/origin"
    cp "$TESTDIR/old.lock" "$tmp/work/flake.lock"
    (
        cd "$tmp/work"
        git add flake.lock
        GIT_AUTHOR_DATE="2026-01-01T00:00:00Z" GIT_COMMITTER_DATE="2026-01-01T00:00:00Z" \
            git commit -q -m "chore: initial flake.lock"
        git push -q origin main
    )
    cp "$TESTDIR/stub-nix.sh" "$tmp/bin/nix"
    chmod +x "$tmp/bin/nix"
    cp "$TESTDIR/stub-gh.sh" "$tmp/bin/gh"
    chmod +x "$tmp/bin/gh"
    : > "$tmp/nix-calls.log"
    : > "$tmp/gh-calls.log"
    echo "$tmp"
}

# seed a pre-existing bot/flake-update branch.
#   mode=trailer  -> adds one commit carrying the automation trailer
#   mode=human    -> adds one commit without the trailer
#   mode=human-substring -> adds one commit whose body only embeds the trailer text mid-line
#   mode=none     -> branch equals main, no extra commit
seed_bot_branch() {
    local tmp="$1" mode="$2"
    local seed
    seed="$(mktemp -d)"
    git clone -q "$tmp/origin" "$seed/clone"
    (
        cd "$seed/clone"
        git config user.name "$AUTHOR_NAME"
        git config user.email "$AUTHOR_EMAIL"
        git checkout -q -b bot/flake-update origin/main
        case "$mode" in
            trailer)
                echo "seed" > seed-marker.txt
                git add seed-marker.txt
                GIT_AUTHOR_DATE="2026-01-01T01:00:00Z" GIT_COMMITTER_DATE="2026-01-01T01:00:00Z" \
                    git commit -q -m "chore(deps): update flake inputs" \
                    -m "- nixpkgs: aaaaaaa -> bbbbbbb" -m "Automated-by: flake-updater"
                ;;
            human)
                echo "human" > human-marker.txt
                git add human-marker.txt
                GIT_AUTHOR_DATE="2026-01-01T01:00:00Z" GIT_COMMITTER_DATE="2026-01-01T01:00:00Z" \
                    git commit -q -m "fix: human tweak to the branch"
                ;;
            human-substring)
                echo "human" > human-marker.txt
                git add human-marker.txt
                GIT_AUTHOR_DATE="2026-01-01T01:00:00Z" GIT_COMMITTER_DATE="2026-01-01T01:00:00Z" \
                    git commit -q -m "fix: human tweak" -m "revert the Automated-by: flake-updater change"
                ;;
            none) ;;
        esac
        git push -q origin bot/flake-update
    )
    rm -rf "$seed"
}

# seed a bot/flake-update branch whose only commit ahead of main is a merge
# of an advanced main (no non-merge commit unique to the branch).
seed_merge_of_main_branch() {
    local tmp="$1"
    local seed
    seed="$(mktemp -d)"
    git clone -q "$tmp/origin" "$seed/clone"
    (
        cd "$seed/clone"
        git config user.name "$AUTHOR_NAME"
        git config user.email "$AUTHOR_EMAIL"
        git checkout -q -b bot/flake-update origin/main
        git push -q origin bot/flake-update

        git checkout -q main
        echo "advance" > main-marker.txt
        git add main-marker.txt
        GIT_AUTHOR_DATE="2026-01-01T01:00:00Z" GIT_COMMITTER_DATE="2026-01-01T01:00:00Z" \
            git commit -q -m "chore: advance main"
        git push -q origin main

        git checkout -q bot/flake-update
        GIT_AUTHOR_DATE="2026-01-01T02:00:00Z" GIT_COMMITTER_DATE="2026-01-01T02:00:00Z" \
            git merge -q --no-ff -m "Merge main into bot/flake-update" origin/main
        git push -q origin bot/flake-update
    )
    rm -rf "$seed"
}

run_script() {
    local tmp="$1"
    shift
    (
        cd "$tmp/work"
        env \
            GIT_AUTHOR_DATE="2026-01-02T00:00:00Z" \
            GIT_COMMITTER_DATE="2026-01-02T00:00:00Z" \
            PATH="$tmp/bin:$PATH" \
            LOCK_DIFF="$LOCK_DIFF_BIN" \
            GITHUB_REPOSITORY="example/dotfiles" \
            GH_TOKEN="dummy-token" \
            RUN_URL="https://example.invalid/run/1" \
            TODAY="2026-01-15" \
            TRIGGER_SHA="deadbeefcafefeedfacefeedfacefeedfacefeed" \
            STUB_NIX_LOG="$tmp/nix-calls.log" \
            STUB_NIX_NEW_LOCK="$TESTDIR/new.lock" \
            GH_CALL_LOG="$tmp/gh-calls.log" \
            "$@" \
            bash "$SCRIPT"
    ) > "$tmp/stdout" 2> "$tmp/stderr"
}

test_schedule_fresh_branch_pr_create() {
    local tmp exit_code
    tmp="$(new_sandbox)"
    exit_code=0
    run_script "$tmp" GH_TITLE_CAPTURE="$tmp/title" GH_BODY_CAPTURE="$tmp/body" || exit_code=$?
    assert_eq "0" "$exit_code" "schedule fresh branch should exit 0"
    assert_line "$(gh_calls "$tmp")" \
        "pr create --repo example/dotfiles --base main --head bot/flake-update --title $TITLE --body-file BODY --label bot --label dependencies --assignee Gako358" \
        "expected a pr create call with labels and assignee"
    assert_not_contains "$tmp/gh-calls.log" "pr edit" "fresh branch must not edit a PR"
    assert_eq "$TITLE" "$(cat "$tmp/title")" "PR title"
    expected_body schedule > "$tmp/expected-body"
    assert_file_eq "$tmp/expected-body" "$tmp/body" "PR body (schedule)"
    local sha
    sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
    [ -n "$sha" ] || fail "bot/flake-update was not pushed"
    assert_contains "$tmp/work/flake.lock" "bbbbbbbbbb2222222222222222222222222222" "pushed branch should carry the updated lock"
    git -C "$tmp/work" log -1 --format=%B > "$tmp/last-commit-msg"
    assert_contains "$tmp/last-commit-msg" "chore(deps): update flake inputs" "commit subject"
    assert_contains "$tmp/last-commit-msg" "- nixpkgs: aaaaaaa -> bbbbbbb" "commit body lock-diff line"
    assert_contains "$tmp/last-commit-msg" "Automated-by: flake-updater" "commit trailer"
    rm -rf "$tmp"
    echo "PASS: schedule fresh branch -> pr create"
}

test_schedule_existing_branch_force_push_edit() {
    local tmp exit_code before_sha after_sha
    tmp="$(new_sandbox)"
    seed_bot_branch "$tmp" trailer
    before_sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
    echo "42" > "$tmp/open-pr.txt"
    exit_code=0
    run_script "$tmp" GH_OPEN_PR_FILE="$tmp/open-pr.txt" || exit_code=$?
    assert_eq "0" "$exit_code" "schedule existing bot-only branch should exit 0"
    assert_line "$(gh_calls "$tmp")" \
        "pr edit 42 --repo example/dotfiles --title $TITLE --body-file BODY --add-label bot --add-label dependencies" \
        "expected pr edit 42 with labels"
    assert_not_contains "$tmp/gh-calls.log" "pr create" "existing branch must not create a new PR"
    after_sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
    [ "$before_sha" != "$after_sha" ] || fail "branch was not force-pushed with fresh content"
    rm -rf "$tmp"
    echo "PASS: schedule existing bot-only branch -> force push + pr edit"
}

test_branch_with_human_commit_skips() {
    local mode tmp exit_code before_sha after_sha
    for mode in human human-substring; do
        tmp="$(new_sandbox)"
        seed_bot_branch "$tmp" "$mode"
        before_sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
        echo "7" > "$tmp/open-pr.txt"
        exit_code=0
        run_script "$tmp" GH_OPEN_PR_FILE="$tmp/open-pr.txt" || exit_code=$?
        assert_eq "0" "$exit_code" "branch with human commit should exit 0 (skip, $mode)"
        assert_line "$(gh_calls "$tmp")" \
            "pr comment 7 --repo example/dotfiles --body Skipped automatic refresh: \`bot/flake-update\` contains commits not created by the updater: ${before_sha:0:7}. Remove them or close the PR to resume updates." \
            "expected the skip comment on PR 7 ($mode)"
        assert_not_contains "$tmp/gh-calls.log" "pr edit" "must not edit when guard trips ($mode)"
        assert_not_contains "$tmp/gh-calls.log" "pr create" "must not create when guard trips ($mode)"
        assert_not_contains "$tmp/gh-calls.log" "pr close" "must not close when guard trips ($mode)"
        after_sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
        assert_eq "$before_sha" "$after_sha" "branch must stay unchanged when guard trips ($mode)"
        [ -s "$tmp/nix-calls.log" ] && fail "nix flake update must not run when guard trips ($mode)"
        rm -rf "$tmp"
    done
    echo "PASS: branch with human commit (incl. trailer text mid-line) -> skip comment, branch unchanged"
}

test_branch_merge_of_main_proceeds() {
    local tmp exit_code
    tmp="$(new_sandbox)"
    seed_merge_of_main_branch "$tmp"
    echo "11" > "$tmp/open-pr.txt"
    exit_code=0
    run_script "$tmp" GH_OPEN_PR_FILE="$tmp/open-pr.txt" || exit_code=$?
    assert_eq "0" "$exit_code" "merge-of-main branch should proceed"
    assert_contains "$tmp/gh-calls.log" "pr edit 11" "expected pr edit 11 after proceeding"
    rm -rf "$tmp"
    echo "PASS: branch whose only extra commit is a merge of main -> proceeds"
}

test_no_diff_with_open_pr_closes() {
    local mode tmp exit_code
    for mode in schedule refresh; do
        tmp="$(new_sandbox)"
        if [ "$mode" = "refresh" ]; then
            seed_bot_branch "$tmp" trailer
        fi
        echo "9" > "$tmp/open-pr.txt"
        exit_code=0
        run_script "$tmp" MODE="$mode" GH_OPEN_PR_FILE="$tmp/open-pr.txt" \
            STUB_NIX_NEW_LOCK="$TESTDIR/old.lock" || exit_code=$?
        assert_eq "0" "$exit_code" "no-diff with open PR ($mode) should exit 0"
        assert_line "$(gh_calls "$tmp")" \
            "pr close 9 --repo example/dotfiles --comment Superseded: main already contains these input updates." \
            "expected pr close 9 with superseded comment ($mode)"
        assert_not_contains "$tmp/gh-calls.log" "pr edit" "no push/edit on no-diff ($mode)"
        assert_not_contains "$tmp/gh-calls.log" "pr create" "no push/create on no-diff ($mode)"
        rm -rf "$tmp"
    done
    echo "PASS: no diff with an open PR -> pr close, no push (both modes)"
}

test_no_diff_no_pr_exits_zero() {
    local tmp exit_code
    tmp="$(new_sandbox)"
    exit_code=0
    run_script "$tmp" STUB_NIX_NEW_LOCK="$TESTDIR/old.lock" || exit_code=$?
    assert_eq "0" "$exit_code" "no diff and no PR should exit 0"
    assert_not_contains "$tmp/gh-calls.log" "pr close" "nothing to close without a PR"
    assert_not_contains "$tmp/gh-calls.log" "pr edit" "nothing to edit without a PR"
    assert_not_contains "$tmp/gh-calls.log" "pr create" "nothing to create on no-diff"
    rm -rf "$tmp"
    echo "PASS: no diff and no PR -> exit 0"
}

test_lease_protection() {
    local tmp exit_code stale_sha wrapper
    tmp="$(new_sandbox)"
    seed_bot_branch "$tmp" trailer

    # Pre-fetch the branch into the work clone so a stale tracking ref exists,
    # then advance the real remote branch so the lease is out of date.
    git -C "$tmp/work" fetch -q origin bot/flake-update
    stale_sha="$(git -C "$tmp/work" rev-parse origin/bot/flake-update)"

    local seed
    seed="$(mktemp -d)"
    git clone -q "$tmp/origin" "$seed/clone"
    (
        cd "$seed/clone"
        git config user.name "$AUTHOR_NAME"
        git config user.email "$AUTHOR_EMAIL"
        git checkout -q bot/flake-update
        echo "concurrent" > concurrent-marker.txt
        git add concurrent-marker.txt
        GIT_AUTHOR_DATE="2026-01-01T03:00:00Z" GIT_COMMITTER_DATE="2026-01-01T03:00:00Z" \
            git commit -q -m "chore(deps): update flake inputs" \
            -m "- nixpkgs: aaaaaaa -> bbbbbbb" -m "Automated-by: flake-updater"
        git push -q origin bot/flake-update
    )
    rm -rf "$seed"
    [ "$(remote_branch_sha "$tmp/origin" bot/flake-update)" != "$stale_sha" ] \
        || fail "setup error: remote branch did not advance"

    wrapper="$tmp/bin/stale-fetch-git"
    {
        printf '#!%s\n' "$(command -v bash)"
        cat <<'EOF'
if [ "$1" = "fetch" ] && [ "$2" = "origin" ] && [ "$#" -ge 4 ]; then
    exit 1
fi
exec git "$@"
EOF
    } > "$wrapper"
    chmod +x "$wrapper"

    echo "9" > "$tmp/open-pr.txt"
    exit_code=0
    run_script "$tmp" GIT="$wrapper" GH_OPEN_PR_FILE="$tmp/open-pr.txt" || exit_code=$?
    assert_eq "1" "$exit_code" "stale lease push must fail with exit 1"
    assert_not_contains "$tmp/gh-calls.log" "pr edit" "lease failure must not reach pr edit"
    rm -rf "$tmp"
    echo "PASS: lease protection (remote moved before push) -> exit 1"
}

test_refresh_no_open_pr_exits_zero_no_writes() {
    local tmp exit_code
    tmp="$(new_sandbox)"
    exit_code=0
    run_script "$tmp" MODE=refresh || exit_code=$?
    assert_eq "0" "$exit_code" "refresh with no open PR should exit 0"
    assert_eq "1" "$(wc -l < "$tmp/gh-calls.log")" "refresh with no PR should only query once"
    assert_contains "$tmp/gh-calls.log" "pr list" "refresh must still query for an open PR"
    [ -s "$tmp/nix-calls.log" ] && fail "refresh with no open PR must not run nix flake update"
    [ -z "$(remote_branch_sha "$tmp/origin" "bot/flake-update")" ] || fail "refresh with no open PR must not create a branch"
    rm -rf "$tmp"
    echo "PASS: refresh with no open PR -> exit 0, no flake update, no writes"
}

test_refresh_with_open_pr_force_pushes_edits() {
    local tmp exit_code before_sha after_sha
    tmp="$(new_sandbox)"
    seed_bot_branch "$tmp" trailer
    before_sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
    echo "15" > "$tmp/open-pr.txt"
    exit_code=0
    run_script "$tmp" MODE=refresh GH_OPEN_PR_FILE="$tmp/open-pr.txt" \
        GH_TITLE_CAPTURE="$tmp/title" GH_BODY_CAPTURE="$tmp/body" || exit_code=$?
    assert_eq "0" "$exit_code" "refresh with open PR should exit 0"
    assert_line "$(gh_calls "$tmp")" \
        "pr edit 15 --repo example/dotfiles --title $TITLE --body-file BODY --add-label bot --add-label dependencies" \
        "refresh should edit the open PR with labels"
    assert_not_contains "$tmp/gh-calls.log" "pr create" "refresh must never create a PR"
    assert_eq "$TITLE" "$(cat "$tmp/title")" "PR title (refresh)"
    expected_body refresh > "$tmp/expected-body"
    assert_file_eq "$tmp/expected-body" "$tmp/body" "PR body (refresh)"
    after_sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
    [ "$before_sha" != "$after_sha" ] || fail "refresh must force-push a fresh branch"
    rm -rf "$tmp"
    echo "PASS: refresh with open PR -> force push, pr edit, never pr create"
}

test_refresh_pr_gone_before_push() {
    local tmp exit_code before_sha after_sha
    tmp="$(new_sandbox)"
    seed_bot_branch "$tmp" trailer
    before_sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
    echo "20" > "$tmp/open-pr.txt"
    exit_code=0
    run_script "$tmp" MODE=refresh GH_OPEN_PR_FILE="$tmp/open-pr.txt" GH_OPEN_PR_VANISH_AFTER_READ=1 || exit_code=$?
    assert_eq "0" "$exit_code" "refresh with PR gone before push should exit 0"
    assert_not_contains "$tmp/gh-calls.log" "pr edit" "must not edit once the PR is gone"
    assert_not_contains "$tmp/gh-calls.log" "pr create" "must not create once the PR is gone"
    after_sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
    assert_eq "$before_sha" "$after_sha" "must not push once the PR is gone"
    rm -rf "$tmp"
    echo "PASS: refresh, PR gone before push -> no push, exit 0"
}

test_mode_bogus_exits_two() {
    local tmp exit_code
    tmp="$(new_sandbox)"
    exit_code=0
    run_script "$tmp" MODE=bogus || exit_code=$?
    assert_eq "2" "$exit_code" "MODE=bogus must exit 2"
    rm -rf "$tmp"
    echo "PASS: MODE=bogus -> exit 2"
}

test_dry_run_no_push() {
    local tmp exit_code
    tmp="$(new_sandbox)"
    exit_code=0
    run_script "$tmp" DRY_RUN=1 GH_TOKEN="" || exit_code=$?
    assert_eq "0" "$exit_code" "DRY_RUN=1 should exit 0"
    [ -z "$(remote_branch_sha "$tmp/origin" "bot/flake-update")" ] || fail "DRY_RUN must never push"
    assert_contains "$tmp/stdout" "DRY_RUN: push" "DRY_RUN should log the push action"
    assert_contains "$tmp/stdout" "DRY_RUN: pr create" "DRY_RUN should log the pr create action"
    rm -rf "$tmp"
    echo "PASS: DRY_RUN=1 -> no push"
}

test_added_and_removed_inputs_commit_body() {
    local tmp exit_code
    tmp="$(new_sandbox)"
    jq '.nodes.root.inputs |= (del(.nixpkgs) + {"home-manager": "home-manager"})
        | del(.nodes.nixpkgs)
        | .nodes["home-manager"] = {
            locked: {
                lastModified: 1700000000,
                narHash: "sha256-home-manager-ddd",
                owner: "nix-community",
                repo: "home-manager",
                rev: "dddddddddd4444444444444444444444444444",
                type: "github"
            },
            original: {owner: "nix-community", repo: "home-manager", type: "github"}
        }' "$TESTDIR/new.lock" > "$tmp/added-removed.lock"
    exit_code=0
    run_script "$tmp" STUB_NIX_NEW_LOCK="$tmp/added-removed.lock" || exit_code=$?
    assert_eq "0" "$exit_code" "added/removed inputs should exit 0"
    git -C "$tmp/work" log -1 --format=%B > "$tmp/last-commit-msg"
    printf '%s\n' \
        "chore(deps): update flake inputs" \
        "" \
        "- home-manager:  -> ddddddd" \
        "- nixpkgs: aaaaaaa ->" \
        "" \
        "Automated-by: flake-updater" \
        "" > "$tmp/expected-commit-msg"
    assert_file_eq "$tmp/expected-commit-msg" "$tmp/last-commit-msg" "commit body for added/removed inputs"
    rm -rf "$tmp"
    echo "PASS: added and removed inputs -> aligned commit body lines"
}

test_lock_diff_failure_exits_before_commit() {
    local tmp exit_code before_sha after_sha wrapper
    tmp="$(new_sandbox)"
    wrapper="$tmp/bin/bad-lock-diff.sh"
    {
        printf '#!%s\n' "$(command -v bash)"
        cat <<'EOF'
echo "lock-diff: unparseable lock file" >&2
exit 1
EOF
    } > "$wrapper"
    chmod +x "$wrapper"
    before_sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
    exit_code=0
    run_script "$tmp" LOCK_DIFF="$wrapper" || exit_code=$?
    assert_eq "1" "$exit_code" "lock-diff failure must exit 1 before any commit or push"
    after_sha="$(remote_branch_sha "$tmp/origin" "bot/flake-update")"
    assert_eq "$before_sha" "$after_sha" "lock-diff failure must not push bot/flake-update"
    assert_not_contains "$tmp/gh-calls.log" "pr create" "lock-diff failure must not create a PR"
    assert_not_contains "$tmp/gh-calls.log" "pr edit" "lock-diff failure must not edit a PR"
    rm -rf "$tmp"
    echo "PASS: lock-diff.sh failure -> exit 1, no push, no PR create/edit"
}

test_schedule_fresh_branch_pr_create
test_schedule_existing_branch_force_push_edit
test_branch_with_human_commit_skips
test_branch_merge_of_main_proceeds
test_no_diff_with_open_pr_closes
test_no_diff_no_pr_exits_zero
test_lease_protection
test_refresh_no_open_pr_exits_zero_no_writes
test_refresh_with_open_pr_force_pushes_edits
test_refresh_pr_gone_before_push
test_mode_bogus_exits_two
test_dry_run_no_push
test_added_and_removed_inputs_commit_body
test_lock_diff_failure_exits_before_commit

echo "All flake-update.sh tests passed."
