#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

SCRIPTS="$(cd "$(dirname "$0")/../.." && pwd)"
HERE="$(cd "$(dirname "$0")" && pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

mkdir -p "$tmp/bin" "$tmp/home"
cp "$HERE/stub-gh.sh" "$tmp/bin/gh"
chmod +x "$tmp/bin/gh"
export PATH="$tmp/bin:$PATH"
export HOME="$tmp/home"

export NOW=1700000000
export TODAY=2023-11-14
export RUN_URL=https://example.invalid/run/1
export GIT_AUTHOR_DATE="2023-11-14T00:00:00Z"
export GIT_COMMITTER_DATE="2023-11-14T00:00:00Z"
export GITHUB_REPOSITORY="acme/demo"
export GH_TOKEN="test-token"
export STUB_GH_FIXTURES="$HERE"

check() {
    local desc="$1" expected="$2" actual="$3"
    if ! diff -u "$expected" "$actual" >"$tmp/diff.out"; then
        echo "FAIL: $desc" >&2
        cat "$tmp/diff.out" >&2
        exit 1
    fi
    echo "ok: $desc"
}

normalize() {
    sed 's/\(body=@\)[^ ]*/\1BODY_FILE/' "$1"
}

: >"$tmp/gh.log"
STUB_GH_LOG="$tmp/gh.log" bash "$SCRIPTS/sticky-comment.sh" 42 "$HERE/body-with-marker.txt"
normalize "$tmp/gh.log" >"$tmp/patch.actual"
check "patch on marker match (ignores other user's marker comment)" "$HERE/expected-patch.txt" "$tmp/patch.actual"

: >"$tmp/gh.log"
STUB_GH_LOG="$tmp/gh.log" MARKER="<!-- dotfiles-ci:other-marker -->" \
    bash "$SCRIPTS/sticky-comment.sh" 42 "$HERE/body-other-marker.txt"
normalize "$tmp/gh.log" >"$tmp/post.actual"
check "post on no match" "$HERE/expected-post.txt" "$tmp/post.actual"

: >"$tmp/gh.log"
STUB_GH_LOG="$tmp/gh.log" bash "$SCRIPTS/sticky-comment.sh" 42 "$HERE/body-without-marker.txt"
normalize "$tmp/gh.log" >"$tmp/prepend.actual"
check "patch argv when marker is prepended" "$HERE/expected-patch.txt" "$tmp/prepend.actual"
check "marker is prepended to the posted body" "$HERE/expected-prepend-body.txt" "$tmp/gh.log.body"

rc=0
bash "$SCRIPTS/sticky-comment.sh" >/dev/null 2>&1 || rc=$?
if [ "$rc" -ne 2 ]; then
    echo "FAIL: usage error exit code expected 2, got $rc" >&2
    exit 1
fi
echo "ok: usage error exits 2"

echo "sticky-comment tests passed"
