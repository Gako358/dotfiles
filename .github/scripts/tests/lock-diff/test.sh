#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

SCRIPTS="$(cd "$(dirname "$0")/../.." && pwd)"
HERE="$(cd "$(dirname "$0")" && pwd)"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

export NOW=1700000000
export TODAY=2023-11-14
export RUN_URL=https://example.invalid/run/1
export GIT_AUTHOR_DATE="2023-11-14T00:00:00Z"
export GIT_COMMITTER_DATE="2023-11-14T00:00:00Z"

check() {
    local desc="$1" expected="$2" actual="$3"
    if ! diff -u "$expected" "$actual" >"$tmp/diff.out"; then
        echo "FAIL: $desc" >&2
        cat "$tmp/diff.out" >&2
        exit 1
    fi
    echo "ok: $desc"
}

bash "$SCRIPTS/lock-diff.sh" "$HERE/old.lock" "$HERE/new.lock" >"$tmp/tsv.actual"
check "default TSV" "$HERE/expected.tsv" "$tmp/tsv.actual"

bash "$SCRIPTS/lock-diff.sh" --all "$HERE/old.lock" "$HERE/new.lock" >"$tmp/all.actual"
check "--all TSV" "$HERE/expected-all.tsv" "$tmp/all.actual"

bash "$SCRIPTS/lock-diff.sh" --markdown "$HERE/old.lock" "$HERE/new.lock" >"$tmp/md.actual"
check "--markdown" "$HERE/expected.md" "$tmp/md.actual"

echo "No flake input changes." >"$tmp/nochange.expected"
bash "$SCRIPTS/lock-diff.sh" --markdown "$HERE/old.lock" "$HERE/old.lock" >"$tmp/nochange.actual"
check "--markdown no changes" "$tmp/nochange.expected" "$tmp/nochange.actual"

rc=0
bash "$SCRIPTS/lock-diff.sh" >/dev/null 2>&1 || rc=$?
if [ "$rc" -ne 2 ]; then
    echo "FAIL: usage error exit code expected 2, got $rc" >&2
    exit 1
fi
echo "ok: usage error exits 2"

mal_name='evil|na`me'
jq -n --arg n "$mal_name" '{
    nodes: {
        root: {inputs: {nixpkgs: "nixpkgs"}},
        nixpkgs: {
            locked: {lastModified: 1700000000, owner: "nixos", repo: "nixpkgs", rev: "1111111aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", type: "github"},
            original: {owner: "nixos", repo: "nixpkgs", type: "github"}
        }
    },
    root: "root",
    version: 7
}' >"$tmp/mal-old.lock"
mal_name2=$'evil\nname'
jq -n --arg n "$mal_name" --arg n2 "$mal_name2" '{
    nodes: {
        root: {inputs: {nixpkgs: "nixpkgs", ($n): ($n), ($n2): ($n2)}},
        nixpkgs: {
            locked: {lastModified: 1700000000, owner: "nixos", repo: "nixpkgs", rev: "1111111aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", type: "github"},
            original: {owner: "nixos", repo: "nixpkgs", type: "github"}
        },
        ($n): {
            locked: {lastModified: 1702000000, owner: "acme", repo: "widget", rev: "6666666ffffffffffffffffffffffffffffffff", type: "github"},
            original: {owner: "acme", repo: "widget", type: "github"}
        },
        ($n2): {
            locked: {lastModified: 1703000000, owner: "acme", repo: "gadget", rev: "7777777aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", type: "github"},
            original: {owner: "acme", repo: "gadget", type: "github"}
        }
    },
    root: "root",
    version: 7
}' >"$tmp/mal-new.lock"

bash "$SCRIPTS/lock-diff.sh" --markdown "$tmp/mal-old.lock" "$tmp/mal-new.lock" >"$tmp/mal.actual"
mal_lines=$(wc -l <"$tmp/mal.actual" | tr -d ' ')
if [ "$mal_lines" -ne 4 ]; then
    echo "FAIL: malicious input name produced $mal_lines lines, expected 4 (no row splitting)" >&2
    cat "$tmp/mal.actual" >&2
    exit 1
fi
BT='`'
if ! grep -qF "| evil\\|na'me | added |  | ${BT}6666666${BT} (2023-12-08) | - |" "$tmp/mal.actual"; then
    echo "FAIL: pipe/backtick input name not escaped into a single valid table row" >&2
    cat "$tmp/mal.actual" >&2
    exit 1
fi
if ! grep -qF "| evil\\nname | added |  | ${BT}7777777${BT} (2023-12-19) | - |" "$tmp/mal.actual"; then
    echo "FAIL: embedded-newline input name did not stay on a single table row" >&2
    cat "$tmp/mal.actual" >&2
    exit 1
fi
echo "ok: markdown rows are escaped for pipe/backtick/newline input names"

echo "lock-diff tests passed"
