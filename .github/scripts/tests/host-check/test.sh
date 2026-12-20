#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

SCRIPTS="$(cd "$(dirname "$0")/../.." && pwd)"
FIXTURES="$SCRIPTS/tests/host-check/fixtures"
HOST_CHECK="$SCRIPTS/host-check.sh"

TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

mkdir -p "$TMP/bin"
cp "$SCRIPTS/tests/host-check/stub-nix.sh" "$TMP/bin/nix"
cp "$SCRIPTS/tests/host-check/stub-nvd.sh" "$TMP/bin/stub-nvd"
chmod +x "$TMP/bin/nix" "$TMP/bin/stub-nvd"

STUB_NIX="$TMP/bin/nix"
STUB_NVD="$TMP/bin/stub-nvd"

fail() {
    echo "FAIL: $1" >&2
    exit 1
}

assert_exit() {
    local expected="$1" actual="$2" label="$3"
    [ "$actual" -eq "$expected" ] || fail "$label: expected exit $expected, got $actual"
}

assert_file_eq() {
    local expected_file="$1" actual_file="$2" label="$3"
    diff -u "$expected_file" "$actual_file" || fail "$label: $actual_file does not match $expected_file"
}

assert_json_eq() {
    local expected_file="$1" actual_file="$2" label="$3"
    diff -u <(jq -S . "$expected_file") <(jq -S . "$actual_file") \
        || fail "$label: $actual_file (json) does not match $expected_file"
}

assert_json_field() {
    local file="$1" field="$2" expected="$3" label="$4"
    local actual
    actual="$(jq -r ".$field" "$file")"
    [ "$actual" = "$expected" ] || fail "$label: field $field expected '$expected' got '$actual'"
}

assert_exists() {
    [ -e "$1" ] || fail "$2: expected $1 to exist"
}

assert_not_exists() {
    [ ! -e "$1" ] || fail "$2: expected $1 to not exist"
}

run_host_check() {
    STATUS=0
    NIX="$STUB_NIX" NVD="$STUB_NVD" FIXTURE_DIR="$FIXTURES" bash "$HOST_CHECK" "$@" || STATUS=$?
}

test_build_ok() {
    local label="build-ok"
    local out="$TMP/$label/out" work="$TMP/$label/work"
    mkdir -p "$out" "$work"
    WORK_DIR="$work" run_host_check \
        --mode build --host testhost \
        --base-ref "github:acme/repo/deadbeef" --head-ref "." --out "$out"
    assert_exit 0 "$STATUS" "$label"
    assert_json_eq "$FIXTURES/expected-meta-build-ok.json" "$out/meta.json" "$label meta"
    assert_file_eq "$FIXTURES/expected-packages-build-ok.tsv" "$out/packages.tsv" "$label packages"
    assert_json_eq "$FIXTURES/facts-head.json" "$out/facts-head.json" "$label facts-head"
    assert_json_eq "$FIXTURES/facts-base.json" "$out/facts-base.json" "$label facts-base"
    assert_file_eq "$FIXTURES/expected-warnings-head.txt" "$out/warnings-head.txt" "$label warnings-head"
    assert_file_eq "$FIXTURES/expected-warnings-base.txt" "$out/warnings-base.txt" "$label warnings-base"
    assert_not_exists "$out/head-error.txt" "$label head-error absent"
    assert_not_exists "$out/base-error.txt" "$label base-error absent"
    echo "PASS: $label"
}

test_base_eval_fail() {
    local label="base-eval-fail"
    local out="$TMP/$label/out" work="$TMP/$label/work"
    mkdir -p "$out" "$work"
    WORK_DIR="$work" STUB_FAIL="base-eval" run_host_check \
        --mode build --host testhost \
        --base-ref "github:acme/repo/deadbeef" --head-ref "." --out "$out"
    assert_exit 0 "$STATUS" "$label"
    assert_json_field "$out/meta.json" base failed "$label"
    assert_json_field "$out/meta.json" head ok "$label"
    assert_not_exists "$out/nvd.txt" "$label nvd absent"
    assert_exists "$out/base-error.txt" "$label base-error present"
    echo "PASS: $label"
}

test_head_build_fail() {
    local label="head-build-fail"
    local out="$TMP/$label/out" work="$TMP/$label/work"
    mkdir -p "$out" "$work"
    WORK_DIR="$work" STUB_FAIL="head-build" run_host_check \
        --mode build --host testhost \
        --base-ref "github:acme/repo/deadbeef" --head-ref "." --out "$out"
    assert_exit 1 "$STATUS" "$label"
    assert_json_field "$out/meta.json" head failed "$label"
    assert_exists "$out/head-error.txt" "$label head-error present"
    assert_not_exists "$out/nvd.txt" "$label nvd absent"
    echo "PASS: $label"
}

test_eval_mode() {
    local label="eval-mode"
    local out="$TMP/$label/out" work="$TMP/$label/work"
    local call_log="$TMP/$label/calls.log"
    mkdir -p "$out" "$work"
    WORK_DIR="$work" CALL_LOG="$call_log" run_host_check \
        --mode eval --host testhost \
        --base-ref "github:acme/repo/deadbeef" --head-ref "." --out "$out"
    assert_exit 0 "$STATUS" "$label"
    assert_file_eq "$FIXTURES/expected-warnings-head.txt" "$out/warnings-head.txt" "$label warnings-head"
    assert_not_exists "$out/nvd.txt" "$label nvd absent"
    assert_not_exists "$out/packages.tsv" "$label packages absent"
    if [ -e "$call_log" ] && grep -qE '^(build|path-info) ' "$call_log"; then
        fail "$label: unexpected build/path-info calls in eval mode"
    fi
    echo "PASS: $label"
}

test_facts_fail() {
    local label="facts-fail"
    local out="$TMP/$label/out" work="$TMP/$label/work"
    mkdir -p "$out" "$work"
    WORK_DIR="$work" STUB_FAIL="facts" run_host_check \
        --mode eval --host testhost \
        --base-ref "github:acme/repo/deadbeef" --head-ref "." --out "$out"
    assert_exit 0 "$STATUS" "$label"
    [ "$(cat "$out/facts-head.json")" = "{}" ] || fail "$label: facts-head.json not {}"
    [ "$(cat "$out/facts-base.json")" = "{}" ] || fail "$label: facts-base.json not {}"
    echo "PASS: $label"
}

test_missing_drv_fallback() {
    local label="missing-drv-fallback"
    local out="$TMP/$label/out" work="$TMP/$label/work"
    local call_log="$TMP/$label/calls.log"
    mkdir -p "$out" "$work"
    WORK_DIR="$work" CALL_LOG="$call_log" DRV_HEAD_OVERRIDE="$FIXTURES/missing.drv" run_host_check \
        --mode build --host testhost \
        --base-ref "github:acme/repo/deadbeef" --head-ref "." --out "$out"
    assert_exit 0 "$STATUS" "$label"
    assert_json_field "$out/meta.json" head ok "$label"

    local head_build_line
    head_build_line="$(grep 'result-head' "$call_log" || true)"
    [ -n "$head_build_line" ] || fail "$label: no build call recorded for head"
    case "$head_build_line" in
        *"missing.drv^*"*) fail "$label: fallback build should not use the missing drv" ;;
    esac
    case "$head_build_line" in
        *"nixosConfigurations.testhost.config.system.build.toplevel"*) ;;
        *) fail "$label: fallback build target not used: $head_build_line" ;;
    esac
    echo "PASS: $label"
}

assert_contains() {
    grep -qF -- "$2" "$1" || fail "$3: expected '$2' in $1"
}

test_token_redaction() {
    local label="token-redaction"
    local tokens=("ghp_FAKEFAKEFAKE1234" "github_pat_11FAKEFAKE0123456789_abcdefXYZ")
    local case_name fail_mode expected_exit out work log token
    for case_name in base-eval:0 head-build:1 none:0; do
        fail_mode="${case_name%:*}"
        expected_exit="${case_name#*:}"
        out="$TMP/$label/$fail_mode/out"
        work="$TMP/$label/$fail_mode/work"
        log="$TMP/$label/$fail_mode/log.txt"
        mkdir -p "$out" "$work"
        WORK_DIR="$work" STUB_SECRET=1 STUB_FAIL="$fail_mode" run_host_check \
            --mode build --host testhost \
            --base-ref "github:acme/repo/deadbeef" --head-ref "." --out "$out" >"$log" 2>&1
        assert_exit "$expected_exit" "$STATUS" "$label $fail_mode"
        assert_contains "$log" "ghp_FAKEFAKEFAKE1234" "$label $fail_mode stub emitted token"
        for token in "${tokens[@]}"; do
            if grep -rqF -- "$token" "$out"; then
                fail "$label $fail_mode: token $token leaked into $(grep -rlF -- "$token" "$out" | tr '\n' ' ')"
            fi
        done
        assert_contains "$out/warnings-head.txt" "[REDACTED]" "$label $fail_mode warnings-head"
        assert_contains "$out/warnings-base.txt" "[REDACTED]" "$label $fail_mode warnings-base"
    done
    assert_contains "$TMP/$label/base-eval/log.txt" "github_pat_11FAKEFAKE0123456789_abcdefXYZ" "$label base-eval stub emitted pat"
    assert_contains "$TMP/$label/base-eval/out/base-error.txt" "stub-nix: auth [REDACTED] [REDACTED]" "$label base-error"
    assert_contains "$TMP/$label/head-build/out/head-error.txt" "stub-nix: auth [REDACTED] [REDACTED]" "$label head-error"
    assert_contains "$TMP/$label/none/out/nvd.txt" "fetched with [REDACTED]" "$label nvd"
    echo "PASS: $label"
}

test_usage_error() {
    local label="usage-error"
    local out="$TMP/$label/out"
    mkdir -p "$out"
    local status=0
    bash "$HOST_CHECK" --mode build --host testhost --out "$out" || status=$?
    assert_exit 2 "$status" "$label"
    echo "PASS: $label"
}

test_build_ok
test_base_eval_fail
test_head_build_fail
test_eval_mode
test_facts_fail
test_missing_drv_fallback
test_token_redaction
test_usage_error

echo "All host-check tests passed."
