#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

FIXTURES="$(cd "$(dirname "$0")" && pwd)"
SCRIPTS="$(cd "$(dirname "$0")/../.." && pwd)"

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

RESULTS_DIR="$FIXTURES/results"
BASE_LOCK="$FIXTURES/base.lock"
HEAD_LOCK="$FIXTURES/head.lock"
NEEDS_JSON="$FIXTURES/needs.json"
EXPECTED="$FIXTURES/expected.md"
export RESULTS_DIR BASE_LOCK HEAD_LOCK NEEDS_JSON
export BUILD_HOSTS='["terangreal","tuathaan"]'
export EVAL_HOSTS='["aanallein","rhuidean"]'
export BASE_SHA="abc1234abc1234abc1234abc1234abc1234abc1"
export HEAD_SHA="def5678def5678def5678def5678def5678def5"
export RUN_URL="https://github.com/Gako358/dotfiles/actions/runs/123456789"
export NOW=1800000000

OUT="$tmp/out.md"
export OUT
bash "$SCRIPTS/risk-report.sh"

if ! diff -u "$EXPECTED" "$OUT"; then
    printf 'risk-report test: golden output mismatch\n' >&2
    exit 1
fi

OUT_SMALL="$tmp/out-small.md"
MAX_BYTES=2900 OUT="$OUT_SMALL" bash "$SCRIPTS/risk-report.sh"
small_size=$(wc -c <"$OUT_SMALL" | tr -d ' ')
if [ "$small_size" -gt 2900 ]; then
    printf 'risk-report test: MAX_BYTES=2900 output is %s bytes, expected <= 2900\n' "$small_size" >&2
    exit 1
fi
if ! grep -q omitted "$OUT_SMALL"; then
    printf 'risk-report test: MAX_BYTES=3000 output does not mention "omitted"\n' >&2
    diff -u "$EXPECTED" "$OUT_SMALL" || true
    exit 1
fi

status=0
env -u RESULTS_DIR OUT="$tmp/out-missing.md" \
    bash "$SCRIPTS/risk-report.sh" >/dev/null 2>&1 || status=$?
if [ "$status" -ne 2 ]; then
    printf 'risk-report test: missing RESULTS_DIR should exit 2, got %s\n' "$status" >&2
    exit 1
fi

TMP2="$tmp/scenario2"
mkdir -p "$TMP2/results"
NOW2=1800000000

mkhost2() { mkdir -p "$TMP2/results/host-$1"; }

mkhost2 pkg-host
printf '{"host":"pkg-host","base":"ok","head":"ok","closureBase":10000000000,"closureHead":10600000000,"pathsBase":100,"pathsHead":105}' \
    >"$TMP2/results/host-pkg-host/meta.json"
: >"$TMP2/results/host-pkg-host/warnings-base.txt"
printf 'warning line\nweird ```\n' >"$TMP2/results/host-pkg-host/warnings-head.txt"
EVIL_NAME='evil|pkg`x'
{
    printf 'U\t\tglibc\t2.38\t2.39\n'
    printf 'C\t\tnix\t2.19.1\t2.19.1\n'
    printf 'U\t\tmesa\t23.0\t24.0\n'
    printf 'R\t\thyprland\t1.0\t\n'
    printf 'D\t\tcurl\t8.5.0\t8.4.0\n'
    printf 'U\t*\tfirefox\t120.0\t121.0\n'
    printf 'R\t*\t%s\t1.0\t\n' "$EVIL_NAME"
} >"$TMP2/results/host-pkg-host/packages.tsv"

mkhost2 sv-host
printf '{"host":"sv-host","base":"ok","head":"ok"}' >"$TMP2/results/host-sv-host/meta.json"
printf '{"stateVersion":"24.05"}' >"$TMP2/results/host-sv-host/facts-base.json"
printf '{"stateVersion":"24.11"}' >"$TMP2/results/host-sv-host/facts-head.json"

mkhost2 base-failed-1
printf '{"host":"base-failed-1","base":"failed","head":"ok"}' >"$TMP2/results/host-base-failed-1/meta.json"

mkhost2 base-failed-2
printf '{"host":"base-failed-2","base":"failed","head":"ok"}' >"$TMP2/results/host-base-failed-2/meta.json"
printf 'warn one\nwarn two\n' >"$TMP2/results/host-base-failed-2/warnings-head.txt"

mkhost2 eval-fallback-major
printf '{"host":"eval-fallback-major","base":"ok","head":"ok"}' >"$TMP2/results/host-eval-fallback-major/meta.json"
printf '{"kernel":"6.1.50","systemd":"255.2","nix":"2.19.1","mesa":"23.0.0","hyprland":"0.40.0"}' \
    >"$TMP2/results/host-eval-fallback-major/facts-base.json"
printf '{"kernel":"6.2.1\\nEVIL","systemd":"255.3","nix":"2.19.1","mesa":"24.0.0","hyprland":"0.40.0"}' \
    >"$TMP2/results/host-eval-fallback-major/facts-head.json"

for i in $(seq -w 1 40); do
    h="zzz-cap$i"
    mkhost2 "$h"
    printf '{"host":"%s","base":"ok","head":"ok"}' "$h" >"$TMP2/results/host-$h/meta.json"
    printf 'U\t*\tfiller-pkg-%s\t1.0\t2.0\n' "$i" >"$TMP2/results/host-$h/packages.tsv"
done

cat >"$TMP2/base2.lock" <<'EOF'
{
  "nodes": {
    "root": { "inputs": { "nixpkgs": "nixpkgs", "stale-input": "stale-input" } },
    "nixpkgs": {
      "locked": { "type": "github", "owner": "nixos", "repo": "nixpkgs", "rev": "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa", "lastModified": 1000000000 },
      "original": { "type": "github", "owner": "nixos", "repo": "nixpkgs", "rev": "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" }
    },
    "stale-input": {
      "locked": { "type": "github", "owner": "foo", "repo": "bar", "rev": "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb", "lastModified": 1792163520 },
      "original": { "type": "github", "owner": "foo", "repo": "bar" }
    }
  },
  "root": "root",
  "version": 7
}
EOF
cp "$TMP2/base2.lock" "$TMP2/head2.lock"

printf '{"flake-check":{"result":"success"},"build-package":{"result":"success"}}' >"$TMP2/needs.json"

eval_hosts_json=$(printf '"%s",' sv-host base-failed-1 base-failed-2 eval-fallback-major)
for i in $(seq -w 1 40); do eval_hosts_json="${eval_hosts_json}\"zzz-cap$i\","; done
eval_hosts_json="[${eval_hosts_json%,}]"

OUT2="$TMP2/out.md"
RESULTS_DIR="$TMP2/results" BASE_LOCK="$TMP2/base2.lock" HEAD_LOCK="$TMP2/head2.lock" NEEDS_JSON="$TMP2/needs.json" \
    BUILD_HOSTS='["pkg-host"]' EVAL_HOSTS="$eval_hosts_json" \
    BASE_SHA="1111111111111111111111111111111111111a" HEAD_SHA="2222222222222222222222222222222222222b" \
    RUN_URL="https://example.invalid/run/2" NOW="$NOW2" OUT="$OUT2" \
    bash "$SCRIPTS/risk-report.sh"

check2() {
    if ! grep -qF "$1" "$OUT2"; then
        printf 'risk-report test: scenario2 expected line not found: %s\n' "$1" >&2
        exit 1
    fi
}

BT='`'
SQ="'"

check2 '| HIGH | sv-host | State version 24.05 → 24.11 |'
check2 "| HIGH | eval-fallback-major | Critical package ${BT}linux${BT} 6.1.50 → 6.2.1 EVIL (major) |"
check2 '| eval-fallback-major | eval | ok | ok | - | 6.1.50 → 6.2.1 EVIL | - | - |'
check2 "| HIGH | eval-fallback-major | Critical package ${BT}mesa${BT} 23.0.0 → 24.0.0 (major) |"
check2 "| MEDIUM | eval-fallback-major | Critical package ${BT}systemd${BT} 255.2 → 255.3 |"
check2 "| MEDIUM | pkg-host | Critical package ${BT}glibc${BT} 2.38 → 2.39 |"
check2 "| MEDIUM | pkg-host | Critical package ${BT}hyprland${BT} removed |"
check2 "| MEDIUM | pkg-host | Package ${BT}curl${BT} downgraded 8.5.0 → 8.4.0 |"
check2 '| LOW | pkg-host | Closure size changed +6.0% |'
check2 "| LOW | pkg-host | Package ${BT}firefox${BT} upgraded 120.0 → 121.0 (major) |"
check2 '| LOW | base-failed-1,base-failed-2 | Base could not be evaluated/built; no comparison |'
check2 '| LOW | base-failed-2 | 2 evaluation warning(s) (no base to compare) |'
check2 "| LOW | - | Input ${BT}stale-input${BT} last updated 90 days ago |"
check2 "'''"
check2 'and 5 more findings._'

expected_evil="| MEDIUM | pkg-host | Explicit package ${BT}evil\\|pkg${SQ}x${BT} removed |"
check2 "$expected_evil"

if grep -qF "Critical package ${BT}nix${BT}" "$OUT2"; then
    printf 'risk-report test: scenario2 regression: unexpected nix finding (C-line with no change should be skipped)\n' >&2
    exit 1
fi

row_count=$(grep -cE '^\| (HIGH|MEDIUM|LOW) \|' "$OUT2")
if [ "$row_count" -ne 50 ]; then
    printf 'risk-report test: scenario2 expected 50 rendered finding rows, got %s\n' "$row_count" >&2
    exit 1
fi

printf 'risk-report tests passed\n'
