#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

FACTS_EXPR='h: let c = h.config; try = x: let r = builtins.tryEval x; in if r.success then r.value else null; ver = p: try (p.version or null);
in { release = try (c.system.nixos.release or null); stateVersion = try (c.system.stateVersion or null);
     kernel = ver (c.boot.kernelPackages.kernel or null); systemd = ver (c.systemd.package or null); nix = ver (c.nix.package or null);
     mesa = if try (c.hardware.graphics.enable or false) == true then ver (c.hardware.graphics.package or null) else null;
     hyprland = if try (c.programs.hyprland.enable or false) == true then ver (c.programs.hyprland.package or null) else null; }'

declare -A SIDE_STATUS
declare -A SIDE_CLOSURE

usage() {
    echo "Usage: host-check.sh --mode build|eval --host H --base-ref REF --head-ref REF --out DIR" >&2
    exit 2
}

parse_args() {
    MODE=""
    HOST=""
    BASE_REF=""
    HEAD_REF=""
    OUT_DIR=""
    while [ $# -gt 0 ]; do
        case "$1" in
            --mode|--host|--base-ref|--head-ref|--out)
                [ $# -ge 2 ] || usage
                case "$1" in
                    --mode) MODE="$2" ;;
                    --host) HOST="$2" ;;
                    --base-ref) BASE_REF="$2" ;;
                    --head-ref) HEAD_REF="$2" ;;
                    --out) OUT_DIR="$2" ;;
                esac
                shift 2
                ;;
            *) usage ;;
        esac
    done

    case "$MODE" in
        build|eval) ;;
        *) usage ;;
    esac
    [ -n "$HOST" ] || usage
    [ -n "$BASE_REF" ] || usage
    [ -n "$HEAD_REF" ] || usage
    [ -n "$OUT_DIR" ] || usage
}

strip_ansi() {
    sed -e 's/\x1b\[[0-9;]*m//g'
}

redact_tokens() {
    sed -e 's/gh[pousr]_[A-Za-z0-9_]*/[REDACTED]/g' -e 's/github_pat_[A-Za-z0-9_]*/[REDACTED]/g'
}

extract_warnings() {
    local log_file="$1"
    strip_ansi <"$log_file" \
        | grep -E '^(evaluation warning|trace: warning):' \
        | sed -E 's/^(evaluation warning|trace: warning): ?//' \
        | sort -u || true
}

parse_packages() {
    awk '
    {
        line = $0
        if (substr(line, 1, 1) != "[") next
        close_idx = index(line, "]")
        if (close_idx == 0) next
        tag = substr(line, 2, close_idx - 2)
        state = substr(tag, 1, 1)
        sel = substr(tag, 2)
        rest = substr(line, close_idx + 1)
        sub(/^ +/, "", rest)
        if (substr(rest, 1, 1) != "#") next
        sub(/^#[0-9]+/, "", rest)
        sub(/^ +/, "", rest)
        sp = index(rest, " ")
        if (sp == 0) next
        name = substr(rest, 1, sp - 1)
        desc = substr(rest, sp + 1)
        sub(/^ +/, "", desc)

        old = ""
        new = ""
        if (state == "A") {
            new = desc
        } else if (state == "R") {
            old = desc
        } else {
            arrow = index(desc, " -> ")
            if (arrow > 0) {
                old = substr(desc, 1, arrow - 1)
                new = substr(desc, arrow + 4)
            } else {
                old = desc
                new = desc
            }
        }
        printf "%s\t%s\t%s\t%s\t%s\n", state, sel, name, old, new
    }
    ' "$1"
}

process_side() {
    local side="$1" ref="$2"
    local eval_log="$WORK_DIR/$side.eval.log"
    local drv status

    if drv=$(
        exec 3>&1
        "$NIX" eval --raw "$ref#nixosConfigurations.$HOST.config.system.build.toplevel.drvPath" 2>&1 1>&3 3>&- \
            | tee "$eval_log" >&2
        ); then
        status=ok
    else
        status=failed
        drv=""
    fi

    SIDE_STATUS[$side]="$status"

    if [ "$status" = failed ]; then
        tail -n 80 "$eval_log" | redact_tokens > "$OUT_DIR/$side-error.txt"
    fi

    extract_warnings "$eval_log" | redact_tokens > "$OUT_DIR/warnings-$side.txt"

    local facts_json
    if facts_json=$("$NIX" eval --json "$ref#nixosConfigurations.$HOST" --apply "$FACTS_EXPR" 2>/dev/null); then
        printf '%s' "$facts_json" > "$OUT_DIR/facts-$side.json"
    else
        printf '{}' > "$OUT_DIR/facts-$side.json"
        echo "::warning::facts eval failed for host $HOST ($side)" >&2
    fi

    if [ "$MODE" = build ] && [ "$status" = ok ]; then
        build_side "$side" "$ref" "$drv"
    fi
}

build_side() {
    local side="$1" ref="$2" drv="$3"
    local result_link="$WORK_DIR/result-$side"
    local build_log="$WORK_DIR/$side.build.log"
    local target build_status

    if [ -n "$drv" ] && [ -e "$drv" ]; then
        target="$drv^*"
    else
        target="$ref#nixosConfigurations.$HOST.config.system.build.toplevel"
    fi

    if "$NIX" build "$target" --out-link "$result_link" --print-build-logs 2>&1 | tee "$build_log"; then
        build_status=0
    else
        build_status="${PIPESTATUS[0]}"
    fi

    if [ "$build_status" -ne 0 ]; then
        SIDE_STATUS[$side]=failed
        tail -n 80 "$build_log" | redact_tokens > "$OUT_DIR/$side-error.txt"
    else
        SIDE_CLOSURE[$side]="$("$NIX" path-info -S "$result_link" | awk '{print $2}')"
    fi
}

run_nvd_diff() {
    local nvd_raw="$WORK_DIR/nvd.raw"
    # shellcheck disable=SC2086
    NO_COLOR=1 $NVD diff "$WORK_DIR/result-base" "$WORK_DIR/result-head" > "$nvd_raw" 2>&1 || true
    strip_ansi <"$nvd_raw" | redact_tokens > "$OUT_DIR/nvd.txt"

    local size_line
    size_line=$(grep -E '^Closure size: [0-9]+ -> [0-9]+' "$OUT_DIR/nvd.txt" || true)
    if [ -n "$size_line" ]; then
        PATHS_BASE=$(printf '%s\n' "$size_line" | sed -E 's/^Closure size: ([0-9]+) -> ([0-9]+).*/\1/')
        PATHS_HEAD=$(printf '%s\n' "$size_line" | sed -E 's/^Closure size: ([0-9]+) -> ([0-9]+).*/\2/')
    fi

    parse_packages "$OUT_DIR/nvd.txt" > "$OUT_DIR/packages.tsv"
}

write_meta() {
    local closure_base="${SIDE_CLOSURE[base]:-}"
    local closure_head="${SIDE_CLOSURE[head]:-}"
    jq -n \
        --arg host "$HOST" \
        --arg mode "$MODE" \
        --arg base "${SIDE_STATUS[base]}" \
        --arg head "${SIDE_STATUS[head]}" \
        --argjson closureBase "${closure_base:-null}" \
        --argjson closureHead "${closure_head:-null}" \
        --argjson pathsBase "${PATHS_BASE:-null}" \
        --argjson pathsHead "${PATHS_HEAD:-null}" \
        '{host:$host, mode:$mode, base:$base, head:$head, closureBase:$closureBase, closureHead:$closureHead, pathsBase:$pathsBase, pathsHead:$pathsHead}' \
        > "$OUT_DIR/meta.json"
}

main() {
    parse_args "$@"

    NIX="${NIX:-nix}"
    WORK_DIR="${WORK_DIR:-$(mktemp -d)}"
    NVD="${NVD:-${NIX} run --inputs-from ${HEAD_REF} nixpkgs#nvd --}"

    mkdir -p "$OUT_DIR" "$WORK_DIR"

    process_side head "$HEAD_REF"
    process_side base "$BASE_REF"

    if [ "$MODE" = build ] && [ "${SIDE_STATUS[head]}" = ok ] && [ "${SIDE_STATUS[base]}" = ok ]; then
        run_nvd_diff
    fi

    write_meta

    if [ "${SIDE_STATUS[head]}" = ok ]; then
        exit 0
    else
        exit 1
    fi
}

main "$@"
