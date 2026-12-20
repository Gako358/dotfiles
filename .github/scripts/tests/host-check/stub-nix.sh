#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

if [ -n "${CALL_LOG:-}" ]; then
    printf '%s\n' "$*" >> "$CALL_LOG"
fi

cmd="$1"

target_side() {
    case "$1" in
        *base.drv*) echo base ;;
        *head.drv*) echo head ;;
        github:*) echo base ;;
        *) echo head ;;
    esac
}

case "$cmd" in
    eval)
        flag="$2"
        ref="$3"
        case "$ref" in
            github:*) side="base" ;;
            *) side="head" ;;
        esac
        if [ "$flag" = "--raw" ]; then
            cat "$FIXTURE_DIR/eval-warn-$side.txt" >&2
            if [ -n "${STUB_SECRET:-}" ]; then
                echo "evaluation warning: token ghp_FAKEFAKEFAKE1234 leaked" >&2
            fi
            if [ "${STUB_FAIL:-}" = "$side-eval" ]; then
                echo "stub-nix: simulated $side eval failure" >&2
                if [ -n "${STUB_SECRET:-}" ]; then
                    echo "stub-nix: auth ghp_FAKEFAKEFAKE1234 github_pat_11FAKEFAKE0123456789_abcdefXYZ" >&2
                fi
                exit 1
            fi
            if [ "$side" = head ] && [ -n "${DRV_HEAD_OVERRIDE:-}" ]; then
                printf '%s\n' "$DRV_HEAD_OVERRIDE"
            else
                printf '%s\n' "$FIXTURE_DIR/$side.drv"
            fi
        elif [ "$flag" = "--json" ]; then
            if [ "${STUB_FAIL:-}" = "facts" ]; then
                echo "stub-nix: simulated facts failure" >&2
                exit 1
            fi
            cat "$FIXTURE_DIR/facts-$side.json"
        fi
        ;;
    build)
        target="$2"
        link="$4"
        side="$(target_side "$target")"
        if [ "${STUB_FAIL:-}" = "$side-build" ]; then
            echo "stub-nix: simulated $side build failure" >&2
            if [ -n "${STUB_SECRET:-}" ]; then
                echo "stub-nix: auth ghp_FAKEFAKEFAKE1234 github_pat_11FAKEFAKE0123456789_abcdefXYZ" >&2
            fi
            exit 1
        fi
        mkdir -p "$(dirname "$link")"
        : > "$link"
        ;;
    path-info)
        link="$3"
        case "$link" in
            *result-head*) echo "/nix/store/head00000000000000000000000-toplevel 5368709120" ;;
            *result-base*) echo "/nix/store/base00000000000000000000000-toplevel 4831838208" ;;
            *)
                echo "stub-nix: unknown path-info target '$link'" >&2
                exit 1
                ;;
        esac
        ;;
    *)
        echo "stub-nix: unexpected subcommand '$cmd'" >&2
        exit 1
        ;;
esac
