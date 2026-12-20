#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

printf '%s\n' "$*" >> "${STUB_NIX_LOG:?STUB_NIX_LOG not set}"

case "${1:-}" in
    flake)
        case "${2:-}" in
            metadata)
                echo "stub-nix: flake metadata must never be called" >&2
                exit 1
                ;;
            update)
                shift 2
                for arg in "$@"; do
                    if [ "$arg" = "mugge" ]; then
                        echo "stub-nix: mugge must be excluded from flake update" >&2
                        exit 1
                    fi
                done
                cp "${STUB_NIX_NEW_LOCK:?STUB_NIX_NEW_LOCK not set}" flake.lock
                exit 0
                ;;
            *)
                echo "stub-nix: unsupported flake subcommand: $*" >&2
                exit 1
                ;;
        esac
        ;;
    *)
        echo "stub-nix: unsupported command: $*" >&2
        exit 1
        ;;
esac
