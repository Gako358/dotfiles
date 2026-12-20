#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

printf '%s\n' "$*" >> "${GH_CALL_LOG:?GH_CALL_LOG not set}"

args=("$@")
i=0
while [ "$i" -lt "${#args[@]}" ]; do
    case "${args[$i]}" in
        --body-file)
            i=$((i + 1))
            if [ -n "${GH_BODY_CAPTURE:-}" ]; then
                cp "${args[$i]}" "$GH_BODY_CAPTURE"
            fi
            ;;
        --title)
            i=$((i + 1))
            if [ -n "${GH_TITLE_CAPTURE:-}" ]; then
                printf '%s' "${args[$i]}" > "$GH_TITLE_CAPTURE"
            fi
            ;;
    esac
    i=$((i + 1))
done

case "${1:-}" in
    pr)
        case "${2:-}" in
            list)
                if [ -n "${GH_OPEN_PR_FILE:-}" ] && [ -s "$GH_OPEN_PR_FILE" ]; then
                    cat "$GH_OPEN_PR_FILE"
                    if [ "${GH_OPEN_PR_VANISH_AFTER_READ:-0}" = "1" ]; then
                        : > "$GH_OPEN_PR_FILE"
                    fi
                fi
                echo
                ;;
            create)
                echo "https://example.invalid/pull/999"
                ;;
            edit | close | comment)
                : ;;
            *)
                echo "stub-gh: unsupported pr subcommand: $*" >&2
                exit 1
                ;;
        esac
        ;;
    *)
        echo "stub-gh: unsupported command: $*" >&2
        exit 1
        ;;
esac
