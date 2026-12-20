#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

: "${STUB_GH_LOG:?STUB_GH_LOG not set}"
: "${STUB_GH_FIXTURES:?STUB_GH_FIXTURES not set}"

printf '%s\n' "$*" >>"$STUB_GH_LOG"

if [ "$1" = "api" ] && [ "$2" = "--paginate" ]; then
    jq -s 'add' "$STUB_GH_FIXTURES/comments-page1.json" "$STUB_GH_FIXTURES/comments-page2.json"
    exit 0
fi

if [ "$1" = "api" ] && [ "$2" = "--method" ]; then
    for arg in "$@"; do
        case "$arg" in
            body=@*)
                cp "${arg#body=@}" "$STUB_GH_LOG.body"
                ;;
        esac
    done
    exit 0
fi

echo "stub-gh: unhandled invocation: $*" >&2
exit 1
