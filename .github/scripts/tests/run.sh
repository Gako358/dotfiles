#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

here="$(cd "$(dirname "$0")" && pwd)"
status=0

for t in "$here"/*/test.sh; do
    [ -e "$t" ] || continue
    echo "=== $t ==="
    if ! bash "$t"; then
        echo "FAIL: $t" >&2
        status=1
    fi
done

exit "$status"
