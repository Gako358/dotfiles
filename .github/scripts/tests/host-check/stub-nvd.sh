#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

printf '\033[32mVersion changes:\033[0m\n'
cat "$FIXTURE_DIR/nvd-raw.txt"
if [ -n "${STUB_SECRET:-}" ]; then
    echo "fetched with ghp_FAKEFAKEFAKE1234"
fi
