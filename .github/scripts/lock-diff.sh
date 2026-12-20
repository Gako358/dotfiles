#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

usage() {
    echo "usage: lock-diff.sh [--markdown] [--all] OLD_LOCK NEW_LOCK" >&2
    exit 2
}

markdown=0
all=0
while [ $# -gt 0 ]; do
    case "$1" in
        --markdown)
            markdown=1
            shift
            ;;
        --all)
            all=1
            shift
            ;;
        --*)
            usage
            ;;
        *)
            break
            ;;
    esac
done

[ $# -eq 2 ] || usage
old_lock="$1"
new_lock="$2"
[ -r "$old_lock" ] || usage
[ -r "$new_lock" ] || usage

work_dir="$(mktemp -d)"
trap 'rm -rf "$work_dir"' EXIT

extract() {
    jq -r '
        .nodes as $nodes
        | .nodes.root.inputs
        | to_entries[]
        | select(.value | type == "string")
        | .key as $name
        | ($nodes[.value]) as $n
        | [
            $name,
            ($n.locked.type // ""),
            ($n.locked.owner // $n.original.owner // ""),
            ($n.locked.repo // $n.original.repo // ""),
            ($n.locked.rev // $n.locked.narHash // ""),
            ($n.locked.lastModified // "" | tostring),
            (if ($n.original.rev // null) != null then "true" else "false" end),
            ($n.original | tostring)
          ]
        | @tsv
    ' "$1"
}

extract "$old_lock" >"$work_dir/old.tsv"
extract "$new_lock" >"$work_dir/new.tsv"

join_rows() {
    awk -F '\t' -v OFS='\t' -v all="$all" '
        FNR == NR {
            old_type[$1] = $2; old_owner[$1] = $3; old_repo[$1] = $4
            old_rev[$1] = $5; old_lm[$1] = $6; old_pin[$1] = $7; old_orig[$1] = $8
            old_seen[$1] = 1
            next
        }
        {
            new_type[$1] = $2; new_owner[$1] = $3; new_repo[$1] = $4
            new_rev[$1] = $5; new_lm[$1] = $6; new_pin[$1] = $7; new_orig[$1] = $8
            new_seen[$1] = 1
        }
        END {
            for (name in old_seen) seen[name] = 1
            for (name in new_seen) seen[name] = 1
            for (name in seen) {
                if ((name in old_seen) && (name in new_seen)) {
                    if (old_rev[name] != new_rev[name]) {
                        change = "updated"
                    } else if (old_orig[name] != new_orig[name]) {
                        change = "source-changed"
                    } else {
                        change = "unchanged"
                    }
                    if (change == "unchanged" && all != "1") {
                        continue
                    }
                    type = (new_type[name] != "" ? new_type[name] : old_type[name])
                    owner = (new_owner[name] != "" ? new_owner[name] : old_owner[name])
                    repo = (new_repo[name] != "" ? new_repo[name] : old_repo[name])
                    print name, change, type, owner, repo, old_rev[name], new_rev[name], old_lm[name], new_lm[name], new_pin[name]
                } else if (name in old_seen) {
                    print name, "removed", old_type[name], old_owner[name], old_repo[name], old_rev[name], "", old_lm[name], "", old_pin[name]
                } else {
                    print name, "added", new_type[name], new_owner[name], new_repo[name], "", new_rev[name], "", new_lm[name], new_pin[name]
                }
            }
        }
    ' "$work_dir/old.tsv" "$work_dir/new.tsv" | sort -t "$(printf '\t')" -k1,1
}

short_rev() {
    printf '%s' "$1" | cut -c1-7
}

date_of() {
    if [ -n "$1" ]; then
        date -u -d "@$1" +%F
    fi
}

compare_link() {
    local type="$1" owner="$2" repo="$3" old_rev="$4" new_rev="$5"
    if [ -z "$old_rev" ] || [ -z "$new_rev" ]; then
        printf -- '-'
        return
    fi
    case "$type" in
        github)
            printf 'https://github.com/%s/%s/compare/%s...%s' "$owner" "$repo" "$old_rev" "$new_rev"
            ;;
        gitlab)
            printf 'https://gitlab.com/%s/%s/-/compare/%s...%s' "$owner" "$repo" "$old_rev" "$new_rev"
            ;;
        *)
            printf -- '-'
            ;;
    esac
}

# Flake input names come straight from the PR's own flake.lock and are
# embedded verbatim into a markdown table consumed by risk-report.sh; they
# must not be able to break out of a table cell. Backtick handling matches
# risk-report.sh's sanitize_val so both scripts render the same value the
# same way.
BACKTICK='`'
SQUOTE="'"
sanitize_val() {
    local s="$1"
    printf '%s' "${s//$BACKTICK/$SQUOTE}"
}

esc_cell() {
    printf '%s' "$1" | sed 's/|/\\|/g'
}

# jq's @tsv already renders a real CR/LF in a field as a literal two-char
# \r/\n escape, so this is defense in depth against any value that reaches
# here with a raw control byte.
strip_crlf() {
    printf '%s' "$1" | tr '\r\n' '  '
}

if [ "$markdown" = "1" ]; then
    rows="$(join_rows | awk -F '\t' '$2 != "unchanged"' | cut -f1-9)"
    if [ -z "$rows" ]; then
        echo "No flake input changes."
        exit 0
    fi
    echo "| Input | Change | From | To | Compare |"
    echo "|---|---|---|---|---|"
    # IFS=$'\t' read collapses adjacent tabs (tab counts as IFS whitespace),
    # so empty fields are extracted with cut instead.
    while IFS= read -r line; do
        [ -n "$line" ] || continue
        name="$(sanitize_val "$(strip_crlf "$(cut -f1 <<<"$line")")")"
        change="$(cut -f2 <<<"$line")"
        type="$(cut -f3 <<<"$line")"
        owner="$(sanitize_val "$(strip_crlf "$(cut -f4 <<<"$line")")")"
        repo="$(sanitize_val "$(strip_crlf "$(cut -f5 <<<"$line")")")"
        old_rev="$(cut -f6 <<<"$line")"
        new_rev="$(cut -f7 <<<"$line")"
        old_lm="$(cut -f8 <<<"$line")"
        new_lm="$(cut -f9 <<<"$line")"
        from=""
        to=""
        if [ -n "$old_rev" ]; then
            from="\`$(short_rev "$old_rev")\` ($(date_of "$old_lm"))"
        fi
        if [ -n "$new_rev" ]; then
            to="\`$(short_rev "$new_rev")\` ($(date_of "$new_lm"))"
        fi
        link="$(compare_link "$type" "$owner" "$repo" "$old_rev" "$new_rev")"
        printf '| %s | %s | %s | %s | %s |\n' "$(esc_cell "$name")" "$change" "$from" "$to" "$(esc_cell "$link")"
    done <<EOF
$rows
EOF
else
    join_rows
fi
