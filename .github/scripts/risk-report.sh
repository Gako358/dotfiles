#!/usr/bin/env bash
set -euo pipefail
export LC_ALL=C

require_env() {
    if [ -z "${!1:-}" ]; then
        printf 'risk-report.sh: missing required env %s\n' "$1" >&2
        exit 2
    fi
}

for v in RESULTS_DIR BASE_LOCK HEAD_LOCK NEEDS_JSON BUILD_HOSTS EVAL_HOSTS \
    BASE_SHA HEAD_SHA RUN_URL OUT; do
    require_env "$v"
done

for f in "$BASE_LOCK" "$HEAD_LOCK" "$NEEDS_JSON"; do
    if [ ! -r "$f" ]; then
        printf 'risk-report.sh: cannot read %s\n' "$f" >&2
        exit 2
    fi
done

NOW=${NOW:-$(date -u +%s)}
STALE_DAYS=${STALE_DAYS:-90}
STALE_IGNORE=${STALE_IGNORE:-mugge}
MAX_BYTES=${MAX_BYTES:-60000}
LOCK_DIFF=${LOCK_DIFF:-"$(dirname "$0")/lock-diff.sh"}

MARKER='<!-- dotfiles-ci:risk-report -->'
CRITICAL_PNAMES=' linux systemd glibc nix mesa hyprland xdg-desktop-portal xdg-desktop-portal-hyprland pipewire wireplumber greetd openssh sops-install-secrets lanzaboote-tool grub dbus polkit linux-pam sudo networkmanager bluez nvidia-x11 quickshell '
SELECTED_CHARS='* + - L R'

WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT

FINDINGS="$WORK/findings.tsv"
: >"$FINDINGS"

add_finding() {
    printf '%s\t%s\t%s\n' "$1" "$2" "$3" >>"$FINDINGS"
}

is_critical() {
    case "$CRITICAL_PNAMES" in
        *" $1 "*) return 0 ;;
        *) return 1 ;;
    esac
}

is_selected() {
    local c="$1"
    case " $SELECTED_CHARS " in
        *" $c "*) return 0 ;;
        *) return 1 ;;
    esac
}

esc_cell() {
    printf '%s' "$1" | tr '\r\n' '  ' | sed 's/|/\\|/g'
}

BACKTICK='`'
SQUOTE="'"
sanitize_val() {
    local s="${1//$BACKTICK/$SQUOTE}"
    printf '%s' "$s" | tr '\r\n' '  '
}

FENCE="$BACKTICK$BACKTICK$BACKTICK"
SQUOTE_FENCE="$SQUOTE$SQUOTE$SQUOTE"
fence_escape() {
    local s="$1"
    printf '%s' "${s//"$FENCE"/"$SQUOTE_FENCE"}"
}

major() {
    local pname="$1" ver="${2:-}" tok num1 num2
    tok=${ver%%,*}
    tok=$(printf '%s' "$tok" | sed -E 's/^[[:space:]]+//; s/[[:space:]]+$//; s/ x[0-9]+$//')
    if [[ $tok =~ ^([0-9]+)(\.([0-9]+))?.* ]]; then
        num1=${BASH_REMATCH[1]}
        num2=${BASH_REMATCH[3]}
    else
        printf ''
        return
    fi
    if [ "$pname" = linux ]; then
        printf '%s.%s' "$num1" "${num2:-0}"
    elif [ "$num1" = 0 ]; then
        printf '%s.%s' "$num1" "${num2:-0}"
    else
        printf '%s' "$num1"
    fi
}

fmt_size() {
    awk -v b="$1" 'BEGIN {
    if (b == "" || b == "null") { print "-"; exit }
    gib = b / 1073741824
    if (gib >= 1) { printf "%.2f GiB", gib }
else { printf "%.2f MiB", b / 1048576 }
    }'
}

pct_change() {
    awk -v b="$1" -v h="$2" 'BEGIN {
    d = (h - b) / b * 100
    sign = (d >= 0) ? "+" : ""
    printf "%s%.1f", sign, d
    }'
}

abs_pct() {
    awk -v b="$1" -v h="$2" 'BEGIN { d = (h - b) / b * 100; if (d < 0) d = -d; printf "%.6f", d }'
}

jnum() {
    jq -r "$1 // empty" "$2" 2>/dev/null || true
}

mapfile -t BUILD_HOSTS_ARR < <(jq -r '.[]' <<<"$BUILD_HOSTS")
mapfile -t EVAL_HOSTS_ARR < <(jq -r '.[]' <<<"$EVAL_HOSTS")

is_build_host() {
    local h="$1" x
    for x in "${BUILD_HOSTS_ARR[@]}"; do
        [ "$x" = "$h" ] && return 0
    done
    return 1
}

mapfile -t ALL_HOSTS < <(
    printf '%s\n' "${BUILD_HOSTS_ARR[@]}" "${EVAL_HOSTS_ARR[@]}" | sed '/^$/d' | sort -u
)

mapfile -t NEEDS_JOBS < <(jq -r 'keys_unsorted[]' "$NEEDS_JSON")
CI_JOBS_ROWS="$WORK/ci-jobs.rows"
: >"$CI_JOBS_ROWS"
for job in "${NEEDS_JOBS[@]}"; do
    result=$(jq -r --arg j "$job" '.[$j].result // "unknown"' "$NEEDS_JSON")
    printf '| %s | %s |\n' "$(esc_cell "$job")" "$(esc_cell "$result")" >>"$CI_JOBS_ROWS"
    if [ "$job" = flake-check ] || [ "$job" = build-package ]; then
        if [ "$result" = failure ] || [ "$result" = cancelled ]; then
            add_finding HIGH - "\`$job\` $result"
        fi
    fi
done

LOCKDIFF_ALL="$WORK/lock-diff-all.tsv"
bash "$LOCK_DIFF" --all "$BASE_LOCK" "$HEAD_LOCK" >"$LOCKDIFF_ALL"
LOCKDIFF_MD="$WORK/lock-diff.md"
bash "$LOCK_DIFF" --markdown "$BASE_LOCK" "$HEAD_LOCK" >"$LOCKDIFF_MD"

while IFS=$'\x1f' read -r name change _type _owner _repo _old_rev _new_rev _old_lm new_lm pinned; do
    [ -z "$name" ] && continue
    case "$change" in
        added | removed | source-changed)
            add_finding MEDIUM - "Input \`$(sanitize_val "$name")\` $change"
            ;;
    esac
    if [ "$change" != removed ] && [ "$pinned" = false ]; then
        case " $STALE_IGNORE " in
            *" $name "*) ;;
            *)
                if [ -n "$new_lm" ]; then
                    if awk -v now="$NOW" -v lm="$new_lm" -v days="$STALE_DAYS" \
                        'BEGIN { exit !((now - lm) / 86400 > days) }'; then
                        age_days=$(awk -v now="$NOW" -v lm="$new_lm" 'BEGIN { printf "%d", (now - lm) / 86400 }')
                        add_finding LOW - "Input \`$(sanitize_val "$name")\` last updated $age_days days ago"
                    fi
                fi
                ;;
        esac
    fi
done < <(tr '\t' $'\x1f' <"$LOCKDIFF_ALL")

HOSTS_ROWS="$WORK/hosts.rows"
: >"$HOSTS_ROWS"

for host in "${ALL_HOSTS[@]}"; do
    if is_build_host "$host"; then mode="build"; else mode="eval"; fi
    dir="$RESULTS_DIR/host-$host"
    meta="$dir/meta.json"

    if [ ! -f "$meta" ]; then
        add_finding HIGH "$host" "No result (job failed or was cancelled)"
        printf '| %s | %s | - | - | - | - | - | - |\n' "$(esc_cell "$host")" "$(esc_cell "$mode")" >>"$HOSTS_ROWS"
        continue
    fi

    base_status=$(jq -r '.base' "$meta")
    head_status=$(jq -r '.head' "$meta")
    closure_base=$(jnum '.closureBase' "$meta")
    closure_head=$(jnum '.closureHead' "$meta")

    if [ "$head_status" = failed ]; then
        if [ "$mode" = eval ]; then
            add_finding HIGH "$host" "Head eval failed"
        else
            add_finding HIGH "$host" "Head build failed"
        fi
    fi
    if [ "$base_status" = failed ]; then
        add_finding LOW "$host" "Base could not be evaluated/built; no comparison"
    fi

    facts_base="$dir/facts-base.json"
    facts_head="$dir/facts-head.json"
    [ -f "$facts_base" ] || echo '{}' >"$facts_base"
    [ -f "$facts_head" ] || echo '{}' >"$facts_head"

    rel_b=$(jnum '.release' "$facts_base")
    rel_h=$(jnum '.release' "$facts_head")
    if [ -n "$rel_b" ] && [ -n "$rel_h" ] && [ "$rel_b" != "$rel_h" ]; then
        add_finding HIGH "$host" "NixOS release $rel_b → $rel_h"
    fi
    sv_b=$(jnum '.stateVersion' "$facts_base")
    sv_h=$(jnum '.stateVersion' "$facts_head")
    if [ -n "$sv_b" ] && [ -n "$sv_h" ] && [ "$sv_b" != "$sv_h" ]; then
        add_finding HIGH "$host" "State version $sv_b → $sv_h"
    fi

    pkgs="$dir/packages.tsv"
    if [ -f "$pkgs" ] && [ -s "$pkgs" ]; then
        while IFS=$'\x1f' read -r state sel name old new; do
            [ -z "$name" ] && continue
            critical=0
            is_critical "$name" && critical=1
            case "$state" in
                U | D | C)
                    if [ "$state" = C ] && [ "$old" = "$new" ]; then
                        :
                    else
                        maj_old=$(major "$name" "$old")
                        maj_new=$(major "$name" "$new")
                        is_major=0
                        if [ -n "$maj_old" ] && [ -n "$maj_new" ] && [ "$maj_old" != "$maj_new" ]; then
                            is_major=1
                        fi
                        if [ "$critical" = 1 ]; then
                            if [ "$is_major" = 1 ]; then
                                add_finding HIGH "$host" "Critical package \`$(sanitize_val "$name")\` $(sanitize_val "$old") → $(sanitize_val "$new") (major)"
                            else
                                add_finding MEDIUM "$host" "Critical package \`$(sanitize_val "$name")\` $(sanitize_val "$old") → $(sanitize_val "$new")"
                            fi
                        elif [ "$state" = D ]; then
                            add_finding MEDIUM "$host" "Package \`$(sanitize_val "$name")\` downgraded $(sanitize_val "$old") → $(sanitize_val "$new")"
                        elif [ "$state" = U ] && is_selected "$sel" && [ "$is_major" = 1 ]; then
                            add_finding LOW "$host" "Package \`$(sanitize_val "$name")\` upgraded $(sanitize_val "$old") → $(sanitize_val "$new") (major)"
                        fi
                    fi
                    ;;
                R)
                    if [ "$critical" = 1 ]; then
                        add_finding MEDIUM "$host" "Critical package \`$(sanitize_val "$name")\` removed"
                    elif is_selected "$sel"; then
                        add_finding MEDIUM "$host" "Explicit package \`$(sanitize_val "$name")\` removed"
                    fi
                    ;;
            esac
        done < <(tr '\t' $'\x1f' <"$pkgs")
    else
        for pair in "kernel:linux" "systemd:systemd" "nix:nix" "mesa:mesa" "hyprland:hyprland"; do
            field=${pair%%:*}
            pname=${pair##*:}
            fv_b=$(jnum ".$field" "$facts_base")
            fv_h=$(jnum ".$field" "$facts_head")
            if [ -n "$fv_b" ] && [ -n "$fv_h" ] && [ "$fv_b" != "$fv_h" ] && is_critical "$pname"; then
                maj_old=$(major "$pname" "$fv_b")
                maj_new=$(major "$pname" "$fv_h")
                if [ -n "$maj_old" ] && [ -n "$maj_new" ] && [ "$maj_old" != "$maj_new" ]; then
                    add_finding HIGH "$host" "Critical package \`$pname\` $(sanitize_val "$fv_b") → $(sanitize_val "$fv_h") (major)"
                else
                    add_finding MEDIUM "$host" "Critical package \`$pname\` $(sanitize_val "$fv_b") → $(sanitize_val "$fv_h")"
                fi
            fi
        done
    fi

    warn_base="$dir/warnings-base.txt"
    warn_head="$dir/warnings-head.txt"
    [ -f "$warn_base" ] || : >"$warn_base"
    [ -f "$warn_head" ] || : >"$warn_head"
    new_warn="$WORK/new-warn-$host.txt"
    comm -13 "$warn_base" "$warn_head" >"$new_warn" || true
    new_warn_count=$(sed '/^$/d' "$new_warn" | wc -l | tr -d ' ')
    if [ "$base_status" = ok ] && [ "$new_warn_count" -gt 0 ]; then
        add_finding MEDIUM "$host" "$new_warn_count new evaluation warning(s)"
    elif [ "$base_status" = failed ]; then
        head_warn_count=$(sed '/^$/d' "$warn_head" | wc -l | tr -d ' ')
        if [ "$head_warn_count" -gt 0 ]; then
            add_finding LOW "$host" "$head_warn_count evaluation warning(s) (no base to compare)"
        fi
    fi

    closure_cell="-"
    if [ -n "$closure_base" ] && [ -n "$closure_head" ]; then
        pct=$(abs_pct "$closure_base" "$closure_head")
        signed=$(pct_change "$closure_base" "$closure_head")
        closure_cell="$(fmt_size "$closure_base") → $(fmt_size "$closure_head") (${signed}%)"
        if awk -v p="$pct" 'BEGIN { exit !(p >= 10) }'; then
            add_finding MEDIUM "$host" "Closure size changed ${signed}%"
        elif awk -v p="$pct" 'BEGIN { exit !(p >= 5) }'; then
            add_finding LOW "$host" "Closure size changed ${signed}%"
        fi
    fi

    pkg_cell="-"
    if [ -f "$pkgs" ] && [ -s "$pkgs" ]; then
        pkg_cell=$(awk -F'\t' '
    { c[$1]++ }
    END {
        out = ""
        n = split("U D A R C", order, " ")
        for (i = 1; i <= n; i++) {
            s = order[i]
            if (c[s] > 0) {
                if (out != "") out = out " · "
                out = out c[s] " " s
            }
        }
        print out
        }' "$pkgs")
    fi

    kern_b=$(jnum '.kernel' "$facts_base")
    kern_h=$(jnum '.kernel' "$facts_head")
    kernel_disp="-"
    if [ -n "$kern_b" ] || [ -n "$kern_h" ]; then
        kernel_disp="${kern_b:--} → ${kern_h:--}"
    fi
    nixos_disp="-"
    if [ -n "$rel_b" ] || [ -n "$rel_h" ]; then
        nixos_disp="${rel_b:--} → ${rel_h:--}"
    fi

    printf '| %s | %s | %s | %s | %s | %s | %s | %s |\n' \
        "$(esc_cell "$host")" "$(esc_cell "$mode")" \
        "$(esc_cell "$base_status")" "$(esc_cell "$head_status")" \
        "$(esc_cell "$nixos_disp")" "$(esc_cell "$kernel_disp")" \
        "$(esc_cell "$closure_cell")" "$(esc_cell "$pkg_cell")" \
        >>"$HOSTS_ROWS"
done

RENDERED_FINDINGS="$WORK/findings.rendered"
TOTAL_FINDINGS=0
if [ -s "$FINDINGS" ]; then
    grouped=$(
        sort -t "$(printf '\t')" -k1,1 -k3,3 -k2,2 -u "$FINDINGS" | awk -F'\t' '
        function emit() { if (curkey != "") print curlevel "\t" curhosts "\t" curtext }
        {
            key = $1 FS $3
            if (key == curkey) {
                curhosts = curhosts "," $2
                } else {
                emit()
                curkey = key
                curlevel = $1
                curtext = $3
                curhosts = $2
            }
        }
        END { emit() }
        '
    )
    ranked=$(printf '%s\n' "$grouped" | awk -F'\t' '{
        r = ($1 == "HIGH") ? 0 : (($1 == "MEDIUM") ? 1 : 2)
        print r "\t" $0
        }')
    sorted=$(printf '%s\n' "$ranked" | sort -t "$(printf '\t')" -k1,1n -k3,3 -k4,4 | cut -f2-)
    TOTAL_FINDINGS=$(printf '%s\n' "$sorted" | sed '/^$/d' | wc -l | tr -d ' ')
    while IFS=$'\t' read -r lvl fhost text; do
        printf '| %s | %s | %s |\n' "$(esc_cell "$lvl")" "$(esc_cell "$fhost")" "$(esc_cell "$text")"
    done < <(printf '%s\n' "$sorted" | sed '/^$/d' | head -n 50) >"$RENDERED_FINDINGS"
else
    : >"$RENDERED_FINDINGS"
fi

OVERALL=none
if grep -q '^| HIGH ' "$RENDERED_FINDINGS" 2>/dev/null; then
    OVERALL=HIGH
elif grep -q '^| MEDIUM ' "$RENDERED_FINDINGS" 2>/dev/null; then
    OVERALL=MEDIUM
elif grep -q '^| LOW ' "$RENDERED_FINDINGS" 2>/dev/null; then
    OVERALL=LOW
fi
if [ "$OVERALL" = none ]; then
    RISK_LABEL="none detected"
else
    RISK_LABEL="$OVERALL"
fi

BASE_SHORT=${BASE_SHA:0:7}
HEAD_SHORT=${HEAD_SHA:0:7}

REPORT="$WORK/report.md"
{
    printf '%s\n' "$MARKER"
    printf '## What might break\n\n'
    # shellcheck disable=SC2016
    printf '**Risk: %s** · base `%s` → head `%s` · [workflow run](%s)\n\n' \
        "$RISK_LABEL" "$BASE_SHORT" "$HEAD_SHORT" "$RUN_URL"
    printf '### Findings\n'
    if [ "$TOTAL_FINDINGS" -eq 0 ]; then
        printf 'No risk findings.\n\n'
    else
        printf '| Level | Host | Finding |\n|---|---|---|\n'
        cat "$RENDERED_FINDINGS"
        if [ "$TOTAL_FINDINGS" -gt 50 ]; then
            printf '_…and %d more findings._\n' $((TOTAL_FINDINGS - 50))
        fi
        printf '\n'
    fi
    printf '### Hosts\n'
    printf '| Host | Mode | Base | Head | NixOS | Kernel | Closure | Packages |\n'
    printf '|---|---|---|---|---|---|---|---|\n'
    cat "$HOSTS_ROWS"
    printf '\n'
    printf '### Flake inputs\n'
    cat "$LOCKDIFF_MD"
    printf '\n'
    printf '### CI jobs\n'
    printf '| Job | Result |\n|---|---|\n'
    cat "$CI_JOBS_ROWS"
} >"$REPORT"

CORE_SIZE=$(wc -c <"$REPORT" | tr -d ' ')
BUDGET=$((MAX_BYTES - 200))

OPTIONAL="$WORK/optional.md"
: >"$OPTIONAL"

host_list() {
    local out="" h
    for h in "$@"; do
        out="${out:+$out,}host-$h"
    done
    printf '%s' "$out"
}

append_if_fits() {
    local block_file="$1" title="$2" hosts_csv="$3"
    local notice bsize nsize opt_size
    bsize=$(wc -c <"$block_file" | tr -d ' ')
    opt_size=$(wc -c <"$OPTIONAL" | tr -d ' ')
    if [ $((CORE_SIZE + opt_size + bsize)) -le "$BUDGET" ]; then
        cat "$block_file" >>"$OPTIONAL"
        return
    fi
    notice=$(printf '\n_%s omitted (size limit); see the %s artifacts._\n' "$title" "$hosts_csv")
    nsize=${#notice}
    if [ $((CORE_SIZE + opt_size + nsize)) -le "$BUDGET" ]; then
        printf '%s' "$notice" >>"$OPTIONAL"
    fi
}

ERR_HOSTS=()
ERR_BLOCK="$WORK/errors.md"
{
    printf '\n### Errors\n\n<details>\n<summary>Errors</summary>\n'
} >"$ERR_BLOCK"
for host in "${ALL_HOSTS[@]}"; do
    dir="$RESULTS_DIR/host-$host"
    for side in head base; do
        ef="$dir/$side-error.txt"
        if [ -f "$ef" ] && [ -s "$ef" ]; then
            ERR_HOSTS+=("$host")
            {
                printf '\n**%s** (%s)\n\n```\n' "$(esc_cell "$host")" "$side"
                fence_escape "$(head -n 60 "$ef")"
                printf '\n```\n'
            } >>"$ERR_BLOCK"
        fi
    done
done
printf '\n</details>\n' >>"$ERR_BLOCK"
if [ "${#ERR_HOSTS[@]}" -gt 0 ]; then
    hosts_csv=$(host_list "${ERR_HOSTS[@]}")
    append_if_fits "$ERR_BLOCK" Errors "$hosts_csv"
fi

WARN_HOSTS=()
WARN_BLOCK="$WORK/warnings.md"
{
    printf '\n### New evaluation warnings\n\n<details>\n<summary>New evaluation warnings</summary>\n'
} >"$WARN_BLOCK"
for host in "${ALL_HOSTS[@]}"; do
    dir="$RESULTS_DIR/host-$host"
    [ -d "$dir" ] || continue
    nw="$WORK/new-warn-$host.txt"
    [ -f "$nw" ] || continue
    base_status=$(jq -r '.base // empty' "$dir/meta.json" 2>/dev/null || true)
    src="$nw"
    if [ "$base_status" = failed ] && [ -f "$dir/warnings-head.txt" ]; then
        src="$dir/warnings-head.txt"
    fi
    if [ -s "$src" ]; then
        WARN_HOSTS+=("$host")
        {
            printf '\n**%s**\n\n```\n' "$(esc_cell "$host")"
            fence_escape "$(sed '/^$/d' "$src" | head -n 30)"
            printf '\n```\n'
        } >>"$WARN_BLOCK"
    fi
done
printf '\n</details>\n' >>"$WARN_BLOCK"
if [ "${#WARN_HOSTS[@]}" -gt 0 ]; then
    hosts_csv=$(host_list "${WARN_HOSTS[@]}")
    append_if_fits "$WARN_BLOCK" "New evaluation warnings" "$hosts_csv"
fi

PKG_HOSTS=()
PKG_BLOCK="$WORK/packages.md"
printf '\n### Package changes\n' >"$PKG_BLOCK"
for host in "${ALL_HOSTS[@]}"; do
    dir="$RESULTS_DIR/host-$host"
    nvd="$dir/nvd.txt"
    pkgs="$dir/packages.tsv"
    if [ -f "$nvd" ] && [ -s "$nvd" ] && [ -f "$pkgs" ]; then
        PKG_HOSTS+=("$host")
        counts=$(awk -F'\t' '
        { c[$1]++ }
        END { printf "%d %d %d", c["U"], c["A"], c["R"] }
        ' "$pkgs")
        read -r u a r <<<"$counts"
        {
            printf '\n<details>\n<summary>%s: %s upgraded, %s added, %s removed</summary>\n\n```\n' \
                "$(esc_cell "$host")" "$u" "$a" "$r"
            fence_escape "$(head -n 150 "$nvd")"
            printf '\n```\n\n</details>\n'
        } >>"$PKG_BLOCK"
    fi
done
if [ "${#PKG_HOSTS[@]}" -gt 0 ]; then
    hosts_csv=$(host_list "${PKG_HOSTS[@]}")
    append_if_fits "$PKG_BLOCK" "Package changes" "$hosts_csv"
fi

cat "$REPORT" "$OPTIONAL" >"$OUT"
