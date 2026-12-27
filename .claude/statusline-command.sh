#!/usr/bin/env bash

input=$(cat)
[ -z "$input" ] && printf "Claude" && exit 0

# ===== Colors (truecolor) =====
cyan='\033[38;2;86;182;194m'   # default for all text
green='\033[38;2;80;200;120m'
orange='\033[38;2;255;176;85m'
yellow='\033[38;2;230;200;0m'
red='\033[38;2;235;87;87m'
reset='\033[0m'
track='\033[38;2;40;42;54m'      # bar track (fg)
bg_track='\033[48;2;40;42;54m'   # bar track (bg)
sep="${reset} │ ${cyan}"

# ===== Nerd Font icons =====
i_folder=$' '   # nf-fa-folder
i_branch=$' '   # nf-fa-code_branch

# seconds -> hours with one decimal place (16200 -> "4.5h")
fmt_hours() {
    local tenths=$(( $1 * 10 / 3600 ))
    echo "$(( tenths / 10 )).$(( tenths % 10 ))h"
}

# seconds -> days and hours (277200 -> "3d5h")
fmt_days_hours() {
    echo "$(( $1 / 86400 ))d$(( $1 % 86400 / 3600 ))h"
}

# percentage ramp: ramp <pct> <lo> <mid> <hi>  (hi at >=80, mid at >=50, lo below)
ramp() { [ "$1" -ge 80 ] && printf '%b' "$4" || { [ "$1" -ge 50 ] && printf '%b' "$3" || printf '%b' "$2"; }; }

# percentage -> nearest single block character ▁▂▃▄▅▆▇█ on the track background
# (at least ▁ above 0%)
pct_block() {
    local blocks=(' ' ▁ ▂ ▃ ▄ ▅ ▆ ▇ █) idx=$(( ($1 * 8 + 50) / 100 ))
    [ "$1" -gt 0 ] && [ "$idx" -eq 0 ] && idx=1
    [ "$idx" -gt 8 ] && idx=8
    printf '%b%s\033[49m' "$bg_track" "${blocks[$idx]}"
}

# bar graph: make_bar <pct> <color>
#   filled cells  → █ fg=color
#   boundary cell → partial block fg=color bg=track
#   empty cells   → █ fg=track
make_bar() {
    local pct=$1 color=$2 total=10
    local sub=$(( pct * total * 8 / 100 ))
    [ "$pct" -gt 0 ] && [ "$sub" -eq 0 ] && sub=1
    local full=$(( sub / 8 ))
    local part=$(( sub % 8 ))
    local empty=$(( total - full - (part > 0) ))

    local partials=(' ' '▏' '▎' '▍' '▌' '▋' '▊' '▉')

    local fill pad mid=""
    printf -v fill "%${full}s";  fill="${fill// /█}"
    printf -v pad  "%${empty}s"; pad="${pad// /█}"
    [ "$part" -gt 0 ] && mid="${bg_track}${partials[$part]}"

    printf '%b' "${color}${fill}${mid}${reset}${track}${pad}${reset}"
}

add() { [ -z "$out" ] && out+="$1" || out+="${sep}$1"; }

# rate-limit text: render_rl <pct> <reset_epoch> <format_fn> [budget]
#   format_fn: function that formats the seconds until the reset.
#   budget: percent of the limit allowed up to the end of today. If set, the color
#   uses the share of today's 20% (from budget - 20 to budget) that is used.
render_rl() {
    [ -z "$1" ] && return
    local p c t=""
    printf -v p "%.0f" "$1"
    c=$p
    [ -n "$4" ] && c=$(( (p - $4 + 20) * 5 ))
    [ -n "$2" ] && [ "$2" -gt "$now" ] 2>/dev/null && t=$("$3" $(( $2 - now )))
    printf '%s' "$(ramp "$c" "$cyan" "$yellow" "$red")$(pct_block "$p") ${p}%${4:+/$4%}${cyan}${t:+ (${t})}"
}

# 7d budget: 20% for each weekday slot in the window, summed up to the current slot.
# The window is split into 24-hour slots from its start, and a slot's weekday is
# the weekday of its start time. A weekend slot uses the budget of the next
# weekday slot (Monday).
weekly_budget() {
    [ -z "$1" ] && return
    local w s i budget=0
    w=$(date -r "$1" +%u 2>/dev/null || date -d @"$1" +%u) # weekday of the first slot = reset weekday
    s=$(( (now - $1 + 7 * 86400) / 86400 ))  # index of the current slot
    for ((i = 0; i < 7; i++)); do
        (( (w - 1 + i) % 7 < 5 )) || continue
        budget=$(( budget + 20 ))
        (( i >= s )) && break
    done
    echo "$budget"
}

# ===== Extract all fields in one jq pass (one per line; empties preserved) =====
{
    IFS= read -r model
    IFS= read -r effort
    IFS= read -r agent
    IFS= read -r used
    IFS= read -r rl5
    IFS= read -r rl5_reset
    IFS= read -r rl7
    IFS= read -r rl7_reset
    IFS= read -r cache_read
    IFS= read -r cache_create
    IFS= read -r cwd
    IFS= read -r cost_usd
    IFS= read -r session_id
} < <(
    jq -r <<<"$input" '
        [ .model.display_name, .effort.level, .agent.name,
          .context_window.used_percentage,
          .rate_limits.five_hour.used_percentage,  .rate_limits.five_hour.resets_at,
          .rate_limits.seven_day.used_percentage,  .rate_limits.seven_day.resets_at,
          .context_window.current_usage.cache_read_input_tokens,
          .context_window.current_usage.cache_creation_input_tokens,
          (.workspace.current_dir // .cwd),
          .cost.total_cost_usd, .session_id
        ] | map(. // "") | .[]'
)

now=$(date +%s)
budget=$(weekly_budget "$rl7_reset")

# "Claude Opus 4.7 (1M context)" -> "Opus 4.7 (1M)"
model="${model#Claude }"
model="${model/ context/}"

model_effort="${model}${effort:+${model:+ }$effort}"

# ===== Save the model, effort and usage for claude-reader.el =====
# No other file has a change made in the model picker until the next reply.

# save <file> <line>: write only a changed line
save() {
    local saved=""
    [ -e "$1" ] && IFS= read -r saved < "$1"
    [ "$saved" = "$2" ] || printf '%s\n' "$2" > "$1"
}

# rounded percentage, or "-" if unknown
pct() { [ -n "$1" ] && printf '%.0f' "$1" || printf -- '-'; }

if [ -n "$session_id" ] && [ -n "$model" ]; then
    reader_dir="$HOME/.cache/claude-reader"
    reader_file="$reader_dir/$session_id"
    if [ ! -e "$reader_file" ]; then
        mkdir -p "$reader_dir"
        find "$reader_dir" -type f -mtime +30 -delete
    fi
    save "$reader_file" "$model_effort"
    # CONTEXT 5H 5H-RESET 7D 7D-RESET 7D-BUDGET
    save "$reader_file.usage" \
         "$(pct "$used") $(pct "$rl5") ${rl5_reset:--} $(pct "$rl7") ${rl7_reset:--} ${budget:--}"
fi

# ===== Assemble =====
out=""

# Git: project dir + branch
branch=""
[ -n "$cwd" ] && branch=$(git -C "$cwd" --no-optional-locks symbolic-ref --short HEAD 2>/dev/null)
if [ -n "$branch" ]; then
    proj=$(git -C "$cwd" --no-optional-locks rev-parse --show-toplevel 2>/dev/null)
    # Dirty markers (as in git-prompt.sh): * unstaged, + staged, % untracked
    dirty=""
    git -C "$cwd" --no-optional-locks diff --no-ext-diff --quiet          || dirty+="*"
    git -C "$cwd" --no-optional-locks diff --no-ext-diff --cached --quiet || dirty+="+"
    git -C "$cwd" --no-optional-locks ls-files --others --exclude-standard --directory \
        --no-empty-directory --error-unmatch -- ':/*' >/dev/null 2>&1    && dirty+="%"
    add "${i_folder} ${proj##*/} ${i_branch} ${branch}${dirty:+${orange}${dirty}${cyan}}"
elif [ -n "$cwd" ]; then
    add "${i_folder} ${cwd##*/}"
fi

# Model block — model + effort + agent + context%, grouped as one unit
mblock="$model_effort"
[ -n "$agent" ]  && mblock+="${mblock:+ }agent:${agent}"
if [ -n "$used" ]; then
    printf -v ctx_pct "%.0f" "$used"
    ctx_color=$(ramp "$ctx_pct" "$cyan" "$orange" "$red")
    mblock+="${mblock:+ }$(make_bar "$ctx_pct" "$ctx_color") ${ctx_color}${ctx_pct}%${cyan}"
fi
[ -n "$mblock" ] && add "$mblock"

# Rate limits — 5h window + 7d window, grouped as one unit
rlblock=$(render_rl "$rl5" "$rl5_reset" fmt_hours)
rl7_text=$(render_rl "$rl7" "$rl7_reset" fmt_days_hours "$budget")
[ -n "$rl7_text" ] && rlblock+="${rlblock:+ }$rl7_text"
[ -n "$rlblock" ] && add "$rlblock"

# Cache hit rate
# cache_total=$(( ${cache_read:-0} + ${cache_create:-0} ))
# if [ "$cache_total" -gt 0 ]; then
#     hit_pct=$(( cache_read * 100 / cache_total ))
#     cache_color=$(ramp "$hit_pct" "$orange" "$cyan" "$green")
#     add "cache ${cache_color}${hit_pct}%${cyan}"
# fi

# Total session cost
# [ -n "$cost_usd" ] && add "$(printf '$%.2f' "$cost_usd")"

printf "%b\n" "${cyan}${out}${reset}"
