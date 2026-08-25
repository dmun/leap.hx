#!/usr/bin/env bash
set -euo pipefail

session=${1:?usage: ./test.sh SESSION FILE [CASE_SCRIPT]}
file=${2:?usage: ./test.sh SESSION FILE [CASE_SCRIPT]}
test_root=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
case_script=${3:-$test_root/tests/cases/cursor-marker.sh}
printf -v quoted_file '%q' "$file"
printf -v quoted_config '%q' "$test_root/.helix-dev"

cleanup() {
    zmx kill "$session" >/dev/null 2>&1 || true
}

trap cleanup EXIT

send() {
    zmx send "$session" "$1" >/dev/null 2>&1
    # zmx sends are fire-and-forget. Give Helix one event-loop turn before the
    # next key so a command can push or close its component deterministically.
    sleep 0.02
}

wait_for() {
    local expected=$1
    local attempt

    for ((attempt = 0; attempt < 500; attempt++)); do
        if zmx history "$session" 2>/dev/null | grep -Fq "$expected"; then
            return 0
        fi
        sleep 0.01
    done

    echo "timed out waiting for: $expected" >&2
    zmx history "$session" 2>/dev/null >&2 || true
    exit 1
}

refute() {
    local unexpected=$1

    if zmx history "$session" 2>/dev/null | grep -Fq "$unexpected"; then
        echo "unexpected terminal text: $unexpected" >&2
        zmx history "$session" 2>/dev/null >&2 || true
        exit 1
    fi
}

settle() {
    sleep 0.05
}

zmx run "$session" -d bash -c "
    stty rows 12 cols 48
    export HELIX_STEEL_CONFIG=$quoted_config
    hx $quoted_file
    hx_status=\$?
    printf '\\r\\n[hx exited: %s]\\r\\n' \"\$hx_status\"
    sleep 30
" >/dev/null

wait_for ' NOR '

# Case files are small shell snippets which use send, wait_for, refute, and
# settle. Keeping the interaction here gives every case the same bounded waits
# and cleanup behavior.
source "$case_script"

zmx history "$session"
printf '\n'
