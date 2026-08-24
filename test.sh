#!/usr/bin/env bash
set -euo pipefail

session=$1
file=$2

send() {
    zmx send "$session" "$1" >/dev/null 2>&1
}

wait_for() {
    until zmx history "$session" 2>/dev/null | grep -Fq "$1"; do
        sleep 0.01
    done
}

zmx run "$session" -d bash -c "
    stty rows 12 cols 48
    export HELIX_STEEL_CONFIG=$PWD/.helix-dev
    exec hx $file
" >/dev/null

wait_for 'b1cdef'

send '/0c'
send 'i<|'
send ''
send 'a|>'

wait_for '|>'

zmx history "$session"
zmx kill "$session" >/dev/null
