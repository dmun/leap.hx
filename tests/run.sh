#!/usr/bin/env bash
set -euo pipefail

root=$(cd "$(dirname "$0")/.." && pwd)
fixture="$root/.helix-dev/test_case.txt"

for name in \
    leap-nearest \
    leap-label \
    leap-repeat \
    leap-no-match \
    leap-cancel \
    leap-invalid-fallthrough \
    repeat-survives-failure \
    sneak \
    clever-f \
    flash
do
    echo "==> $name"
    "$root/test.sh" "hx-$name" "$fixture" "$root/tests/cases/$name.sh"
done

echo '==> leap-backward'
"$root/test.sh" hx-leap-backward "$fixture" \
    "$root/tests/cases/leap-backward.sh"

echo '==> leap-static-branches'
"$root/test.sh" hx-leap-static-branches \
    "$root/.helix-dev/test_branches.txt" \
    "$root/tests/cases/leap-static-branches.sh"

echo '==> leap-smart-case'
"$root/test.sh" hx-leap-smart-case \
    "$root/.helix-dev/test_case_sensitive.txt" \
    "$root/tests/cases/leap-smart-case.sh"
