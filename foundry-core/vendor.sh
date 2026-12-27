#!/bin/bash
# Copies Foundry's files into this folder.
#   vendor.sh FOUNDRY          copy from a Foundry checkout at the commit of UPSTREAM, then apply patches/
#   vendor.sh --check FOUNDRY  prove that the files here are exactly copy plus patches
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
check=no
if [ "${1:-}" = --check ]; then check=yes; shift; fi
foundry=${1:?usage: vendor.sh [--check] FOUNDRY_CHECKOUT}
commit=$(sed -n 's/^commit: //p' "$here/UPSTREAM")
[ "$(git -C "$foundry" rev-parse HEAD)" = "$commit" ] || { echo "$foundry is not at $commit"; exit 1; }

out=$(mktemp -d)
trap 'rm -rf "$out"' EXIT

# whole FROM TO: the file as it is. The text comes from the commit, not from the working files.
whole() { mkdir -p "$(dirname "$out/$2")"; git -C "$foundry" show "$commit:$1" > "$out/$2"; }
# part FROM TO LINES: only these lines of it, as `sed -n` names them
part() { mkdir -p "$(dirname "$out/$2")"; git -C "$foundry" show "$commit:$1" | sed -n "$3" > "$out/$2"; }

copy_all() {
    local fuzz=crates/evm/fuzz/src file
    for file in $(git -C "$foundry" ls-tree -r --name-only "$commit" $fuzz/); do
        whole "$file" "fuzz/src/${file#$fuzz/}"
    done
    # Without the part that reads the literals of the source with the Solar compiler.
    part $fuzz/strategies/literals.rs fuzz/src/strategies/literals.rs '1,5p;16,21p;25,98p;120,129p'
    whole crates/evm/coverage/src/edge.rs shim/src/edge.rs
    whole crates/config/src/fuzz.rs shim/src/fuzz.rs
    whole crates/config/src/invariant.rs shim/src/invariant.rs
    whole crates/evm/core/src/bytecode.rs shim/src/bytecode.rs
    whole crates/evm/core/src/eip2935.rs shim/src/eip2935.rs
    # The two limits and two record types, without the opcodes of instrumented builds.
    part crates/evm/core/src/edgecov.rs shim/src/edgecov.rs '15p;35,65p'
    local executors=crates/evm/evm/src/executors
    whole $executors/invariant/snapshot.rs core/src/snapshot.rs
    whole $executors/fuzz/input_to_state.rs core/src/solve.rs
    # The function `comparison_result`.
    part $executors/fuzz/frontier.rs core/src/frontier.rs '458,470p'
}

copy_all
shopt -s nullglob
for change in "$here"/patches/*.patch; do
    patch --quiet --no-backup-if-mismatch -p1 -d "$out" < "$change"
done

if [ $check = no ]; then
    cp -r "$out"/* "$here"/
    echo "copied"
    exit
fi
bad=0
for file in $(cd "$out" && find . -type f); do
    cmp -s "$out/$file" "$here/$file" || { echo "differs: $file"; bad=1; }
done
# A file under fuzz/src that Foundry does not have would be ours: there should be none.
for file in $(cd "$here" && find ./fuzz/src -type f); do
    [ -f "$out/$file" ] || { echo "not from Foundry: $file"; bad=1; }
done
[ $bad = 0 ] && echo "equal: copy of $commit plus patches"
exit $bad
