#!/bin/sh
# Offline CLI regression checks. Run through `stack exec -- sh test/update-cli.sh`.
set -eu
client=${1:-tldr}
root=$(mktemp -d)
trap 'rm -rf "$root"' EXIT HUP INT TERM
export XDG_DATA_HOME="$root/data"
export LANG=C
# Force a transport failure without contacting a public server.
export https_proxy=http://127.0.0.1:1
export HTTPS_PROXY="$https_proxy"
export http_proxy="$https_proxy"
export HTTP_PROXY="$https_proxy"
export no_proxy=
export NO_PROXY=
mkdir -p "$XDG_DATA_HOME/tldr/pages/common"
page="$XDG_DATA_HOME/tldr/pages/common/fixture.md"
printf '# fixture\n\n> Offline fixture.\n\n- Print a marker:\n\n`echo CACHE_SURVIVED`\n' > "$page"

if "$client" --update > "$root/out" 2> "$root/err"; then
  echo 'manual update unexpectedly succeeded' >&2
  exit 1
fi
grep -q 'Could not update tldr pages:' "$root/err"
test -f "$page"

"$client" --auto-update-interval 0 fixture > "$root/out" 2> "$root/err"
grep -q CACHE_SURVIVED "$root/out"
grep -q 'using existing cache' "$root/err"

export XDG_DATA_HOME="$root/empty"
if "$client" fixture > "$root/out" 2> "$root/err"; then
  echo 'first-run lookup unexpectedly succeeded without a cache' >&2
  exit 1
fi
grep -q 'Could not update tldr pages:' "$root/err"
test ! -d "$XDG_DATA_HOME/tldr"
echo 'Offline CLI update checks passed'
