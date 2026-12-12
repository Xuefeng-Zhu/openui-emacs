#!/bin/sh
# Keep the two streams separate so a partial line cannot hide a diagnostic.
set -eu
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
status=0
"$@" >"$tmp/out" 2>"$tmp/err" || status=$?
cat "$tmp/out"
cat "$tmp/err" >&2
[ "$status" -eq 0 ] || exit "$status"

# grep returns 1 for clean output.  Fail closed on a read error.
if grep -Eiq '(^|[[:space:]])(script[[:space:]]+)?error:|^Debugger entered--Lisp error' "$tmp/out" "$tmp/err"; then
    exit 1
else
    [ "$?" -eq 1 ]
fi
