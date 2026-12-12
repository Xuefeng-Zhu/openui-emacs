#!/bin/sh
# Exercise a real Make recipe with a disposable stand-in for Emacs.
set -eu
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
cat > "$tmp/emacs" <<'PROBE'
case "$PROBE" in
    stderr) echo 'SCRIPT ERROR: probe' >&2 ;;
    stdout) echo 'ERROR: probe' ;;
    silent) exit 7 ;;
    warning) echo 'WARNING: probe' ;;
esac
PROBE

failed=0
for probe in stderr stdout silent warning; do
    status=0
    PROBE=$probe make -s conformance EMACS="sh $tmp/emacs" >"$tmp/log" 2>&1 || status=$?
    if [ "$probe" = warning ]; then
        [ "$status" -eq 0 ] && grep -q 'WARNING: probe' "$tmp/log" && continue
    elif [ "$status" -ne 0 ]; then
        continue
    fi
    echo "Unexpected result for $probe (make exited $status)" >&2
    cat "$tmp/log" >&2
    failed=1
done
exit "$failed"
