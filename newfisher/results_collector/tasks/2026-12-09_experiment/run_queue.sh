#!/bin/bash
# Runs FitSpectrum in the folders listed in fit_queue.txt, one after another (never in parallel).
# The queue file is re-read after every fit, so folders can be appended while it runs.
# A folder is skipped when its fit_log.txt already has an "end" line.
cd "$(dirname "$0")"
while :; do
    next=""
    while IFS= read -r d; do
        d="${d%%#*}"; d="$(echo "$d" | tr -d '\r' | xargs)"
        [ -z "$d" ] && continue
        if [ -f "$d/fit_log.txt" ] && grep -q "  end$" "$d/fit_log.txt"; then continue; fi
        next="$d"; break
    done < fit_queue.txt
    [ -z "$next" ] && break
    echo "$(date '+%F %T') start $next"
    (cd "$next" && ./FitSpectrum.exe < /dev/null > /dev/null 2>&1)
    echo "$(date '+%F %T') done  $next exit=$?"
    if ! grep -q "  end$" "$next/fit_log.txt" 2>/dev/null; then echo "no end line in $next/fit_log.txt, stopping"; break; fi
done
echo "queue finished"
