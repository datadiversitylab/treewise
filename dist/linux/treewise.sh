#!/bin/bash
# Linux launcher. Double-click it, or run it from a terminal.

cd "$(dirname "$0")" || exit 1

RSCRIPT="$(command -v Rscript 2>/dev/null)"
if [ -z "$RSCRIPT" ]; then
  for candidate in /usr/lib/R/bin/Rscript /usr/local/lib/R/bin/Rscript /opt/R/*/bin/Rscript; do
    if [ -x "$candidate" ]; then RSCRIPT="$candidate"; break; fi
  done
fi

if [ -z "$RSCRIPT" ]; then
  message="R was not found. Install it with your package manager, or from cloud.r-project.org"
  if command -v zenity >/dev/null 2>&1; then
    zenity --error --text="$message"
  else
    echo "$message"
    read -r -p "Press enter to close "
  fi
  exit 1
fi

echo "Starting Treewise. Leave this window open while you use it."
"$RSCRIPT" launch.R
