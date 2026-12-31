#!/usr/bin/env bash
#Render the article and its executive summary. Each is
#saved as a web page, which is then printed to PDF, so the two always match.
#  bash render_report.sh                 both
#  bash render_report.sh index           only the article
#  bash render_report.sh summary         only the summary
#Needs Quarto, plus Microsoft Edge or Google Chrome.
set -euo pipefail
cd "$(dirname "$0")"
pages=""
for a in "$@"; do
  case "$a" in
    index|summary) pages="$pages $a" ;;
    *) echo "Use: bash render_report.sh [index|summary]"; exit 1 ;;
  esac
done

#PDF name for each page (the pages link to these)
pdf_name() {
  case "$1" in
    index)   echo same-race-teachers-stem-grades ;;
    summary) echo same-race-teachers-stem-grades-summary ;;
  esac
}

#print a rendered page to PDF
print_pdf() {
  local root pdf profile started b browser=""
  for b in "${BROWSER_PATH:-}" "/c/Program Files (x86)/Microsoft/Edge/Application/msedge.exe" \
           "/c/Program Files/Google/Chrome/Application/chrome.exe" "$(command -v google-chrome || true)"; do
    [ -n "$b" ] && [ -x "$b" ] && browser="$b" && break
  done
  [ -n "$browser" ] || { echo "No Edge or Chrome found: set BROWSER_PATH"; exit 1; }
  root="$(pwd -W 2>/dev/null || pwd)"
  pdf="$root/$(pdf_name "$1").pdf"; profile="$(mktemp -d)"; started="$(mktemp)"
  #the browser sometimes stays open after it has saved the file, so stop it after
  #40 seconds and check the PDF itself
  timeout -k 5 40 "$browser" --headless --disable-gpu \
    --user-data-dir="$(cygpath -m "$profile" 2>/dev/null || echo "$profile")" \
    --no-pdf-header-footer --virtual-time-budget=10000 \
    --print-to-pdf="$pdf" "file:///${root#/}/$1.html" >/dev/null 2>&1 || true
  [ "$pdf" -nt "$started" ] || { echo "The PDF was not created"; exit 1; }
  rm -rf "$profile" "$started" 2>/dev/null || true
  echo "PDF created: $pdf"
}

for p in ${pages:-index summary}; do
  quarto render "$p.qmd"
  print_pdf "$p"
done
