#!/usr/bin/env bash
# Runs every test of the project with one command, from any folder:
#   bash tests/run_all.sh            all R scripts, the syntax of the JavaScript files and the browser checks
#   bash tests/run_all.sh --r-only   without the browser checks (reported as not run)
# The tests run on a copy, because one script writes tests/holdout_results.csv. The exit code is 0 only when every test
# ran and passed. A missing program or package is an error, never a skipped test.
# Settings: RSCRIPT (program name), PP_JOBS (R scripts at the same time, 3), PP_TIMEOUT (seconds per script, 600).
set -u
here=$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)
rscript=${RSCRIPT:-Rscript}
limit=${PP_TIMEOUT:-600}
export OPENBLAS_NUM_THREADS=1

limited() { # limited SECONDS command...: stops a command that hangs, where the system has such a program
  local seconds=$1; shift
  if command -v timeout >/dev/null 2>&1; then timeout -k 10 "$seconds" "$@"
  elif command -v gtimeout >/dev/null 2>&1; then gtimeout -k 10 "$seconds" "$@"
  else "$@"; fi
}

# One R script of the copy. Called again through xargs below.
if [ "${1:-}" = "--one" ]; then
  name=$(basename "$2" .R); log="$3/$name.log"; started=$SECONDS
  limited "$limit" "$rscript" --vanilla "$2" >"$log" 2>&1
  code=$?
  checks=$(grep -c '^PASS' "$log")
  if [ "$code" -eq 0 ]; then
    printf 'OK    %-28s %4d checks, %d s\n' "$name" "$checks" $((SECONDS - started))
  else
    [ "$code" -eq 124 ] && reason="stopped after $limit seconds" || reason="exit code $code"
    printf 'FAIL  %-28s %s\n%s\n' "$name" "$reason" "$(grep '^FAIL\|^Error' "$log" | head -n 20; echo "  Last lines of $log:"; tail -n 15 "$log")"
    touch "$3/$name.failed"
  fi
  exit 0
fi

only_r=no
[ "${1:-}" = "--r-only" ] && only_r=yes
logs=$(mktemp -d) || exit 2
copy=$(mktemp -d) || exit 2
trap 'rm -rf "$copy"' EXIT
echo "Logs: $logs"

# ---- what the tests need
missing=0
need() { echo "MISSING  $1"; missing=1; }
if command -v "$rscript" >/dev/null 2>&1; then
  "$rscript" --vanilla -e '
    needed <- c("shiny", "DT", "readxl", "ggplot2", "forecast", "lpSolve", "writexl", "htmltools", "quadprog")
    missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
    cat(R.version.string, "\n"); for (name in setdiff(needed, missing)) cat(" ", name, format(utils::packageVersion(name)), "\n")
    if (length(missing)) { cat("Missing R packages:", paste(missing, collapse = ", "), "\n"); quit(status = 1) }' 2>&1 | tee "$logs/versions.txt"
  [ "${PIPESTATUS[0]}" -eq 0 ] || need "R packages, see the list above. README.md, Run locally, has the install command."
else need "Rscript. Install R or set RSCRIPT to the full path of the program."; fi
if command -v node >/dev/null 2>&1; then
  node --version | tee -a "$logs/versions.txt"
  if [ "$only_r" = no ] && ! (cd "$here/browser" && node -e 'require("playwright")') >/dev/null 2>&1; then
    need "Playwright. Run: cd tests/browser && npm install && npx playwright install chromium"
  fi
else need "Node.js, for the JavaScript syntax and the browser checks"; fi
# The original scripts of the project must still be there, so that a deleted test is noticed.
for name in aggregate_methods facilities facility_course facility_files facility_integration holt_winters integration \
            inventory inventory_course inventory_integration shared_files tests; do
  [ -f "$here/run_$name.R" ] || need "tests/run_$name.R"
done
[ "$missing" -eq 0 ] || { echo "Nothing was tested."; exit 2; }

# ---- R scripts and JavaScript syntax
(cd "$here/.." && tar -cf - --exclude=.git --exclude=node_modules --exclude=rsconnect .) | tar -xf - -C "$copy" || exit 2
scripts=$(ls "$copy"/tests/run_*.R)
count=$(printf '%s\n' "$scripts" | wc -l | tr -d ' ')
printf '%s\n' "$scripts" | xargs -P "${PP_JOBS:-3}" -I{} bash "$here/run_all.sh" --one {} "$logs"
failed=$(ls "$logs"/*.failed 2>/dev/null | wc -l | tr -d ' ')
checks=$(cat "$logs"/run_*.log | grep -c '^PASS')
ran=$(ls "$logs"/run_*.log 2>/dev/null | wc -l | tr -d ' ')
[ "$ran" -eq "$count" ] || { echo "FAIL  only $ran of $count R scripts ran"; failed=$((failed + 1)); }
for file in app-shell.js facility-tables.js; do
  if node --check "$copy/www/$file"; then echo "OK    www/$file"; else echo "FAIL  www/$file"; failed=$((failed + 1)); fi
done

# ---- browser
if [ "$only_r" = yes ]; then browser="not run (--r-only)"
else
  limited 900 env RSCRIPT="$rscript" PP_APP_DIR="$copy" node "$here/browser/findings.test.js" | tee "$logs/browser.log"
  [ "${PIPESTATUS[0]}" -eq 0 ] || failed=$((failed + 1))
  browser="$(grep -c '^PASS' "$logs/browser.log") passed, $(grep -c '^FAIL' "$logs/browser.log") failed"
fi
echo
echo "R scripts: $count. R checks passed: $checks. Browser checks: $browser. Failed parts: $failed."
[ "$failed" -eq 0 ]
