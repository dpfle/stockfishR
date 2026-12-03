#!/usr/bin/env bash
# Dev shortcuts for building and testing stockfishR.
#
# Usage (from anywhere; the script finds the repo root itself):
#
#   ./test_fish.sh                 document, install, then run the tests
#   ./test_fish.sh test            run the tests against the source (load_all)
#   ./test_fish.sh test review     run only test files matching "review"
#   ./test_fish.sh document        regenerate man/ and NAMESPACE (roxygen)
#   ./test_fish.sh install         document, then install the package
#   ./test_fish.sh check           full R CMD check (as CI runs it)
#   ./test_fish.sh download        test install_stockfish() with real downloads
#   ./test_fish.sh vignettes [names]  install, then precompute the vignettes
#                                  (all, or only those named, e.g. game-review)
#   ./test_fish.sh help            show this help
#
# Needs R with devtools installed. Tests that need an engine skip
# themselves when none is found (see ?stockfish_path).
#
# Everything printed (stdout and stderr) is also saved to dev/test_fish.log,
# overwritten on each run, so the last run's output can be shared without
# copy-pasting from the terminal. The log is gitignored.

set -euo pipefail

# Run from the repo root, wherever the script is called from
cd "$(dirname "${BASH_SOURCE[0]}")"

# Run one R expression, failing the script if R fails
r() {
  Rscript -e "$1"
}

cmd="${1:-all}"
filter="${2:-}"
log="dev/test_fish.log"

run() {
  case "$cmd" in
    all)
      r 'devtools::document(); devtools::install(upgrade = FALSE); devtools::test()'
      ;;
    test)
      if [[ -n "$filter" ]]; then
        r "devtools::test(filter = '$filter')"
      else
        r 'devtools::test()'
      fi
      ;;
    document | doc)
      r 'devtools::document()'
      ;;
    install)
      r 'devtools::document(); devtools::install(upgrade = FALSE)'
      ;;
    check)
      r 'devtools::check(document = TRUE, error_on = "warning")'
      ;;
    download)
      # Opt-in test that really downloads an engine from GitHub releases
      STOCKFISHR_TEST_DOWNLOAD=true r "devtools::test(filter = 'install')"
      ;;
    vignettes | vignette)
      # Knit vignettes/*.Rmd.orig into vignettes/*.Rmd with an engine; see
      # dev/precompute-vignettes.R
      r 'devtools::document(); devtools::install(upgrade = FALSE)'
      shift || true
      Rscript dev/precompute-vignettes.R "$@"
      ;;
    help | -h | --help)
      sed -n '2,22p' "$0" | sed 's/^# \{0,1\}//'
      ;;
    *)
      echo "Unknown command: $cmd (try ./test_fish.sh help)" >&2
      exit 1
      ;;
  esac
}

# Tidy a raw terminal recording into plain text: drop colour and cursor
# codes, and keep only the final state of lines that were redrawn in place
# (testthat's progress spinner, cli's status lines)
clean_log() {
  perl -0777 -i -pe '
    s/\r+\n/\n/g;                                  # CRLF from the terminal
    s/\e\[[0-9;?]*[ -\/]*[@-~]//g;                 # colour/cursor codes
    s/\e\][^\a\e]*(?:\a|\e\\)//g;                  # terminal title/links
    s/^[^\n]*\r//mg;                               # keep last redraw only
    s/[ \t]+$//mg;                                 # trailing padding
    s/^Script (?:started|done) on [^\n]*\n//mg;    # script(1) header/footer
    s/\n+\z/\n/;                                   # trailing blank lines
  ' "$1"
}

# Run the command and save everything it prints to the log. `script` gives
# R a real terminal, so the output looks exactly as it would without
# logging (colours, spinners redrawn in place); a plain pipe through tee
# would make R fall back to line-by-line output. It reruns this script with
# TEST_FISH_INNER set, which does the actual work below. -e passes on the
# command's exit status, so a failing test run still fails the script.
if [[ -z "${TEST_FISH_INNER:-}" ]]; then
  mkdir -p dev
  status=0
  if [[ -t 1 ]] && command -v script > /dev/null; then
    TEST_FISH_INNER=1 script -qefc "$(printf '%q ' ./test_fish.sh "$@")" "$log" \
      || status=$?
  else
    # Not in a terminal (or no `script`): nothing to redraw, so tee is fine
    TEST_FISH_INNER=1 ./test_fish.sh "$@" 2>&1 | tee "$log" || status=$?
  fi
  clean_log "$log"
  sed -i "1i # ./test_fish.sh $* ($(date '+%Y-%m-%d %H:%M:%S'), exit $status)" "$log"
  exit "$status"
fi

run "$@"
