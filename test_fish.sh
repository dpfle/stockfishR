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
#   ./test_fish.sh help            show this help
#
# Needs R with devtools installed. Tests that need an engine skip
# themselves when none is found (see ?stockfish_path).

set -euo pipefail

# Run from the repo root, wherever the script is called from
cd "$(dirname "${BASH_SOURCE[0]}")"

# Run one R expression, failing the script if R fails
r() {
  Rscript -e "$1"
}

cmd="${1:-all}"
filter="${2:-}"

case "$cmd" in
  all)
    r 'devtools::document(); devtools::install(upgrade = "never"); devtools::test()'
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
    r 'devtools::document(); devtools::install(upgrade = "never")'
    ;;
  check)
    r 'devtools::check(document = TRUE, error_on = "warning")'
    ;;
  download)
    # Opt-in test that really downloads an engine from GitHub releases
    STOCKFISHR_TEST_DOWNLOAD=true r "devtools::test(filter = 'install')"
    ;;
  help | -h | --help)
    sed -n '2,17p' "$0" | sed 's/^# \{0,1\}//'
    ;;
  *)
    echo "Unknown command: $cmd (try ./test_fish.sh help)" >&2
    exit 1
    ;;
esac
