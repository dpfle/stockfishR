#!/usr/bin/env bash
# Build the pkgdown website locally, to preview it before publishing.
#
# Usage (from anywhere; the script finds the repo root itself):
#
#   ./build_site.sh              build the whole site into docs/ and open it
#   ./build_site.sh reference    rebuild only the help pages (Reference)
#   ./build_site.sh articles     rebuild only the vignettes (Articles)
#   ./build_site.sh home         rebuild only the home page (from README.md)
#   ./build_site.sh open         open the last build without rebuilding
#   ./build_site.sh help         show this help
#
# Add --no-open to any build to skip opening the browser.
#
# Needs R with pkgdown installed, and pandoc. If pandoc isn't on the PATH,
# the copy bundled with RStudio (or Quarto) is used when one is found.
# Help-page examples run only when a Stockfish engine is found (see
# ?stockfish_path); without one they show code but no output.
#
# docs/ is gitignored. The published site is built separately, by the
# manual-only `pkgdown` workflow (Actions tab > pkgdown > Run workflow).
# Everything printed is also saved to dev/build_site.log (gitignored),
# overwritten on each run.

set -euo pipefail

# Run from the repo root, wherever the script is called from
cd "$(dirname "${BASH_SOURCE[0]}")"

cmd="all"
open_site=true
for arg in "$@"; do
  case "$arg" in
    --no-open) open_site=false ;;
    *)         cmd="$arg" ;;
  esac
done

log="dev/build_site.log"

# Find pandoc for R Markdown. rmarkdown looks on the PATH and in the
# directory named by RSTUDIO_PANDOC; outside RStudio the latter is unset, so
# point it at RStudio's (or Quarto's) bundled pandoc if there is no system one.
find_pandoc() {
  if command -v pandoc > /dev/null; then
    return 0
  fi
  if [[ -n "${RSTUDIO_PANDOC:-}" && -x "$RSTUDIO_PANDOC/pandoc" ]]; then
    return 0
  fi
  local dir
  for dir in \
    /usr/lib/rstudio/resources/app/bin/quarto/bin/tools/x86_64 \
    /usr/lib/rstudio/resources/app/bin/quarto/bin/tools \
    /usr/lib/rstudio/bin/quarto/bin/tools/x86_64 \
    /usr/lib/rstudio/bin/quarto/bin/tools \
    /usr/lib/rstudio/bin/pandoc \
    /opt/quarto/bin/tools/x86_64 \
    /opt/quarto/bin/tools; do
    if [[ -x "$dir/pandoc" ]]; then
      export RSTUDIO_PANDOC="$dir"
      echo "Using pandoc from $dir"
      return 0
    fi
  done
  cat >&2 <<'MSG'
pandoc not found. Install it with

  sudo apt install pandoc

or set RSTUDIO_PANDOC to the folder that holds RStudio's pandoc.
MSG
  return 1
}

open_docs() {
  local page="docs/index.html"
  if [[ ! -f "$page" ]]; then
    echo "No site built yet (run ./build_site.sh)" >&2
    return 1
  fi
  if [[ "$open_site" != true ]]; then
    echo "Site built: $page"
  elif command -v xdg-open > /dev/null; then
    xdg-open "$page" > /dev/null 2>&1 &
  else
    echo "Site built: open $page in a browser"
  fi
}

r() {
  Rscript -e "$1"
}

# preview = FALSE everywhere: the script opens the site itself (or not)
run() {
  case "$cmd" in
    all)
      find_pandoc
      r 'pkgdown::build_site(preview = FALSE)'
      open_docs
      ;;
    reference | ref)
      r 'pkgdown::build_reference(preview = FALSE)'
      open_docs
      ;;
    articles | vignettes)
      find_pandoc
      r 'pkgdown::build_articles(preview = FALSE)'
      open_docs
      ;;
    home | readme)
      find_pandoc
      r 'pkgdown::build_home(preview = FALSE)'
      open_docs
      ;;
    open)
      open_site=true
      open_docs
      ;;
    help | -h | --help)
      sed -n '2,23p' "$0" | sed 's/^# \{0,1\}//'
      ;;
    *)
      echo "Unknown command: $cmd (try ./build_site.sh help)" >&2
      exit 1
      ;;
  esac
}

# Save everything printed to the log too, and keep the build's exit status
if [[ -z "${BUILD_SITE_INNER:-}" && "$cmd" != help && "$cmd" != open ]]; then
  mkdir -p dev
  status=0
  BUILD_SITE_INNER=1 ./build_site.sh "$@" 2>&1 | tee "$log" || status=$?
  sed -i "1i # ./build_site.sh $* ($(date '+%Y-%m-%d %H:%M:%S'), exit $status)" "$log"
  exit "$status"
fi

run
