# Precompute the vignettes.
#
# The vignettes need a running Stockfish engine, which CRAN-style builds and
# CI machines don't have. So their sources live in vignettes/*.Rmd.orig and
# are knitted here, on a machine with an engine, into vignettes/*.Rmd: plain
# R Markdown with the code and its output already written in, plus the
# figures in vignettes/figures/. Building the package then only renders
# those, with no engine needed.
#
# Edit the .Rmd.orig files, never the .Rmd files, then rerun this script
# from the repo root and commit both:
#
#   Rscript dev/precompute-vignettes.R              # all vignettes
#   Rscript dev/precompute-vignettes.R game-review  # only these
#
# Needs the installed package (./test_fish.sh install), an engine, knitr and
# ggplot2. Outputs depend on the Stockfish version; the vignettes name the
# one used.

args <- commandArgs(trailingOnly = TRUE)

old_wd <- setwd("vignettes")
on.exit(setwd(old_wd), add = TRUE)

sources <- list.files(pattern = "\\.Rmd\\.orig$")
if (length(args)) sources <- sources[sub("\\.Rmd\\.orig$", "", sources) %in% args]
if (!length(sources)) stop("No vignette sources matched.")

# Searches print no progress bars outside interactive sessions anyway; this
# keeps it so if the script is sourced interactively.
options(stockfishR.progress = FALSE, width = 80)

for (src in sources) {
  out <- sub("\\.orig$", "", src)
  message("Knitting ", src)

  # A fresh shared engine per vignette, so each starts from the same state
  stockfishR::sf_set_default(NULL)
  unlink(Sys.glob(file.path("figures", paste0(sub("\\.Rmd$", "", out), "-*"))))

  knitr::knit(src, out, envir = new.env(), quiet = TRUE)

  # Say where the file comes from, just after the YAML header
  lines <- readLines(out)
  end   <- which(lines == "---")[2]
  note  <- paste0(
    "<!-- Generated from ", src, " by dev/precompute-vignettes.R. ",
    "Edit that file, not this one. -->"
  )
  writeLines(append(lines, c("", note), after = end), out)
}

stockfishR::sf_set_default(NULL)
