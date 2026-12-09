# Downloading Stockfish from its official GitHub releases.
#
# The package never bundles the engine (it's GPL-3 and platform specific);
# install_stockfish() fetches an official build for this machine instead.
# The steps:
#
#   1. Work out the platform: OS, CPU architecture and, where we can tell,
#      the CPU's instruction-set extensions (AVX2, BMI2, AVX-512, ...).
#   2. Get the names of the release's assets, from the GitHub API. If the API
#      can't be reached (offline mirrors, rate limits, firewalls), fall back
#      to the names official releases are known to use.
#   3. Rank the assets that fit this platform, best first. Since Stockfish
#      19 there are "universal" builds that pick the instruction set at run
#      time, which always come first; older releases have one build per
#      instruction set, and we take the fastest the CPU supports.
#   4. Download the best one, unpack it and run it (a short search) to check
#      it works on this CPU. If it doesn't, or the download fails, try the
#      next.
#   5. Install it as <engines dir>/stockfish-<version>/stockfish(.exe), where
#      stockfish_path() and so sf_default() find it.
#
# Network access goes through three small functions (sf_download(),
# sf_fetch_text(), sf_latest_tag()) so that tests can replace them.

stockfish_repo <- "official-stockfish/Stockfish"

# The oldest release with official builds attached on GitHub (sf_16).
min_install_version <- "16"

#' Install Stockfish from its official releases
#'
#' @description
#' Downloads an official Stockfish build for this computer from
#' <https://github.com/official-stockfish/Stockfish/releases> and installs
#' it under [stockfish_engines_dir()], where [stockfish_path()] (and so
#' [sf_default()] and `Stockfish$new()`) find it. Versions are kept side by
#' side; the newest is used unless you ask for one with
#' `stockfish_path(version = ...)`.
#'
#' The build is chosen for the operating system (Linux, macOS, Windows), the
#' CPU architecture (x86-64, ARM64) and, for releases that ship one build
#' per instruction set, the CPU's extensions (AVX2, BMI2, AVX-512, ...),
#' read from `/proc/cpuinfo` on Linux and `sysctl` on macOS. Newer releases
#' ship a "universal" build that chooses at run time, which is preferred.
#' Every candidate is test-run after download, and the next one tried if it
#' fails, so a wrong guess about the CPU costs a download, not a broken
#' install.
#'
#' Stockfish is free software under the GPL-3; its licence file is installed
#' alongside the engine.
#'
#' @section Network access:
#' The asset list comes from `api.github.com` (unauthenticated, or with
#' `GITHUB_PAT` / `GITHUB_TOKEN` if set, to avoid rate limits). Downloads go
#' to `github.com`, which redirects to `release-assets.githubusercontent.com`
#' (older releases: `objects.githubusercontent.com`). Behind a firewall,
#' allow those hosts. If only the API is blocked, known asset names are
#' tried instead.
#'
#' @param version `"latest"` (the default; `NULL`, `NA` and `""` mean the
#'   same), or a release such as `"17.1"` or `16`. Each version is
#'   installed in its own directory, so several can be kept side by side.
#'   A version that doesn't exist is an error listing the ones that do.
#'   Official builds are on GitHub from Stockfish 16 on; for an older
#'   engine, see "Other engines" in [stockfish_path()].
#' @param dir Directory to install into. Defaults to
#'   [stockfish_engines_dir()], the only place [stockfish_path()] searches.
#' @param asset Name of a specific release asset to install (e.g.
#'   `"stockfish-ubuntu-x86-64-avx2.tar"`), skipping the automatic choice.
#' @param force Reinstall even if this version is already installed.
#' @param verify Test-run the engine before installing it.
#' @param quiet Suppress progress messages.
#' @return The path to the installed engine, invisibly.
#' @seealso [stockfish_installed()], [uninstall_stockfish()].
#' @export
#' @examples
#' \dontrun{
#' install_stockfish()              # latest release
#' install_stockfish("17.1")        # a specific one, kept alongside
#' install_stockfish(16)
#' Stockfish$new(path = stockfish_path(version = "16"))
#' stockfish_installed()
#' sf <- Stockfish$new()            # uses the newest installed engine
#' }
install_stockfish <- function(
  version = "latest",
  dir     = stockfish_engines_dir(),
  asset   = NULL,
  force   = FALSE,
  verify  = TRUE,
  quiet   = FALSE
) {
  say <- function(...) if (!quiet) message(...)
  # Nothing usable (NULL, NA, "") means the latest release
  if (is.null(version) || (length(version) == 1L && (is.na(version) || !nzchar(trimws(version))))) {
    version <- "latest"
  }
  if (is.numeric(version)) version <- as.character(version)   # 19, 19L, 19.0, 17.1
  if (!is.character(version) || length(version) != 1L || is.na(version)) {
    sf_abort("`version` must be \"latest\" or a version such as \"17.1\".", class = "stockfishR_bad_argument")
  }
  version <- sub("^sf_", "", trimws(version))
  version <- sub("^([0-9]+)(\\.0+)+$", "\\1", version)   # "19.0" is release 19
  latest  <- identical(version, "latest")
  if (!latest) {
    v <- numeric_version(version, strict = FALSE)
    if (is.na(v)) {
      sf_abort(
        "`version` must be \"latest\" or a version such as \"17.1\", not \"", version, "\".",
        class = "stockfishR_bad_argument"
      )
    }
    # Official builds have been attached to the GitHub releases since
    # Stockfish 16. Older releases there are source only.
    if (v < min_install_version) {
      sf_abort(
        "install_stockfish() can install Stockfish ", min_install_version, " or later: ",
        "official builds of older versions aren't on GitHub. To use Stockfish ", version, ", ",
        "build or download it yourself and pass its path to Stockfish$new(path = ...) ",
        "or set STOCKFISH_PATH; see ?stockfish_path.",
        class = "stockfishR_no_asset"
      )
    }
  }

  # ---- Which release, and which assets does it have? ---------------------
  release <- release_assets(version)          # NULL if unreachable or no such release
  if (is.null(release) && !latest) {
    # Tell "no such release" apart from "no API", if the list is reachable
    tags <- release_tags()
    if (length(tags) && !paste0("sf_", version) %in% tags) {
      sf_abort(
        "There is no Stockfish ", version, " release. Versions install_stockfish() can install: ",
        paste(installable_versions(tags), collapse = ", "), ".",
        class = "stockfishR_no_asset"
      )
    }
  }
  tag     <- release$tag %||% if (latest) sf_latest_tag() else paste0("sf_", version)
  if (is.na(tag)) {
    sf_abort(
      "Could not find the latest Stockfish release (no access to github.com?).",
      class = "stockfishR_download_failed"
    )
  }
  ver <- sub("^sf_", "", tag)

  exe  <- engine_exe_name()
  dest <- file.path(dir, paste0("stockfish-", ver), exe)
  if (file.exists(dest) && !force) {
    say("Stockfish ", ver, " is already installed at ", dest, " (use `force = TRUE` to reinstall).")
    return(invisible(normalizePath(dest)))
  }

  platform <- stockfish_platform()
  names    <- if (!is.null(asset)) {
    asset
  } else if (!is.null(release)) {
    rank_assets(release$assets, platform)
  } else {
    say("Could not list the release's files; trying the usual names.")
    rank_assets(known_asset_names(platform), platform)
  }
  if (!length(names)) {
    sf_abort(
      "No Stockfish ", ver, " build matches this computer (", platform$os, " ", platform$arch, ")",
      if (!is.null(release)) paste0(". Release files: ", paste(release$assets, collapse = ", ")),
      ". Pick one with `asset = ...`.",
      class = "stockfishR_no_asset"
    )
  }

  # ---- Try each candidate until one downloads, unpacks and runs ----------
  work <- tempfile("stockfish-install-")
  dir.create(work)
  on.exit(unlink(work, recursive = TRUE), add = TRUE)

  tried <- character()
  for (nm in names) {
    url     <- release_url(tag, nm)
    archive <- file.path(work, nm)
    say("Downloading ", nm, " ...")
    if (!sf_download(url, archive, quiet = quiet)) {
      tried <- c(tried, paste0(nm, " (download failed)"))
      next
    }
    unpacked <- file.path(work, paste0(nm, "-files"))
    bin      <- tryCatch(extract_engine(archive, unpacked), stockfishR_error = function(e) NULL)
    if (is.null(bin)) {
      tried <- c(tried, paste0(nm, " (no engine in the archive)"))
      next
    }
    id <- if (verify) verify_engine(bin) else NA_character_
    if (verify && is.na(id)) {
      tried <- c(tried, paste0(nm, " (does not run on this computer)"))
      next
    }

    # ---- Install ---------------------------------------------------------
    target <- dirname(dest)
    if (dir.exists(target)) unlink(target, recursive = TRUE)
    dir.create(target, recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(bin, dest, overwrite = TRUE)) {
      sf_abort("Could not write to '", target, "'.", class = "stockfishR_install_failed")
    }
    Sys.chmod(dest, "755")
    copy_licence(unpacked, target)
    write.dcf(
      data.frame(
        Version   = ver,
        Engine    = if (is.na(id)) "" else id,
        Asset     = nm,
        URL       = url,
        Installed = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")
      ),
      file.path(target, "INSTALL.dcf")
    )

    say("Installed Stockfish ", ver, " (", nm, ") at ", dest)
    warn_if_shadowed(dest, dir, say)
    return(invisible(normalizePath(dest)))
  }

  sf_abort(
    "Could not install Stockfish ", ver, ". Tried:\n",
    paste0("  * ", tried, collapse = "\n"),
    if (!latest && is.null(release)) paste0(
      "\nCheck that the version exists: https://github.com/", stockfish_repo, "/releases"
    ),
    class = "stockfishR_download_failed"
  )
}

#' Engines installed by stockfishR
#'
#' @description
#' `stockfish_installed()` lists the engines [install_stockfish()] has put
#' under [stockfish_engines_dir()], newest first. `uninstall_stockfish()`
#' removes one.
#'
#' The `active` column marks the engine the package uses by default: the
#' one [sf_default()] is running, if it has started, otherwise the one
#' [stockfish_path()] would pick. It is `FALSE` in every row when that engine
#' is not one of these (e.g. `STOCKFISH_PATH` points elsewhere).
#'
#' @return `stockfish_installed()`: a data frame with `version`, `active`
#'   (whether the package uses this engine by default, see above), `path`,
#'   `asset` (the release file it came from) and `installed` (when), one row
#'   per engine (none if nothing is installed). `uninstall_stockfish()`:
#'   the removed directory, invisibly.
#' @export
#' @examples
#' stockfish_installed()
#'
#' \dontrun{
#' uninstall_stockfish("16")   # removes that engine's files
#' }
stockfish_installed <- function() {
  paths <- installed_engines()
  if (!length(paths)) {
    return(data.frame(
      version          = character(),
      active           = logical(),
      path             = character(),
      asset            = character(),
      installed        = character(),
      stringsAsFactors = FALSE
    ))
  }
  info <- lapply(paths, function(p) {
    f <- file.path(dirname(p), "INSTALL.dcf")
    if (file.exists(f)) as.list(read.dcf(f)[1, ]) else list()
  })
  data.frame(
    version          = names(paths),
    active           = normalizePath(paths) %in% active_engine_path(),
    path             = unname(paths),
    asset            = vapply(info, function(i) i$Asset %||% NA_character_, ""),
    installed        = vapply(info, function(i) i$Installed %||% NA_character_, ""),
    stringsAsFactors = FALSE
  )
}

# The binary the package uses by default: the running default engine's, or
# else the one stockfish_path() would pick. NA if there is none. Never errors,
# so listing engines works even when an option points at a missing file.
active_engine_path <- function() {
  if (!is.null(the$engine) && the$engine$is_alive()) {
    return(normalizePath(the$engine$path, mustWork = FALSE))
  }
  tryCatch(stockfish_path(required = FALSE), stockfishR_no_engine = function(e) NA_character_)
}

#' @rdname stockfish_installed
#' @param version The version to remove, e.g. `"17.1"`. There is no
#'   default: with `NULL` nothing is removed, and the error lists the
#'   installed versions to choose from.
#' @export
uninstall_stockfish <- function(version = NULL) {
  # Deleting needs an explicit choice, so NULL only says what there is
  if (is.null(version)) {
    have <- stockfish_installed()$version
    sf_abort(
      "Say which version to remove, e.g. uninstall_stockfish(\"", if (length(have)) have[1] else "17.1", "\"). ",
      if (length(have)) {
        paste0("Installed: ", paste(have, collapse = ", "), ".")
      } else {
        paste0("None are installed under '", stockfish_engines_dir(), "'.")
      },
      class = "stockfishR_bad_argument"
    )
  }
  if (!is.character(version) || length(version) != 1L || is.na(version)) {
    sf_abort("`version` must be a single version such as \"17.1\".", class = "stockfishR_bad_argument")
  }
  target <- file.path(stockfish_engines_dir(), paste0("stockfish-", sub("^sf_", "", version)))
  if (!dir.exists(target)) {
    sf_abort("Stockfish ", version, " is not installed.", class = "stockfishR_no_engine")
  }
  # Don't leave the shared engine running from a file that's gone
  # (Compare whole directories: "stockfish-17" is a prefix of "stockfish-17.1")
  if (!is.null(the$engine) && identical(dirname(the$engine$path), normalizePath(target))) {
    sf_set_default(NULL)
  }
  unlink(target, recursive = TRUE)
  invisible(target)
}

# ---- Platform detection --------------------------------------------------

# OS ("linux", "macos", "windows"), architecture ("x86_64", "arm64") and the
# CPU's instruction-set flags (lower case, /proc/cpuinfo spelling), or NULL
# for the flags where they can't be read.
stockfish_platform <- function(
  sysname = Sys.info()[["sysname"]],
  machine = Sys.info()[["machine"]]
) {
  os <- switch(
    tolower(sysname),
    linux   = "linux",
    darwin  = "macos",
    windows = "windows",
    tolower(sysname)
  )
  arch <- normalise_arch(machine)
  list(os = os, arch = arch, features = cpu_features(os), vendor = cpu_vendor(os))
}

normalise_arch <- function(machine) {
  m <- tolower(machine)
  if (grepl("^(x86[-_]64|amd64|x64)$", m)) return("x86_64")
  if (grepl("^(arm64|aarch64|armv8.*)$", m)) return("arm64")
  if (grepl("^armv7", m)) return("armv7")
  m
}

# CPU flags. Linux: the `flags` (x86) or `Features` (ARM) line of
# /proc/cpuinfo. macOS: sysctl's feature lists, renamed to Linux spelling.
# Windows: not available without extra tools, so NULL (and every candidate
# is tried in turn, with test runs weeding out unsupported ones).
cpu_features <- function(os, cpuinfo = "/proc/cpuinfo") {
  if (os == "linux" && file.exists(cpuinfo)) {
    lines <- readLines(cpuinfo, warn = FALSE)
    line  <- grep("^(flags|Features)\\s*:", lines, value = TRUE)[1]
    if (is.na(line)) return(NULL)
    return(strsplit(trimws(sub("^[^:]*:", "", line)), "\\s+")[[1]])
  }
  if (os == "macos") {
    out <- tryCatch(
      suppressWarnings(system2(
        "sysctl",
        c("-n", "machdep.cpu.features", "machdep.cpu.leaf7_features"),
        stdout = TRUE,
        stderr = FALSE
      )),
      error = function(e) character()
    )
    if (!length(out)) return(NULL)   # Apple silicon: nothing to choose
    f <- tolower(unlist(strsplit(out, "\\s+")))
    f <- sub("^sse4\\.1$", "sse4_1", f)
    f <- sub("^sse4\\.2$", "sse4_2", f)
    f <- sub("^sse3$", "pni", f)
    f <- sub("^avx512vnni$", "avx512_vnni", f)
    f <- sub("^avx512vbmi2$", "avx512_vbmi2", f)
    return(f)
  }
  NULL
}

# "AuthenticAMD", "GenuineIntel" or NA, plus the CPU family, for the one
# vendor-specific rule below (BMI2 is slow on AMD before Zen 3).
cpu_vendor <- function(os, cpuinfo = "/proc/cpuinfo") {
  if (os != "linux" || !file.exists(cpuinfo)) return(list(id = NA_character_, family = NA_integer_))
  lines  <- readLines(cpuinfo, warn = FALSE)
  get    <- function(key) trimws(sub("^[^:]*:", "", grep(paste0("^", key, "\\s*:"), lines, value = TRUE)[1]))
  family <- suppressWarnings(as.integer(get("cpu family")))
  list(id = get("vendor_id"), family = family)
}

# ---- Choosing an asset ---------------------------------------------------

# Instruction-set variants in release names, each with the CPU flags it
# needs and a preference score (higher is faster). "universal" builds
# choose at run time, so they need nothing and come first.
asset_variants <- function() {
  list(
    universal      = list(score = 100, needs = character()),
    avx512icl      = list(
      score = 90,
      needs = c(
        "avx512f", "avx512bw", "avx512_vnni", "avx512vbmi", "avx512_vbmi2",
        "avx512_bitalg", "avx512_vpopcntdq", "gfni", "vaes", "vpclmulqdq"
      )
    ),
    vnni512        = list(score = 85, needs = c("avx512f", "avx512bw", "avx512vl", "avx512_vnni")),
    avx512         = list(score = 80, needs = c("avx512f", "avx512bw")),
    vnni256        = list(score = 78, needs = c("avx512f", "avx512bw", "avx512vl", "avx512_vnni")),
    avxvnni        = list(score = 75, needs = c("avx2", "bmi2", "avx_vnni")),
    bmi2           = list(score = 70, needs = c("avx2", "bmi2")),
    avx2           = list(score = 60, needs = c("avx2", "popcnt")),
    `sse41-popcnt` = list(score = 40, needs = c("sse4_1", "popcnt")),
    modern         = list(score = 40, needs = c("sse4_1", "popcnt")),
    ssse3          = list(score = 30, needs = "ssse3"),
    `sse3-popcnt`  = list(score = 25, needs = c("pni", "popcnt")),
    dotprod        = list(score = 60, needs = "asimddp"),
    neon           = list(score = 40, needs = "asimd"),
    generic        = list(score = 10, needs = character())
  )
}

# Parse release asset names into os / arch / variant. Handles both the
# current naming (stockfish-linux-x86-64-universal.tar.gz) and the older
# one (stockfish-ubuntu-x86-64-avx2.tar, stockfish-macos-m1-apple-silicon.tar).
parse_asset_names <- function(assets) {
  base <- tolower(sub("\\.(tar\\.gz|tgz|tar|zip|exe)$", "", assets, ignore.case = TRUE))
  ext  <- tolower(sub("^.*?(\\.(tar\\.gz|tgz|tar|zip|exe))?$", "\\2", assets, ignore.case = TRUE, perl = TRUE))

  os <- ifelse(
    grepl("windows|win(32|64)?\\b", base), "windows",
    ifelse(
      grepl("android", base), "android",
      ifelse(
        grepl("macos|mac\\b|osx|darwin|apple", base), "macos",
        ifelse(grepl("ubuntu|linux", base), "linux", NA_character_)
      )
    )
  )
  arch <- ifelse(
    grepl("x86[-_]64|amd64|x64", base), "x86_64",
    ifelse(
      grepl("arm64|armv8|aarch64|m1|apple-silicon", base), "arm64",
      ifelse(grepl("armv7", base), "armv7", NA_character_)
    )
  )
  # A macOS universal build with no architecture is a fat binary: any Mac
  arch[os %in% "macos" & is.na(arch) & grepl("universal", base)] <- "any"

  # What's left after the OS and architecture words is the variant
  rest <- gsub(
    "^stockfish[-_]?([0-9.]+[-_])?|ubuntu|linux|windows|macos|android|x86[-_]64|amd64|x64|arm64|armv8|aarch64|armv7|m1|apple-silicon",
    "",
    base
  )
  rest    <- gsub("^[-_]+|[-_]+$", "", gsub("[-_]+", "-", rest))
  variant <- ifelse(nzchar(rest), rest, "generic")

  data.frame(
    asset            = assets,
    os               = os,
    arch             = arch,
    variant          = variant,
    ext              = ext,
    stringsAsFactors = FALSE
  )
}

# Assets that fit `platform`, best first. A variant needing a CPU flag the
# machine lacks is dropped; with unknown flags (NULL), only variants that
# need nothing beyond AVX2 are kept, and test runs sort out the rest.
rank_assets <- function(assets, platform) {
  if (!length(assets)) return(character())
  a  <- parse_asset_names(assets)
  ok <- a$os %in% platform$os &
    (a$arch %in% platform$arch | a$arch %in% "any") &
    a$ext %in% c("tar", "tar.gz", "tgz", "zip", "exe")
  a <- a[ok, , drop = FALSE]
  if (!nrow(a)) return(character())

  vars  <- asset_variants()
  known <- a$variant %in% names(vars)
  a     <- a[known, , drop = FALSE]
  if (!nrow(a)) return(character())

  feats <- platform$features
  fits  <- vapply(a$variant, function(v) {
    needs <- vars[[v]]$needs
    if (is.null(feats)) return(vars[[v]]$score <= vars$avx2$score || v == "universal")
    all(needs %in% feats)
  }, TRUE)
  a <- a[fits, , drop = FALSE]

  score <- vapply(a$variant, function(v) vars[[v]]$score, 1)
  # BMI2's pdep/pext are microcoded on AMD before Zen 3 (family 0x19), so
  # Stockfish recommends the AVX2 build there
  amd_old <- identical(platform$vendor$id, "AuthenticAMD") &&
    !is.na(platform$vendor$family) && platform$vendor$family < 25L
  if (amd_old) score[a$variant %in% c("bmi2", "avxvnni")] <- vars$avx2$score - 1

  # Prefer .tar/.zip archives (which include the licence) over bare files
  score <- score + ifelse(a$ext == "exe", -0.5, 0)
  a$asset[order(-score)]
}

# Asset names official releases use, for when the asset list can't be
# fetched. rank_assets() then keeps those that fit.
known_asset_names <- function(platform) {
  arch_new <- c(x86_64 = "x86-64", arm64 = "arm64")[[platform$arch %||% "x86_64"]] %||% "x86-64"
  modern   <- switch(
    platform$os,
    macos   = "stockfish-macos-universal.tar.gz",
    windows = paste0("stockfish-windows-", arch_new, "-universal.zip"),
    paste0("stockfish-linux-", arch_new, "-universal.tar.gz")
  )
  # Stockfish 16-18 naming: one build per instruction set
  old_os  <- switch(platform$os, linux = "ubuntu", platform$os)
  old_ext <- if (platform$os == "windows") ".zip" else ".tar"
  feats   <- c("avx512icl", "vnni512", "avx512", "bmi2", "avx2", "sse41-popcnt", "")
  old     <- if (platform$os == "macos" && identical(platform$arch, "arm64")) {
    "stockfish-macos-m1-apple-silicon.tar"
  } else {
    paste0("stockfish-", old_os, "-x86-64", ifelse(nzchar(feats), paste0("-", feats), ""), old_ext)
  }
  c(modern, old)
}

# ---- Network -------------------------------------------------------------

# The release's tag and asset names from the GitHub API, or NULL if the API
# can't be reached. Parsed with regular expressions rather than a JSON
# parser to avoid a dependency: each asset has exactly one
# "browser_download_url", whose last path piece is the asset name.
release_assets <- function(version) {
  api  <- paste0("https://api.github.com/repos/", stockfish_repo, "/releases/")
  url  <- if (identical(version, "latest")) paste0(api, "latest") else paste0(api, "tags/sf_", version)
  json <- sf_fetch_text(url)
  if (is.null(json)) return(NULL)
  json <- paste(json, collapse = "\n")

  tag  <- regmatches(json, regexpr("\"tag_name\"\\s*:\\s*\"[^\"]+\"", json))
  urls <- regmatches(json, gregexpr("\"browser_download_url\"\\s*:\\s*\"[^\"]+\"", json))[[1]]
  if (!length(tag)) return(NULL)
  list(
    tag    = sub("^.*\"([^\"]+)\"$", "\\1", tag),
    assets = basename(sub("^.*\"([^\"]+)\"$", "\\1", urls))
  )
}

# Tags of all Stockfish releases (e.g. "sf_17.1"), newest first, from the
# GitHub API; character() if it can't be reached.
release_tags <- function() {
  json <- sf_fetch_text(paste0("https://api.github.com/repos/", stockfish_repo, "/releases?per_page=100"))
  if (is.null(json)) return(character())
  json <- paste(json, collapse = "\n")
  tags <- regmatches(json, gregexpr("\"tag_name\"\\s*:\\s*\"[^\"]+\"", json))[[1]]
  sub("^.*\"([^\"]+)\"$", "\\1", tags)
}

# The versions in `tags` that install_stockfish() can install, newest first.
installable_versions <- function(tags) {
  v <- sub("^sf_", "", grep("^sf_[0-9]+(\\.[0-9]+)*$", tags, value = TRUE))
  v <- v[numeric_version(v) >= min_install_version]
  v[order(numeric_version(v), decreasing = TRUE)]
}

release_url <- function(tag, asset) {
  paste0("https://github.com/", stockfish_repo, "/releases/download/", tag, "/", asset)
}

# Download a file; TRUE on success. Never errors: a failed candidate just
# moves on to the next.
sf_download <- function(url, dest, quiet = TRUE) {
  old <- options(timeout = max(600, getOption("timeout")))   # ~80 MB files
  on.exit(options(old), add = TRUE)
  ok <- tryCatch(
    suppressWarnings(utils::download.file(url, dest, mode = "wb", quiet = quiet)) == 0,
    error = function(e) FALSE
  )
  ok && file.exists(dest) && file.size(dest) > 0
}

# A text resource as lines, or NULL on any failure. Sends a GitHub token if
# one is set, which lifts the API's rate limit for unauthenticated calls.
sf_fetch_text <- function(url) {
  token   <- Sys.getenv("GITHUB_PAT", Sys.getenv("GITHUB_TOKEN"))
  headers <- c(Accept = "application/vnd.github+json")
  if (nzchar(token)) headers <- c(headers, Authorization = paste("Bearer", token))
  tmp <- tempfile()
  on.exit(unlink(tmp), add = TRUE)
  ok <- tryCatch(
    suppressWarnings(utils::download.file(url, tmp, quiet = TRUE, headers = headers)) == 0,
    error = function(e) FALSE
  )
  if (!ok) return(NULL)
  readLines(tmp, warn = FALSE)
}

# The latest release's tag without the API. GitHub redirects
# /releases/latest/download/<file> to /releases/download/<tag>/<file> for
# any file name (whether or not the release has that file), so the
# redirect's Location header names the tag. NA if that fails.
sf_latest_tag <- function() {
  url <- paste0("https://github.com/", stockfish_repo, "/releases/latest/download/stockfish")
  h   <- tryCatch(curlGetHeaders(url, redirect = FALSE), error = function(e) character())
  loc <- grep("^location:", h, ignore.case = TRUE, value = TRUE)
  tag <- regmatches(loc, regexpr("/releases/download/[^/]+/", loc))
  if (!length(tag)) return(NA_character_)
  basename(tag[1])
}

# ---- Unpacking, checking, installing -------------------------------------

engine_exe_name <- function() if (.Platform$OS.type == "windows") "stockfish.exe" else "stockfish"

# Unpack a release archive and return the path of the engine binary in it:
# the largest file named stockfish* (with no extension, or .exe) outside the
# source tree. A bare .exe asset is returned as it is.
extract_engine <- function(archive, exdir) {
  dir.create(exdir, recursive = TRUE, showWarnings = FALSE)
  name <- tolower(basename(archive))
  if (grepl("\\.zip$", name)) {
    utils::unzip(archive, exdir = exdir)
  } else if (grepl("\\.(tar|tar\\.gz|tgz)$", name)) {
    utils::untar(archive, exdir = exdir)
  } else {
    file.copy(archive, file.path(exdir, basename(archive)))
  }

  files <- list.files(exdir, recursive = TRUE, full.names = TRUE)
  rel   <- substring(files, nchar(exdir) + 2L)
  keep  <- grepl("^stockfish[^/]*$", basename(rel), ignore.case = TRUE) &
    !grepl("\\.[a-z]{1,4}$", basename(rel), ignore.case = TRUE) |
    grepl("^stockfish[^/]*\\.exe$", basename(rel), ignore.case = TRUE)
  keep  <- keep & !grepl("(^|/)(src|wiki)/", rel) & !grepl("\\.(tar|gz|zip)$", rel)
  cand  <- files[keep]
  if (!length(cand)) sf_abort("No engine binary in '", basename(archive), "'.", class = "stockfishR_no_engine")
  cand[which.max(file.size(cand))]
}

# Run the engine briefly (UCI handshake and a depth-5 search). Returns its
# id (e.g. "Stockfish 17.1"), or NA if it fails, e.g. with an illegal
# instruction on a CPU that lacks the build's instruction set.
verify_engine <- function(path) {
  Sys.chmod(path, "755")
  tryCatch(
    {
      sf <- Stockfish$new(path = path, threads = 1, hash = 16)
      on.exit(sf$quit(), add = TRUE)
      res <- sf$analyse(depth = 5, timeout = 60)
      if (!grepl("^[a-h][1-8][a-h][1-8]", res$bestmove)) NA_character_ else sf$id
    },
    error = function(e) NA_character_
  )
}

# Copy Stockfish's licence (GPL-3) next to the installed binary.
copy_licence <- function(from, to) {
  lic <- list.files(from, pattern = "^(copying|license)(\\.txt|\\.md)?$", recursive = TRUE,
                    full.names = TRUE, ignore.case = TRUE)
  lic <- lic[!grepl("/src/", lic)]
  if (length(lic)) file.copy(lic[1], file.path(to, "COPYING.txt"), overwrite = TRUE)
  invisible(length(lic) > 0)
}

# Tell the user if stockfish_path() won't pick up the new engine, because
# it went to another directory or an explicit setting takes precedence.
warn_if_shadowed <- function(dest, dir, say) {
  if (normalizePath(dir, mustWork = FALSE) != normalizePath(stockfish_engines_dir(), mustWork = FALSE)) {
    say("Note: stockfish_path() only searches ", stockfish_engines_dir(), "; ",
        "use Stockfish$new(path = ...) or set STOCKFISH_PATH to use this engine.")
    return(invisible(FALSE))
  }
  current <- tryCatch(stockfish_path(), error = function(e) NA_character_)
  if (!identical(current, normalizePath(dest))) {
    say("Note: stockfish_path() still finds ", current, " first ",
        "(from options(stockfishR.path), STOCKFISH_PATH or a newer install).")
    return(invisible(FALSE))
  }
  # The shared engine may be running an older binary; the next sf_default()
  # call after this starts the new one
  if (!is.null(the$engine) && the$engine$is_alive() && !identical(the$engine$path, normalizePath(dest))) {
    sf_set_default(NULL)
    say("Stopped the shared default engine; sf_default() will start the new one.")
  }
  invisible(TRUE)
}
