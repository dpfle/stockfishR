# install_stockfish() and friends. Network access is replaced with local
# files throughout (sf_download(), sf_fetch_text() and sf_latest_tag() are
# mocked); one opt-in test at the end really downloads.

linux_avx2 <- list(
  os       = "linux",
  arch     = "x86_64",
  features = c("sse4_1", "popcnt", "avx2", "bmi2"),
  vendor   = list(id = "GenuineIntel", family = 6L)
)

# ---- Platform detection ----------------------------------------------------

test_that("architectures are normalised", {
  expect_identical(normalise_arch("x86_64"), "x86_64")
  expect_identical(normalise_arch("AMD64"), "x86_64")
  expect_identical(normalise_arch("arm64"), "arm64")
  expect_identical(normalise_arch("aarch64"), "arm64")
  expect_identical(normalise_arch("armv7l"), "armv7")
  expect_identical(normalise_arch("riscv64"), "riscv64")
})

test_that("stockfish_platform() names the OS", {
  expect_identical(stockfish_platform("Darwin", "arm64")$os, "macos")
  expect_identical(stockfish_platform("Windows", "x86-64")$os, "windows")
  expect_identical(stockfish_platform("Windows", "x86-64")$arch, "x86_64")
  p <- stockfish_platform()
  expect_true(p$os %in% c("linux", "macos", "windows"))
})

test_that("CPU flags are read from /proc/cpuinfo", {
  f <- withr::local_tempfile()
  writeLines(c(
    "processor\t: 0",
    "vendor_id\t: AuthenticAMD",
    "cpu family\t: 23",
    "flags\t\t: fpu sse4_1 popcnt avx2 bmi2"
  ), f)
  expect_identical(cpu_features("linux", cpuinfo = f), c("fpu", "sse4_1", "popcnt", "avx2", "bmi2"))
  expect_identical(cpu_vendor("linux", cpuinfo = f), list(id = "AuthenticAMD", family = 23L))
  expect_null(cpu_features("windows"))
  expect_null(cpu_features("linux", cpuinfo = tempfile()))

  arm <- withr::local_tempfile()
  writeLines("Features\t: fp asimd asimddp", arm)
  expect_identical(cpu_features("linux", cpuinfo = arm), c("fp", "asimd", "asimddp"))
})

# ---- Choosing an asset -----------------------------------------------------

# Asset names of real releases, abridged
sf19_assets <- c(
  "stockfish-linux-x86-64-universal.tar.gz", "stockfish-linux-arm64-universal.tar.gz",
  "stockfish-macos-universal.tar.gz", "stockfish-windows-x86-64-universal.zip",
  "stockfish-windows-arm64-universal.zip", "stockfish-android-arm64-universal.tar.gz"
)
sf17_assets <- c(
  "stockfish-ubuntu-x86-64.tar", "stockfish-ubuntu-x86-64-sse41-popcnt.tar",
  "stockfish-ubuntu-x86-64-avx2.tar", "stockfish-ubuntu-x86-64-bmi2.tar",
  "stockfish-ubuntu-x86-64-avx512.tar", "stockfish-ubuntu-x86-64-vnni512.tar",
  "stockfish-ubuntu-x86-64-avx512icl.tar", "stockfish-windows-x86-64-avx2.zip",
  "stockfish-windows-x86-64.zip", "stockfish-windows-x86-64-sse41-popcnt.zip",
  "stockfish-macos-m1-apple-silicon.tar", "stockfish-macos-x86-64-avx2.tar",
  "stockfish-android-armv8.tar", "stockfish-android-armv8-dotprod.tar",
  "stockfish-ubuntu-x86-64-avxvnni.tar"
)

test_that("asset names are parsed under both naming schemes", {
  a <- parse_asset_names(c(sf19_assets, sf17_assets))
  rownames(a) <- a$asset
  expect_identical(unname(unlist(a["stockfish-linux-x86-64-universal.tar.gz", -1])), c("linux", "x86_64", "universal", "tar.gz"))
  expect_identical(a["stockfish-macos-universal.tar.gz", "arch"], "any")
  expect_identical(a["stockfish-ubuntu-x86-64-sse41-popcnt.tar", "variant"], "sse41-popcnt")
  expect_identical(a["stockfish-ubuntu-x86-64.tar", "variant"], "generic")
  expect_identical(unname(unlist(a["stockfish-macos-m1-apple-silicon.tar", c("os", "arch", "variant")])), c("macos", "arm64", "generic"))
  expect_identical(a["stockfish-windows-x86-64-avx2.zip", "os"], "windows")
  expect_identical(a["stockfish-android-armv8-dotprod.tar", "os"], "android")
  expect_identical(a["stockfish-ubuntu-x86-64-avx2.tar", "ext"], "tar")
})

test_that("universal builds are preferred where they exist", {
  expect_identical(rank_assets(sf19_assets, linux_avx2), "stockfish-linux-x86-64-universal.tar.gz")
  mac <- list(os = "macos", arch = "arm64", features = NULL, vendor = list())
  expect_identical(rank_assets(sf19_assets, mac), "stockfish-macos-universal.tar.gz")
  win <- list(os = "windows", arch = "arm64", features = NULL, vendor = list())
  expect_identical(rank_assets(sf19_assets, win), "stockfish-windows-arm64-universal.zip")
  expect_identical(rank_assets(sf19_assets, list(os = "freebsd", arch = "x86_64", features = NULL)), character())
})

test_that("per-instruction-set builds are ranked by what the CPU supports", {
  r <- rank_assets(sf17_assets, linux_avx2)
  expect_identical(r[1:2], c("stockfish-ubuntu-x86-64-bmi2.tar", "stockfish-ubuntu-x86-64-avx2.tar"))
  expect_false(any(grepl("avx512|vnni", r)))
  expect_identical(r[length(r)], "stockfish-ubuntu-x86-64.tar")

  # AVX-512 machine: icl first if all its flags are there
  icl <- linux_avx2
  icl$features <- c(icl$features, asset_variants()$avx512icl$needs, "avx512vl")
  expect_identical(rank_assets(sf17_assets, icl)[1], "stockfish-ubuntu-x86-64-avx512icl.tar")

  # Old CPU: only the portable builds
  old <- linux_avx2
  old$features <- c("sse4_1", "popcnt")
  expect_identical(
    rank_assets(sf17_assets, old),
    c("stockfish-ubuntu-x86-64-sse41-popcnt.tar", "stockfish-ubuntu-x86-64.tar")
  )
})

test_that("BMI2 is passed over on AMD before Zen 3", {
  zen2 <- linux_avx2
  zen2$vendor <- list(id = "AuthenticAMD", family = 23L)
  expect_identical(rank_assets(sf17_assets, zen2)[1], "stockfish-ubuntu-x86-64-avx2.tar")
  zen3 <- linux_avx2
  zen3$vendor <- list(id = "AuthenticAMD", family = 25L)
  expect_identical(rank_assets(sf17_assets, zen3)[1], "stockfish-ubuntu-x86-64-bmi2.tar")
})

test_that("unknown CPU flags (Windows) keep builds up to AVX2", {
  win <- list(os = "windows", arch = "x86_64", features = NULL, vendor = list())
  expect_identical(
    rank_assets(sf17_assets, win),
    c(
      "stockfish-windows-x86-64-avx2.zip", "stockfish-windows-x86-64-sse41-popcnt.zip",
      "stockfish-windows-x86-64.zip"
    )
  )
  expect_identical(rank_assets(character(), win), character())
  expect_identical(rank_assets("stockfish-windows-x86-64-quantum.zip", win), character())
})

test_that("known asset names cover both schemes for each platform", {
  n <- known_asset_names(linux_avx2)
  expect_identical(n[1], "stockfish-linux-x86-64-universal.tar.gz")
  expect_true("stockfish-ubuntu-x86-64-avx2.tar" %in% n)
  expect_identical(rank_assets(n, linux_avx2)[1], "stockfish-linux-x86-64-universal.tar.gz")

  win <- known_asset_names(list(os = "windows", arch = "x86_64"))
  expect_identical(win[1], "stockfish-windows-x86-64-universal.zip")
  expect_true("stockfish-windows-x86-64-avx2.zip" %in% win)
  mac <- known_asset_names(list(os = "macos", arch = "arm64"))
  expect_identical(mac, c("stockfish-macos-universal.tar.gz", "stockfish-macos-m1-apple-silicon.tar"))
})

# ---- Release listing -------------------------------------------------------

test_that("release_assets() reads the tag and asset names from the API", {
  json <- c(
    '{"url": "https://api.github.com/x", "tag_name": "sf_19", "name": "Stockfish 19",',
    '"assets": [{"name": "a", "browser_download_url":',
    '"https://github.com/official-stockfish/Stockfish/releases/download/sf_19/stockfish-linux-x86-64-universal.tar.gz"},',
    '{"browser_download_url": "https://github.com/x/releases/download/sf_19/stockfish-macos-universal.tar.gz"}]}'
  )
  seen <- NULL
  local_mocked_bindings(sf_fetch_text = function(url) {
    seen <<- url
    json
  })
  r <- release_assets("latest")
  expect_identical(seen, "https://api.github.com/repos/official-stockfish/Stockfish/releases/latest")
  expect_identical(r$tag, "sf_19")
  expect_identical(r$assets, c("stockfish-linux-x86-64-universal.tar.gz", "stockfish-macos-universal.tar.gz"))

  release_assets("17.1")
  expect_match(seen, "/releases/tags/sf_17.1$")
})

test_that("release_assets() is NULL when the API can't be reached", {
  local_mocked_bindings(sf_fetch_text = function(url) NULL)
  expect_null(release_assets("latest"))
  local_mocked_bindings(sf_fetch_text = function(url) '{"message": "Not Found"}')
  expect_null(release_assets("0.1"))
})

test_that("release_url() points at the release download", {
  expect_identical(
    release_url("sf_17.1", "stockfish-ubuntu-x86-64-avx2.tar"),
    "https://github.com/official-stockfish/Stockfish/releases/download/sf_17.1/stockfish-ubuntu-x86-64-avx2.tar"
  )
})

# ---- Unpacking -------------------------------------------------------------

# A release-like .tar.gz: stockfish/<binary>, a licence, and a source tree
# whose files must not be mistaken for the engine.
make_release_archive <- function(binary, asset, dir = withr::local_tempdir(.local_envir = parent.frame())) {
  src <- file.path(dir, "build")
  dir.create(file.path(src, "stockfish", "src"), recursive = TRUE)
  exe <- file.path(src, "stockfish", sub("\\.(tar\\.gz|tar|zip)$", "", asset))
  file.copy(binary, exe)
  Sys.chmod(exe, "755")
  writeLines("GNU GENERAL PUBLIC LICENSE", file.path(src, "stockfish", "COPYING.txt"))
  writeLines("int main() {}", file.path(src, "stockfish", "src", "stockfish.cpp"))
  writeLines("all:", file.path(src, "stockfish", "src", "stockfish"))   # a decoy
  out <- file.path(dir, asset)
  withr::with_dir(src, utils::tar(out, files = "stockfish", compression = if (grepl("gz$", asset)) "gzip" else "none"))
  out
}

test_that("extract_engine() finds the binary and skips the source tree", {
  skip_on_os("windows")
  bin <- withr::local_tempfile()
  writeBin(as.raw(rep(1, 5000)), bin)
  arc <- make_release_archive(bin, "stockfish-linux-x86-64-universal.tar.gz")
  out <- withr::local_tempdir()
  exe <- extract_engine(arc, out)
  expect_identical(basename(exe), "stockfish-linux-x86-64-universal")
  expect_identical(file.size(exe), 5000)

  empty <- withr::local_tempfile(fileext = ".tar")
  withr::with_dir(withr::local_tempdir(), {
    writeLines("x", "README")
    utils::tar(empty, files = "README")
  })
  expect_error(extract_engine(empty, withr::local_tempdir()), class = "stockfishR_no_engine")
})

# ---- install_stockfish() end to end, offline -------------------------------

# All messages an expression emits, muffled (expect_message() catches only
# the first and lets the rest print). Assignments inside `expr` still happen
# in the caller, since it's evaluated there as a promise.
msgs_of <- function(expr) {
  msgs <- character()
  withCallingHandlers(
    expr,
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  msgs
}


# Point stockfish_engines_dir() at a temporary directory and clear explicit
# engine settings, so the install is what stockfish_path() finds.
local_install_dir <- function(env = parent.frame()) {
  dir <- withr::local_tempdir(.local_envir = env)
  withr::local_envvar(R_USER_DATA_DIR = dir, STOCKFISH_PATH = NA, .local_envir = env)
  withr::local_options(stockfishR.path = NULL, .local_envir = env)
  stockfish_engines_dir()
}

test_that("install_stockfish() picks, verifies and installs a build", {
  skip_on_os("windows")
  engine <- skip_if_no_engine()
  dir    <- local_install_dir()
  asset  <- "stockfish-linux-x86-64-universal.tar.gz"
  arc    <- make_release_archive(engine, asset)

  urls <- character()
  local_mocked_bindings(
    stockfish_platform = function(...) linux_avx2,
    release_assets     = function(version) list(tag = "sf_99", assets = sf19_assets),
    sf_download        = function(url, dest, quiet = TRUE) {
      urls <<- c(urls, url)
      file.copy(arc, dest)
    }
  )
  msgs <- msgs_of(path <- install_stockfish())
  expect_match(msgs, "Installed Stockfish 99 \\(stockfish-linux-x86-64-universal.tar.gz\\)", all = FALSE)
  expect_identical(urls, release_url("sf_99", asset))
  expect_identical(path, normalizePath(file.path(dir, "stockfish-99", "stockfish")))
  expect_true(file.exists(file.path(dir, "stockfish-99", "COPYING.txt")))

  # stockfish_path() and stockfish_installed() see it
  expect_identical(stockfish_path(), path)
  expect_identical(stockfish_path(version = "99"), path)
  inst <- stockfish_installed()
  expect_identical(inst$version, "99")
  expect_identical(inst$asset, asset)
  expect_false(is.na(inst$installed))

  # A second call is a no-op; force reinstalls
  urls <- character()
  msgs <- msgs_of(install_stockfish())
  expect_match(msgs, "already installed", all = FALSE)
  expect_length(urls, 0)
  msgs <- msgs_of(install_stockfish(force = TRUE))
  expect_match(msgs, "Installed", all = FALSE)
  expect_length(urls, 1)

  # And the engine runs
  sf <- Stockfish$new()
  withr::defer(sf$quit())
  expect_identical(sf$path, path)

  # Uninstall removes it
  expect_identical(basename(uninstall_stockfish("99")), "stockfish-99")
  expect_identical(nrow(stockfish_installed()), 0L)
  expect_error(uninstall_stockfish("99"), class = "stockfishR_no_engine")

  # No version: nothing is deleted, and the error lists what there is
  expect_error(uninstall_stockfish(), "None are installed", class = "stockfishR_bad_argument")
  dir.create(file.path(stockfish_engines_dir(), "stockfish-98"), recursive = TRUE)
  file.create(file.path(stockfish_engines_dir(), "stockfish-98", engine_exe_name()))
  expect_error(uninstall_stockfish(), "Installed: 98", class = "stockfishR_bad_argument")
  expect_true(dir.exists(file.path(stockfish_engines_dir(), "stockfish-98")))
})

test_that("a build that won't run or download is skipped for the next", {
  skip_on_os("windows")
  engine <- skip_if_no_engine()
  dir    <- local_install_dir()

  broken <- withr::local_tempfile()
  writeLines(c("#!/bin/sh", "exit 1"), broken)
  arcs <- list(
    "stockfish-ubuntu-x86-64-bmi2.tar"         = make_release_archive(broken, "stockfish-ubuntu-x86-64-bmi2.tar"),
    "stockfish-ubuntu-x86-64-sse41-popcnt.tar" = make_release_archive(engine, "stockfish-ubuntu-x86-64-sse41-popcnt.tar")
  )
  tried <- character()
  local_mocked_bindings(
    stockfish_platform = function(...) linux_avx2,
    release_assets     = function(version) list(tag = "sf_17.1", assets = sf17_assets),
    sf_download        = function(url, dest, quiet = TRUE) {
      tried <<- c(tried, basename(url))
      if (!basename(url) %in% names(arcs)) return(FALSE)   # e.g. a 404
      file.copy(arcs[[basename(url)]], dest)
    }
  )
  msgs <- msgs_of(path <- install_stockfish("17.1"))
  expect_match(msgs, "Installed", all = FALSE)
  expect_identical(
    tried,
    c(
      "stockfish-ubuntu-x86-64-bmi2.tar",          # runs? no
      "stockfish-ubuntu-x86-64-avx2.tar",          # downloads? no
      "stockfish-ubuntu-x86-64-sse41-popcnt.tar"   # yes
    )
  )
  expect_identical(stockfish_installed()$asset, "stockfish-ubuntu-x86-64-sse41-popcnt.tar")
  expect_identical(basename(dirname(path)), "stockfish-17.1")
})

test_that("failures are reported with every candidate tried", {
  skip_on_os("windows")
  dir <- local_install_dir()
  local_mocked_bindings(
    stockfish_platform = function(...) linux_avx2,
    release_assets     = function(version) list(tag = "sf_17", assets = sf17_assets),
    sf_download        = function(url, dest, quiet = TRUE) FALSE
  )
  err <- expect_error(install_stockfish("17", quiet = TRUE), class = "stockfishR_download_failed")
  expect_match(conditionMessage(err), "stockfish-ubuntu-x86-64-bmi2.tar (download failed)", fixed = TRUE)

  local_mocked_bindings(release_assets = function(version) list(tag = "sf_17", assets = "stockfish-windows-x86-64.zip"))
  expect_error(install_stockfish("17", quiet = TRUE), class = "stockfishR_no_asset")
  expect_error(install_stockfish(c("1", "2")), class = "stockfishR_bad_argument")
})

test_that("without the API, known names are tried and the tag comes from the redirect", {
  skip_on_os("windows")
  engine <- skip_if_no_engine()
  dir    <- local_install_dir()
  arc    <- make_release_archive(engine, "stockfish-linux-x86-64-universal.tar.gz")
  local_mocked_bindings(
    stockfish_platform = function(...) linux_avx2,
    sf_fetch_text      = function(url) NULL,
    sf_latest_tag      = function() "sf_42",
    sf_download        = function(url, dest, quiet = TRUE) {
      if (basename(url) != basename(arc)) return(FALSE)
      file.copy(arc, dest)
    }
  )
  msgs <- msgs_of(path <- install_stockfish())
  expect_match(msgs, "usual names", all = FALSE)
  expect_identical(basename(dirname(path)), "stockfish-42")

  local_mocked_bindings(sf_latest_tag = function() NA_character_)
  expect_error(install_stockfish(force = TRUE, quiet = TRUE), class = "stockfishR_download_failed")
})

test_that("an explicit asset skips the automatic choice", {
  skip_on_os("windows")
  engine <- skip_if_no_engine()
  dir    <- local_install_dir()
  arc    <- make_release_archive(engine, "stockfish-ubuntu-x86-64.tar")
  local_mocked_bindings(
    release_assets = function(version) NULL,
    sf_download    = function(url, dest, quiet = TRUE) file.copy(arc, dest)
  )
  path <- install_stockfish("16", asset = "stockfish-ubuntu-x86-64.tar", verify = FALSE, quiet = TRUE)
  expect_true(file.exists(path))
  expect_identical(stockfish_installed()$asset, "stockfish-ubuntu-x86-64.tar")
})

test_that("installing elsewhere, or under an override, says so", {
  skip_on_os("windows")
  engine <- skip_if_no_engine()
  dir    <- local_install_dir()
  arc    <- make_release_archive(engine, "stockfish-ubuntu-x86-64.tar")
  local_mocked_bindings(
    release_assets = function(version) NULL,
    sf_download    = function(url, dest, quiet = TRUE) file.copy(arc, dest)
  )
  other <- withr::local_tempdir()
  msgs <- msgs_of(install_stockfish("16", dir = other, asset = "stockfish-ubuntu-x86-64.tar"))
  expect_match(msgs, "only searches", all = FALSE)
  withr::local_envvar(STOCKFISH_PATH = engine)
  msgs <- msgs_of(install_stockfish("16", asset = "stockfish-ubuntu-x86-64.tar"))
  expect_match(msgs, "still finds", all = FALSE)
})

test_that("versions older than 16, or not versions at all, are refused before any download", {
  local_install_dir()
  local_mocked_bindings(
    release_assets = function(version) stop("no network in this test"),
    sf_download    = function(...) stop("no network in this test")
  )
  expect_error(install_stockfish("15", quiet = TRUE), "16 or later", class = "stockfishR_no_asset")
  expect_error(install_stockfish("sf_11", quiet = TRUE), "Stockfish\\$new\\(path", class = "stockfishR_no_asset")
  expect_error(install_stockfish("seventeen", quiet = TRUE), class = "stockfishR_bad_argument")

  # NULL, NA and "" mean "latest": they get as far as asking for the latest release
  for (v in list(NULL, NA, "")) {
    expect_error(install_stockfish(v, quiet = TRUE), "no network in this test")
  }
  # Numbers work as versions; below 16 they're refused like strings
  expect_error(install_stockfish(15, quiet = TRUE), "16 or later")
  expect_error(install_stockfish(19L, quiet = TRUE), "no network in this test")
})

test_that("19, 19L, 19.0, \"19\" and \"19.0\" all ask for release 19; 17.1 for 17.1", {
  local_install_dir()
  asked <- character()
  local_mocked_bindings(
    release_assets = function(version) {
      asked <<- c(asked, version)
      stop("no network in this test")
    }
  )
  for (v in list(19, 19L, 19.0, "19", "19.0", " 19 ", 17.1, "17.1")) {
    expect_error(install_stockfish(v, quiet = TRUE), "no network in this test")
  }
  expect_identical(asked, c(rep("19", 6), "17.1", "17.1"))
})

test_that("a version that doesn't exist is an error listing the ones that do", {
  local_install_dir()
  local_mocked_bindings(
    release_assets = function(version) NULL,   # 404
    release_tags   = function() c("sf_19", "sf_17.1", "sf_17", "sf_16", "sf_15", "sf_11"),
    sf_download    = function(...) stop("should not download")
  )
  expect_error(
    install_stockfish("18.5", quiet = TRUE),
    "no Stockfish 18.5 release. Versions install_stockfish\\(\\) can install: 19, 17.1, 17, 16\\.",
    class = "stockfishR_no_asset"
  )
  expect_identical(installable_versions(c("sf_10", "sf_16.1", "sf_16", "nightly", "sf_17")), c("17", "16.1", "16"))
})

test_that("verify_engine() returns the id, or NA for a binary that fails", {
  engine <- skip_if_no_engine()
  expect_match(verify_engine(engine), "^Stockfish")
  skip_on_os("windows")
  broken <- withr::local_tempfile()
  writeLines(c("#!/bin/sh", "exit 1"), broken)
  expect_identical(verify_engine(broken), NA_character_)
})

# ---- Real download (opt-in) ------------------------------------------------

test_that("a real install from GitHub works", {
  skip_if_not(
    identical(Sys.getenv("STOCKFISHR_TEST_DOWNLOAD"), "true"),
    "Set STOCKFISHR_TEST_DOWNLOAD=true to test real downloads"
  )
  skip_on_cran()
  local_install_dir()
  path <- install_stockfish(quiet = TRUE)
  expect_true(file.exists(path))
  expect_match(verify_engine(path), "^Stockfish")

  # Older releases (one build per instruction set) install side by side
  for (v in c("16", "17")) {
    p <- install_stockfish(v, quiet = TRUE)
    expect_identical(p, stockfish_path(version = v))
    expect_match(verify_engine(p), paste0("^Stockfish ", v))
  }
  expect_true(all(c("16", "17") %in% stockfish_installed()$version))
})

test_that("uninstalling a version leaves a shared engine from another one running", {
  skip_on_os("windows")
  engine <- skip_if_no_engine()
  dir    <- local_install_dir()
  # "stockfish-17" is a prefix of "stockfish-17.1": only the exact
  # directory counts
  for (v in c("17", "17.1")) {
    dir.create(file.path(dir, paste0("stockfish-", v)), recursive = TRUE)
    file.copy(engine, file.path(dir, paste0("stockfish-", v), engine_exe_name()))
  }
  sf  <- Stockfish$new(file.path(dir, "stockfish-17.1", engine_exe_name()), threads = 1, hash = 16)
  withr::defer(sf$quit())
  old <- the$engine
  the$engine <- sf
  withr::defer(the$engine <- old)

  uninstall_stockfish("17")
  expect_identical(the$engine, sf)
  expect_true(sf$is_alive())

  uninstall_stockfish("17.1")
  expect_null(the$engine)
  expect_false(sf$is_alive())
})

test_that("stockfish_installed() marks the active engine", {
  skip_on_os("windows")
  engine <- skip_if_no_engine()
  dir    <- local_install_dir()
  old    <- the$engine
  the$engine <- NULL
  withr::defer(the$engine <- old)

  # Nothing installed: an empty data frame that still has the column
  expect_identical(stockfish_installed()$active, logical())

  for (v in c("16", "17")) {
    dir.create(file.path(dir, paste0("stockfish-", v)), recursive = TRUE)
    file.copy(engine, file.path(dir, paste0("stockfish-", v), engine_exe_name()))
  }

  # No default running: the one stockfish_path() picks, the newest
  inst <- stockfish_installed()
  expect_identical(inst$version, c("17", "16"))
  expect_identical(inst$active, c(TRUE, FALSE))

  # A running default engine wins over stockfish_path()
  sf_set_default(version = "16")
  withr::defer(sf_set_default(NULL))
  expect_identical(stockfish_installed()$active, c(FALSE, TRUE))

  # An engine set elsewhere is not one of these: no row is active
  sf_set_default(NULL)
  withr::local_options(stockfishR.path = engine)
  expect_identical(stockfish_installed()$active, c(FALSE, FALSE))
})

test_that("sf_set_default(version =) starts an installed version", {
  skip_on_os("windows")
  engine <- skip_if_no_engine()
  dir    <- local_install_dir()
  old    <- the$engine
  the$engine <- NULL
  withr::defer(the$engine <- old)
  withr::defer(sf_set_default(NULL))

  # None installed
  expect_error(sf_set_default(version = "17"), "None are installed", class = "stockfishR_no_engine")

  for (v in c("16", "17")) {
    dir.create(file.path(dir, paste0("stockfish-", v)), recursive = TRUE)
    file.copy(engine, file.path(dir, paste0("stockfish-", v), engine_exe_name()))
  }
  sf_set_default(version = "16")
  expect_identical(dirname(sf_default()$path), normalizePath(file.path(dir, "stockfish-16")))

  # Switching stops the old one
  first <- sf_default()
  expect_identical(sf_set_default(version = 17), first)
  expect_false(first$is_alive())
  expect_identical(dirname(sf_default()$path), normalizePath(file.path(dir, "stockfish-17")))

  # A missing version lists the installed ones, without paths
  err <- expect_error(sf_set_default(version = "15"), class = "stockfishR_no_engine")
  expect_match(conditionMessage(err), "Installed: 17, 16")
  expect_match(conditionMessage(err), "stockfish_installed()", fixed = TRUE)
  expect_no_match(conditionMessage(err), dir, fixed = TRUE)

  # Argument checks
  expect_error(sf_set_default(), class = "stockfishR_bad_argument")
  expect_error(sf_set_default(NULL, version = "17"), class = "stockfishR_bad_argument")
  expect_error(sf_set_default(version = c("16", "17")), class = "stockfishR_bad_argument")
})
