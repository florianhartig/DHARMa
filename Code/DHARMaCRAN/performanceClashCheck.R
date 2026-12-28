# Checks whether a DHARMa change alters the results of the unit tests of the
# reverse dependency performance (easystats), whose tests contain hard-coded
# values from seeded DHARMa runs.
#
# Usage (from the repository root):
#   Rscript Code/DHARMaCRAN/performanceClashCheck.R <baseDir> <newDir> [workDir]
# <baseDir>, <newDir>: DHARMa package source folders (e.g. from
#   `git worktree add` or `git archive`) of the PR base and of the PR head.
# workDir: folder for libraries and results (default: a temporary folder).
#
# Runs all performance test files with NOT_CRAN=true and CI=true (snapshots are
# compared, not written), for performance from CRAN and from GitHub (main), once
# with each DHARMa version, and lists the tests whose result differs.
# Any difference means the change clashes with performance.
# Uses one R process at a time.

args <- commandArgs(TRUE)
stopifnot(length(args) >= 2)
dirs <- c(base = normalizePath(args[1]), new = normalizePath(args[2]))
work <- if (length(args) >= 3) args[3] else file.path(tempdir(), "perfClash")
dir.create(work, showWarnings = FALSE, recursive = TRUE)
work <- normalizePath(work)
options(repos = c(CRAN = "https://cloud.r-project.org"))
rscript <- file.path(R.home("bin"), "Rscript")

lib <- function(...) {
  p <- file.path(work, "lib", ...)
  dir.create(p, showWarnings = FALSE, recursive = TRUE)
  normalizePath(p)
}

# performance sources (CRAN and GitHub) and their test folders
src <- file.path(work, "src"); dir.create(src, showWarnings = FALSE)
cranTar <- download.packages("performance", src, type = "source")[1, 2]
ghTar <- file.path(src, "performance-main.tar.gz")
download.file("https://github.com/easystats/performance/archive/refs/heads/main.tar.gz",
              ghTar, mode = "wb", quiet = TRUE)
untar(cranTar, exdir = file.path(src, "cran"))
untar(ghTar, exdir = file.path(src, "github"))
perfSrc <- c(cran = file.path(src, "cran", "performance"),
             github = list.files(file.path(src, "github"), full.names = TRUE)[1])

# dependencies of performance and its tests in a shared library
shared <- lib("shared")
.libPaths(c(shared, .libPaths()))
needed <- c("insight", "bayestestR", "datawizard", "testthat", "remotes", "glmmTMB",
            "lme4", "MASS", "pscl", "sdmTMB", "withr")
upd <- intersect(needed, rownames(old.packages(lib.loc = .libPaths())))
missing <- setdiff(needed, rownames(installed.packages()))
if (length(c(upd, missing))) install.packages(c(upd, missing), lib = shared)
for (v in names(perfSrc)) {
  remotes::install_deps(perfSrc[[v]], dependencies = NA, lib = shared, upgrade = "never")
  install.packages(perfSrc[[v]], repos = NULL, type = "source", lib = lib("perf", v))
}
for (d in names(dirs))
  install.packages(dirs[[d]], repos = NULL, type = "source", lib = lib("dharma", d))

# all test files (DHARMa is also called inside performance functions), in a
# fresh copy per run: testthat writes missing snapshots (the CRAN tarball has
# none), which would otherwise make the first run fail and the second pass
files <- function(v, d) {
  to <- file.path(work, "tests", paste0(v, "_", d))
  unlink(to, recursive = TRUE); dir.create(to, recursive = TRUE)
  file.copy(file.path(perfSrc[[v]], "tests", "testthat"), to, recursive = TRUE)
  list.files(file.path(to, "testthat"), "^test-.*\\.R$", full.names = TRUE)
}

worker <- file.path(work, "worker.R")
writeLines(c(
  'a <- commandArgs(TRUE); .libPaths(c(a[1], a[2], a[3], .libPaths()))',
  'suppressPackageStartupMessages({library(testthat); library(performance)})',
  'stopifnot(dirname(normalizePath(find.package("DHARMa"), "/")) == normalizePath(a[1], "/"), dirname(normalizePath(find.package("performance"), "/")) == normalizePath(a[2], "/"))',
  'Sys.setenv(NOT_CRAN = "true", CI = "true")',
  'fs <- readLines(a[4]); out <- NULL',
  'for (f in fs) {',
  '  r <- tryCatch(as.data.frame(test_file(f, reporter = "silent", package = "performance", load_package = "none")),',
  '                error = function(e) data.frame(test = paste("FILE ERROR:", conditionMessage(e)), failed = 1, error = TRUE, skipped = FALSE))',
  '  if (nrow(r)) out <- rbind(out, data.frame(file = basename(f), test = r$test, failed = r$failed, error = r$error, skipped = r$skipped))',
  '}',
  'cat("DHARMa", format(packageVersion("DHARMa")), "performance", format(packageVersion("performance")), "\\n")',
  'write.csv(out, a[5], row.names = FALSE)'), worker)

res <- list()
for (v in names(perfSrc)) {
  for (d in names(dirs)) {
    fl <- file.path(work, paste0("files_", v, "_", d, ".txt")); writeLines(files(v, d), fl)
    out <- file.path(work, paste0("res_", v, "_", d, ".csv"))
    unlink(out)
    status <- system2(rscript, c(shQuote(worker), shQuote(lib("dharma", d)), shQuote(lib("perf", v)),
                       shQuote(shared), shQuote(fl), shQuote(out)))
    stopifnot(status == 0, file.exists(out))
    res[[paste(v, d)]] <- read.csv(out)
  }
}

# compare per test
clash <- FALSE
for (v in names(perfSrc)) {
  b <- res[[paste(v, "base")]]; n <- res[[paste(v, "new")]]
  # number repeated test names so that they are matched in order
  b$i <- ave(seq_len(nrow(b)), b$file, b$test, FUN = seq_along)
  n$i <- ave(seq_len(nrow(n)), n$file, n$test, FUN = seq_along)
  key <- c("file", "test", "i")
  m <- merge(b, n, by = key, all = TRUE, suffixes = c(".base", ".new"))
  changed <- m[is.na(m$failed.base) | is.na(m$failed.new) |
            m$failed.base != m$failed.new | m$error.base != m$error.new |
            m$skipped.base != m$skipped.new, ]
  cat("\nperformance", v, ":", length(unique(b$file)), "test files,",
      sum(b$failed), "failures with base,", sum(n$failed), "with new\n")
  if (nrow(changed)) { clash <- TRUE; print(changed, row.names = FALSE) } else cat("no differences\n")
  cat(sum(b$skipped), "tests skipped (missing suggested packages or skip conditions; not compared)\n")
}
cat(if (clash) "\nRESULT: CLASH - the change alters performance test results\n"
    else "\nRESULT: no clash\n")
