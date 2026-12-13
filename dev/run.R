# Native R entry point. Run from the repository root via dev/jasp.
args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 1L, file.exists("DESCRIPTION"))
command <- args[[1L]]
stopifnot(length(args) == if (command == "baseline") 2L else 1L)
source("dev/resources.R")
if (command == "check") {
  files <- list.files(c("R", "dev"), pattern = "[.]R$", full.names = TRUE)
  invisible(lapply(files, function(f) parse(file = f)))
  cat(length(files), "R files parsed successfully.\n")
} else {
  if (!file.exists("renv/activate.R") || !file.exists("renv.lock"))
    stop("The upstream renv activation script and lockfile must be present.")
  options(renv.config.auto.snapshot = FALSE)
  source("renv/activate.R")
  jasp_configure_jobs(if (command %in% c("numeric", "integration", "baseline", "glm")) "test" else "compile")
  # The version in the existing lockfile is the primary reference.
  lock <- renv::lockfile_read("renv.lock")
  if (!identical(as.character(getRversion()), lock$R$Version))
    warning("R version differs from renv.lock: expected ", lock$R$Version,
            ", found ", getRversion(), ". Check compatibility before updating the lock.")
  if (command == "restore") {
    renv::restore(prompt = FALSE)
  } else if (command == "prepare-lock") {
    # Explicit maintainer action, after a successful restore. Do not overwrite renv.lock.
    projectlib <- normalizePath(renv::paths$library(), mustWork = TRUE)
    stopifnot(identical(normalizePath(.libPaths()[1L]), projectlib))
    missing <- c("testthat", "sandwich", "roxygen2", "remotes")
    missing <- missing[!vapply(missing, requireNamespace, logical(1), quietly = TRUE)]
    if (length(missing)) renv::install(missing)
    # Current official repository, not the historical personal fork.
    renv::install("jasp-stats/jaspTools")
    renv::snapshot(type = "all", exclude = "jaspRegressionPlus",
                   lockfile = "dev/renv.candidate.lock", prompt = FALSE)
    message("Review dev/renv.candidate.lock and test before replacing renv.lock.")
  } else if (command == "setup") {
    if (!requireNamespace("jaspTools", quietly = TRUE))
      stop("jaspTools is missing. Maintainers: see the lock preparation section in dev/README.md.")
    jaspTools::setupJaspTools(installJaspModules = FALSE, installJaspCorePkgs = FALSE)
    jaspTools::setPkgOption("module.dirs", normalizePath("."))
  } else if (command == "numeric") {
    source("tools/validate_glm.R")
  } else if (command == "glm") {
    library(jaspTools)
    jaspTools::setPkgOption("module.dirs", normalizePath("."))
    # Use testthat's documented failure gate, without changing expectations.
    testthat::test_dir("tests/testthat", filter = "^generalizedlinearmodel(-unit)?$",
                       reporter = "summary", stop_on_failure = TRUE)
  } else if (command %in% c("integration", "baseline")) {
    if (!requireNamespace("jaspTools", quietly = TRUE)) stop("Run dev/jasp setup first.")
    # For comparison use the same active native libraries but a different module.
    if (command == "baseline") {
      target <- normalizePath(args[[2L]], mustWork = TRUE)
      if (!file.exists(file.path(target, "tests/testthat.R"))) stop("Missing upstream tests.")
      if (identical(target, normalizePath("."))) stop("Use a separate upstream checkout.")
      setwd(target)
    }
    # Match the existing CI entry point; no new test runner or automatic snapshot acceptance.
    for (pkg in c("jaspBase", "jaspTools", "jaspSyntax"))
      message(pkg, ": ", packageVersion(pkg), " [", find.package(pkg), "]")
    jaspTools::setPkgOption("module.dirs", normalizePath("."))
    source("tests/testthat.R")
  } else stop("Unknown command: ", command)
}
