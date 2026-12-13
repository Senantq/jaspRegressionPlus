# Report installed versions and exact source context; no credentials or environment dump.
source("renv/activate.R")
dir.create("dev/cache", recursive = TRUE, showWarnings = FALSE)
path <- "dev/cache/compatibility-report.txt"
writeLines(capture.output({
  cat("R:", as.character(getRversion()), "\n")
  pkgs <- c("jaspBase", "jaspTools", "jaspSyntax", "jaspGraphs", "jaspAnova", "jaspDescriptives", "jaspTTests", "testthat", "jsonlite", "ggplot2", "vdiffr", "emmeans", "renv")
  locks <- c("renv.lock", "dev/renv.candidate.lock", "dev/flatpak.lock")
  for (p in pkgs) {
    cat("\nPACKAGE:", p, "\n")
    info <- tryCatch(suppressWarnings(packageDescription(p)), error = function(e) NULL)
    if (is.list(info)) print(info[intersect(c("Version", "RemoteUsername", "RemoteRepo", "RemoteRef", "RemoteSha", "Built"), names(info))])
    for (f in locks[file.exists(locks)]) {
      rec <- renv::lockfile_read(f)$Packages[[p]]
      cat(f, ": ")
      if (is.null(rec)) cat("not recorded\n") else print(rec[intersect(c("Version", "Source", "RemoteUsername", "RemoteRepo", "RemoteRef", "RemoteSha"), names(rec))])
    }
  }
  for (name in c("runAnalysis", "runAnalysisWithOlderJaspBase", "loadCorrectDataset", "testAnalysis", "runTestsTravis", "setupJaspTools")) {
    cat("\n--- jaspTools::", name, " ---\n", sep = "")
    fun <- get0(name, envir = asNamespace("jaspTools"), inherits = FALSE)
    if (is.function(fun)) print(fun)
  }
  for (f in c("tests/testthat/test-generalizedlinearmodel.R", "tests/testthat/helper-regression.R", "tests/testthat.R", ".github/workflows/unittests.yml", "DESCRIPTION", "dev/run.R", "dev/jasp")) {
    if (file.exists(f)) {
      cat("\n--- ", f, " ---\n", sep = "")
      cat(sprintf("%4d %s", seq_along(readLines(f, warn = FALSE)), readLines(f, warn = FALSE)), sep = "\n")
    }
  }
  cat("\n--- Regression Plus GLM goodness-of-fit helper ---\n")
  env <- new.env(parent = globalenv())
  sys.source("R/generalizedlinearmodel.R", envir = env)
  if (exists(".glmChiSquareGofAvailable", env, inherits = FALSE)) print(env$.glmChiSquareGofAvailable)
}), path)
cat("Report: ", normalizePath(path), "\n", sep = "")
