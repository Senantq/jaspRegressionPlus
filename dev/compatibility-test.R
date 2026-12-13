args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
lib <- normalizePath(args[1], mustWork = TRUE)
target <- normalizePath(args[2], mustWork = TRUE)
mode <- args[3]
.libPaths(c(lib, .Library), include.site = FALSE)
Sys.setenv(R_LIBS = lib, R_LIBS_USER = lib)
setwd(target)
for (p in c("jaspBase", "jaspTools", "jaspSyntax")) {
  info <- packageDescription(p, lib.loc = lib)
  if (!is.list(info)) stop("Missing trial package: ", p)
  message(p, ": ", info$Version, " / ", info$RemoteSha)
}
options(error = NULL)
# Optional tracing leaves jsonlite's method and error behaviour unchanged.
# Enable only for a targeted reproduction, not the normal test suite.
if (identical(Sys.getenv("JASP_TRACE_JSON"), "1")) {
  ns <- asNamespace("jsonlite")
  trace("asJSON", signature = "ANY", where = ns, print = FALSE,
        tracer = quote(if (is.expression(x)) {
          message("JSON expression serialization: ", paste(deparse(x), collapse = " "))
          print(sys.calls())
        }))
}
library(jaspTools)
if (mode == "setup") {
  jaspTools::setupJaspTools(installJaspModules = FALSE, installJaspCorePkgs = FALSE)
} else if (mode == "full") {
  jaspTools::setPkgOption("module.dirs", target)
  source("tests/testthat.R")
} else if (mode == "numeric") {
  source("tools/validate_glm.R")
} else if (mode %in% c("glm", "turbines", "plots", "bayesian", "examples")) {
  jaspTools::setPkgOption("module.dirs", target)
  package <- read.dcf("DESCRIPTION", fields = "Package")[[1L]]
  library(package, character.only = TRUE, lib.loc = lib)
  message("Testing installed package: ", find.package(package))
  filter <- switch(mode,
    glm = "^generalizedlinearmodel(-unit)?$",
    turbines = "^example-Turbines$",
    plots = "^plotRecipes$",
    bayesian = "^regressionlinearbayesian$",
    examples = "^example-")
  testFiles <- list.files("tests/testthat", pattern = "^test-.*[.]R$")
  contexts <- sub("^test-", "", sub("[.]R$", "", testFiles))
  if (!any(grepl(filter, contexts)))
    stop("No matching test files for mode: ", mode)
  testthat::test_dir("tests/testthat", filter = filter,
                     reporter = "summary", stop_on_failure = TRUE)
} else stop("Unknown trial mode: ", mode)
