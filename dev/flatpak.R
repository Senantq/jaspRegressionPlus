flatpak_snapshot <- function(lib = NULL) {

  if (!is.null(lib)) {
    .libPaths(c(path.expand(lib), .libPaths()))
  }

  renv::snapshot(
    library = .libPaths(),
    type = "all",
    exclude = c("jaspRegression", "jaspRegressionPlus"),
    lockfile = "dev/flatpak.lock",
    prompt = FALSE
  )

  writeLines(
    capture.output(sessionInfo()),
    "dev/flatpak-session.txt"
  )

  message("Flatpak environment successfully recorded.")
}

flatpak_restore <- function(lib = "dev/flatpak-local-library") {

  stopifnot(
    startsWith(R.home(), "/app/"),
    file.exists("dev/flatpak.lock")
  )

  Sys.setenv(
    RENV_CONFIG_CACHE_ENABLED = "FALSE",
    R_MAKEVARS_USER = "/dev/null"
  )

  source("dev/resources.R")
  jasp_configure_jobs("compile")
  options(pkgType = "source")

  lib <- path.expand(lib)

  dir.create(
    lib,
    recursive = TRUE,
    showWarnings = FALSE
  )

  lib <- normalizePath(lib, mustWork = TRUE)

  if (length(list.files(lib, all.files = TRUE, no.. = TRUE))) {
    stop("Choose an empty Flatpak-specific library.")
  }

  renv::restore(
    lockfile = "dev/flatpak.lock",
    library = lib,
    prompt = FALSE,
    rebuild = TRUE
  )

  .libPaths(c(lib, .libPaths()))

  install.packages(
    ".",
    repos = NULL,
    type = "source",
    lib = lib,
    INSTALL_opts = "--preclean"
  )

  message("Flatpak environment successfully restored.")

  invisible(lib)
}

# Install the module in the selected runtime, checking the actual exit status.
flatpak_install <- function(lib = "dev/flatpak-local-library") {
  stopifnot(startsWith(R.home(), "/app/"), file.exists("DESCRIPTION"))
  lib <- normalizePath(path.expand(lib), mustWork = TRUE)
  .libPaths(c(lib, .libPaths()))
  source("dev/resources.R")
  jasp_configure_jobs("compile")
  Sys.setenv(R_MAKEVARS_USER = "/dev/null", R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  # Preclean avoids reusing object files compiled under a different ABI.
  status <- system2(file.path(R.home("bin"), "R"),
                    c("CMD", "INSTALL", "--preclean", shQuote(paste0("--library=", lib)), shQuote(normalizePath("."))))
  if (status != 0L) stop("R CMD INSTALL failed with exit status ", status)
  invisible(lib)
}
