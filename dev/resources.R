# Resource policy for local development. No machine-specific compiler flags.
jasp_jobs <- function() {
  cores <- suppressWarnings(parallel::detectCores(logical = TRUE))
  if (length(cores) != 1L || is.na(cores) || cores < 1L) cores <- 1L
  if (Sys.info()[["sysname"]] == "Linux" && nzchar(Sys.which("nproc"))) {
    available <- tryCatch(suppressWarnings(as.integer(system2("nproc", stdout = TRUE))),
                          error = function(e) NA_integer_)
    if (length(available) == 1L && !is.na(available) && available > 0L)
      cores <- min(cores, available)
  }
  # Respect scheduler/cgroup restrictions where parallelly is already installed.
  if (requireNamespace("parallelly", quietly = TRUE)) {
    available <- tryCatch(parallelly::availableCores(), error = function(e) NA_integer_)
    if (length(available) == 1L && !is.na(available) && available > 0L)
      cores <- min(cores, available)
  }
  override <- Sys.getenv("JASP_JOBS")
  if (nzchar(override)) {
    if (!grepl("^[1-9][0-9]*$", override) || is.na(suppressWarnings(as.integer(override))))
      stop("JASP_JOBS must be a positive integer.")
    return(as.integer(min(cores, as.integer(override))))
  }
  jobs <- max(1L, cores - 4L)
  # Linux memory safeguard: allow roughly 2 GiB available per compiler process.
  # This is a conservative heuristic, not a guarantee against OOM.
  if (file.exists("/proc/meminfo")) {
    line <- grep("^MemAvailable:", readLines("/proc/meminfo", warn = FALSE), value = TRUE)
    if (length(line) == 1L) {
      kib <- suppressWarnings(as.numeric(sub("^MemAvailable:[[:space:]]*([0-9]+).*", "\\1", line)))
      if (is.finite(kib)) jobs <- min(jobs, max(1L, floor(kib / (2 * 1024^2))))
    }
  }
  as.integer(jobs)
}

jasp_configure_jobs <- function(mode = c("compile", "packages", "test")) {
  mode <- match.arg(mode)
  jobs <- jasp_jobs()
  # Do not multiply concurrent package installations by concurrent compiler jobs.
  # Older renv versions install packages sequentially. Newer versions also
  # respect RENV_CONFIG_INSTALL_JOBS, set to one for compile mode.
  if (mode == "compile") {
    options(Ncpus = 1L, renv.config.install.jobs = 1L)
    Sys.setenv(MAKEFLAGS = paste0("-j", jobs), RENV_CONFIG_INSTALL_JOBS = "1")
  } else if (mode == "packages") {
    options(Ncpus = jobs, renv.config.install.jobs = jobs)
    Sys.setenv(MAKEFLAGS = "-j1", RENV_CONFIG_INSTALL_JOBS = as.character(jobs))
  } else {
    options(Ncpus = 1L, renv.config.install.jobs = 1L)
    Sys.setenv(MAKEFLAGS = "-j1", RENV_CONFIG_INSTALL_JOBS = "1")
  }
  message("Development resource budget: ", jobs, " worker(s); mode: ", mode)
  invisible(jobs)
}
