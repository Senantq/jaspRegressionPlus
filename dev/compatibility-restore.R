args <- commandArgs(trailingOnly = TRUE)

stopifnot(length(args) == 2L)

upstream <- normalizePath(args[1], mustWork = TRUE)
lib <- normalizePath(args[2], mustWork = TRUE)

source("renv/activate.R")
source("dev/resources.R")

jasp_configure_jobs("compile")

official <- renv::lockfile_read(
  file.path(upstream, "renv.lock")
)

if (as.character(getRversion()) != official$R$Version) {
  stop("The official lockfile requires R ", official$R$Version)
}

tools <- c("jaspTools", "jaspSyntax")

has_sha <- function(record) {
  is.list(record) &&
    length(record$RemoteSha) == 1L &&
    grepl("^[0-9a-f]{40}$", record$RemoteSha)
}

missing_tools <- tools[
  !vapply(
    official$Packages[tools],
    has_sha,
    logical(1)
  )
]

trial <- official

if (length(missing_tools)) {

  message(
    "Completing the upstream lockfile with: ",
    paste(missing_tools, collapse = ", ")
  )

  installed <- renv::snapshot(
    packages = missing_tools,
    library = .libPaths(),
    lockfile = NULL,
    prompt = FALSE
  )

  for (pkg in missing_tools) {
    if (!has_sha(installed$Packages[[pkg]])) {
      stop("Cannot identify an exact Git SHA for ", pkg)
    }

    trial$Packages[[pkg]] <- installed$Packages[[pkg]]
  }

  additional <- setdiff(
    names(installed$Packages),
    names(trial$Packages)
  )

  for (pkg in additional) {
    trial$Packages[[pkg]] <- installed$Packages[[pkg]]
  }

  repositories <- installed$R$Repositories

  for (repo in setdiff(
    names(repositories),
    names(trial$R$Repositories)
  )) {
    trial$R$Repositories[[repo]] <- repositories[[repo]]
  }

  message(
    "Additional test dependencies: ",
    paste(additional, collapse = ", ")
  )
}

trial$Packages <- trial$Packages[
  order(names(trial$Packages))
]

for (pkg in c("jaspBase", tools)) {
  rec <- trial$Packages[[pkg]]

  if (!has_sha(rec)) {
    stop("Missing exact Git reference for ", pkg)
  }

  message(pkg, ": ", rec$Version, " / ", rec$RemoteSha)
}

trial_lock <- file.path(
  dirname(lib),
  "compatibility.lock"
)

renv::lockfile_write(
  trial,
  file = trial_lock
)

Sys.setenv(
  RENV_CONFIG_CACHE_SYMLINKS = "FALSE"
)

options(
  renv.config.cache.symlinks = FALSE,
  renv.config.auto.snapshot = FALSE
)

renv::restore(
  project = upstream,
  lockfile = trial_lock,
  library = lib,
  prompt = FALSE,
  clean = TRUE
)
