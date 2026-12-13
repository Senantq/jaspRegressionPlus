# Used only by dev/jasp r. Preserve the project's renv activation.
if (identical(normalizePath(getwd()), normalizePath(Sys.getenv("JASP_DEV_ROOT"), mustWork = FALSE))) {
  if (file.exists(".Rprofile")) source(".Rprofile")
  source("dev/resources.R")
  jasp_configure_jobs("packages")
}
