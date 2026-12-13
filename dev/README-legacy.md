# Development environment

Regression Plus uses the existing JASP module development infrastructure. Users who only install the community module do not need these tools.

## Start contributing (native R)

Clone or fork the repository. Open a host terminal in the checkout. Install the R version recorded in `renv.lock`, Git, a C/C++ and Fortran toolchain, and the system libraries required by the locked R packages (on Windows, use the matching Rtools). See the [JASP test guide](https://github.com/jasp-stats/jasp-desktop/blob/development/Docs/development/r-unit-test-guide.md) and [jaspTools installation guide](https://github.com/jasp-stats/jaspTools). The Bash launcher is intended for Linux, macOS and Git Bash on Windows; the R commands are also usable directly from RStudio.

```sh
bash dev/jasp setup
bash dev/jasp check
bash dev/jasp test
```

`setup` restores the existing `renv.lock` into the native project library and initialises jaspTools. It assumes that the lockfile contains the development tools. `test` runs the independent numerical suite and the existing JASP integration suite in separate R processes. Both must succeed. It does not update snapshots automatically. `test-numeric` and `test-integration` run either suite separately.

Open R with `bash dev/jasp r`, or open the project in RStudio. The R-only equivalents, from the checkout root, are `source("renv/activate.R"); renv::restore()` and `jaspTools::setupJaspTools(installJaspModules=FALSE, installJaspCorePkgs=FALSE)`. Then run `source("tools/validate_glm.R")` in a fresh session or `jaspTools::setPkgOption("module.dirs", normalizePath(".")); jaspTools::testAll()` in another fresh session.

## Maintainers: prepare or update the native lockfile

Keep the original lockfile until the new environment passes the tests. First restore the existing lock, then run `bash dev/jasp prepare-lock`. This explicit update installs the development tools from their declared sources (including the current official `jasp-stats/jaspTools` repository) into the native project library, and writes `dev/renv.candidate.lock`. Inspect the package versions, repositories and GitHub commit SHAs; ensure that `jaspTools`, `jaspSyntax`, `testthat`, `sandwich`, `roxygen2` and `remotes` are recorded. Run the tests and only then promote the candidate (`cp dev/renv.candidate.lock renv.lock`). A fresh clone and `bash dev/jasp setup` are the final restoration check. If a package is unavailable, address the reported dependency or system requirement instead of forcing the snapshot. Never snapshot the general user library. The candidate records the actual installed versions; a rolling branch is not itself a reproducible pin.

Keep `DESCRIPTION` as the module dependency declaration; development-only packages belong in Suggests or the development lock, not Imports. If DESCRIPTION still lists the historical jaspTools remote, review and update it to `jasp-stats/jaspTools` in the Remotes field. Review the dependency changes rather than automatically changing all existing versions.

## Optional Linux Flatpak development

Use the separate JASP R runtime when checking the graphical application. `bash dev/jasp flatpak-r` opens it. The native project library is never a substitute for the Flatpak library. For an existing working Flatpak library, run the following in that R console from the module root (adapt the path):

```r
source("dev/flatpak.R")
flatpak_snapshot("~/Desktop/jasp-flatpak-library")
```

Record the host-side application and runtime information with `bash dev/jasp flatpak-info > dev/flatpak-info.txt`. Review `dev/flatpak.lock` and `dev/flatpak-session.txt` before committing. A session record can contain local paths: remove personal paths before sharing it. This lock describes R package sources, not the native ABI or a guaranteed available Flatpak image. On another machine with the matching JASP runtime, open the Flatpak R console and run:

```r
source("dev/flatpak.R")
flatpak_restore("dev/flatpak-local-library")
source("tools/validate_glm.R")
```

The restore deliberately uses a new library and disables the renv cache. If restore fails, inspect the reported package, runtime and system requirements. Old Flatpak commits may no longer be distributed. Keep the existing working library intact. Configure the JASP developer module library path to the restored library when testing the GUI. No global R_LIBS_USER or LD_LIBRARY_PATH changes are necessary.

## Wrappers and CI

Keep the existing `tests/testthat.R`, test fixtures and `.github/workflows/unittests.yml`. The official reusable JASP workflow already provides the CI runner. To integrate the independent numerical suite, add a new `tests/testthat/test-generalizedlinearmodel-numerical.R` which executes `tools/validate_glm.R` in an isolated environment from the module root and converts errors into failing expectations, or add a separate CI step after restoring dependencies. Confirm the actual workflow before changing it. Record the official wrapper generator commit once using `bash dev/jasp record-wrappers /path/to/jasp-actions`. Commit `dev/jasp-actions.ref`. Then `bash dev/jasp wrappers` fetches the exact commit into the ignored `dev/cache` directory and regenerates wrappers with the native R environment. Review the `jaspSyntax` commit and roxygen2 version in the lockfile. Compare regenerated files with the existing wrappers before accepting changes. The generator used for the initial development was paired with jaspSyntax 1.4.8 (Git commit `8535c4e1e4a9632881f6b49db579c57eb7efc9dc`) and roxygen2 8.1.2; the candidate native tool versions may differ and require compatibility tests.

Commit the lockfile, `renv/activate.R`, project activation configuration, test scripts and workflows. Exclude compiled libraries, renv caches, local IDE state, credentials, personal Makevars and machine-specific shell configuration. GitHub Actions should run on code changes and pull requests; frequent scheduled runs are optional. Review all changes before committing.

## Reproducing the validated Flatpak environment

The reference environment uses R 4.5.2 and JASP 0.98.0 beta.
All 26 numerical validation tests passed in this environment.

The following files describe the reference configuration:

- `flatpak.lock`: R package versions and sources.
- `flatpak-info.txt`: JASP version, application commit and runtime.
- `flatpak-session.txt`: R session information.
- `jasp-actions.ref`: exact wrapper generator commit.
- `wrapper-versions.txt`: wrapper development tool versions.

From a host terminal, open the repository and run:

```sh
./dev/jasp flatpak-r
```

Ensure that the R working directory is the repository root.
Then run:

```r
source("dev/flatpak.R")
flatpak_restore()
source("tools/validate_glm.R")
```

The restoration creates a separate project-local library.

Configure JASP to use `dev/flatpak-local-library` when developing
the module through the graphical interface.

The lockfile records package sources and versions rather than
compiled binaries. Successful restoration requires a compatible
Flatpak runtime and access to the recorded package sources.

The reference environment passed the numerical validation suite.
Restoration on a clean machine remains to be validated.

## GitHub authentication

Some development dependencies are hosted on GitHub.

Unauthenticated requests are subject to GitHub API rate limits.
Contributors can use their existing Git credential manager
through the `gitcreds` R package.

Install the package from the project directory:

```sh
Rscript -e 'install.packages("gitcreds", repos="https://cloud.r-project.org")'
```

Alternatively, provide a personal GitHub token through the
`GITHUB_PAT` environment variable.

Keep authentication credentials outside the repository.
Never commit personal access tokens, credential files or
personal `.Renviron` files.

GitHub Actions should use credentials provided by the
continuous integration environment.


## Reproducing the validated Flatpak environment

The reference environment uses R 4.5.2 and JASP 0.98.0 beta.
The numerical validation suite passed all 26 tests in this environment.

The following files describe the reference configuration:

- `flatpak.lock`: R package versions and sources.
- `flatpak-info.txt`: JASP version, application commit and runtime.
- `flatpak-session.txt`: R session information.
- `jasp-actions.ref`: exact wrapper generator commit.
- `wrapper-versions.txt`: wrapper development tool versions.

To reconstruct the environment, open a host terminal from the
repository root:

```sh
bash dev/jasp flatpak-r
source("dev/flatpak.R")
flatpak_restore()
source("tools/validate_glm.R")
cat /etc/os-release
command -v flatpak
cd ~/Desktop/jaspRegressionPlus

./dev/jasp flatpak-info > dev/flatpak-info.tmp \
    && mv dev/flatpak-info.tmp dev/flatpak-info.txt

./dev/jasp record-wrappers ~/Desktop/jasp-actions

chmod +x dev/jasp

R_LIBS_USER="$HOME/Desktop/jasp-wrapper-library" \
Rscript --vanilla -e '
packages <- c("jaspSyntax", "roxygen2", "remotes")

for (pkg in packages) {
  info <- packageDescription(pkg)
  cat(pkg, "\n")
  cat("Version:", info$Version, "\n")

  if (!is.null(info$RemoteSha)) {
    cat("Git SHA:", info$RemoteSha, "\n")
  }

  cat("\n")
}
' > dev/wrapper-versions.txt

## Daily development and adaptive parallelism

After the native lockfile and full integration suite have been validated, a new
contributor can run `bash dev/jasp verify` once to restore the locked environment,
initialise the official JASP tools and run both test suites. Use `bash dev/jasp quick`
for daily checks and `bash dev/jasp test` before submitting changes. The quick
suite does not replace the full integration suite. No test snapshots are accepted
by these commands, and a failing full suite remains a failure.

`bash dev/jasp jobs` reports the detected worker budget. Compilation normally
reserves four logical CPUs (at least one worker); on Linux the available memory
heuristic may reduce the count. `JASP_JOBS=4 bash dev/jasp restore` explicitly
limits the budget. The restore uses parallel compilation within each package,
with one package installation at a time to avoid multiplying parallelism.
`bash dev/jasp r` configures parallel package installations instead, with one
compiler job per package. Package caches remain enabled for native R. Tests use
single-threaded BLAS/OpenMP and run sequentially until isolation and compatibility
of the official test suite have been verified. No personal CPU flags are shared.

For GUI development on Linux, `bash dev/jasp flatpak-install /path/to/flatpak-library`
installs the module into an existing Flatpak-specific library. Omitting the path
uses `dev/flatpak-local-library`. The install uses clean compilation to avoid
mixing host and Flatpak object files. Recompilation is unnecessary for ordinary
source-level numerical tests. The native and Flatpak libraries remain separate.

`bash dev/jasp baseline /path/to/upstream-checkout` runs the upstream integration
suite with the active native dependency environment. Use the original fork base
rather than an unrelated recent upstream revision. Compare failures by test name
and expectation; never accept changed snapshots simply to obtain a green run.
A clean restoration and the full test suite are release gates.

## Compatibility checks

Run `bash dev/jasp compatibility-report` to record the exact installed JASP
package revisions and the relevant test source. The local report is stored
under `dev/cache/`; review it before sharing.

Run `bash dev/jasp compatibility-trial` to test an independent native library
against an exact official upstream Regression revision and its lockfile.
The trial checks the R version and the recorded tool revisions, restores
packages from the lockfile, tests upstream and then the original fork base.
Only if both controls pass does it run the fork's GLM tests. It does not
change either reference lockfile or accept test snapshots. Cached packages
are copied to the trial library rather than shared through symlinks.
The trial is diagnostic; its successful completion alone is not a release
gate. A complete fork test, fresh restoration and GUI check remain necessary.

## Pinned upstream port (December 2026)

The matched official upstream revision is
`d668992267288ea7fbf68e4f14b683886b30a1ab`. With the trial library, its full
suite reported 767 passing assertions, 25 warnings, one skip and zero failures.
The original fork base failed 88 assertions in that same environment. The
Regression Plus port reported 806 passes and two obsolete Turbines assertions.
The pinned replay patch preserves the complete port and its namespace fixes;
it excludes generated logs, proposed snapshots and accidental terminal output.
It is not a merge into the old source branch, nor a newly validated lockfile.

From the main repository, after applying both incremental correction patches:

```sh
bash dev/jasp compatibility-port install
bash dev/jasp compatibility-port turbines
bash dev/jasp compatibility-port glm
bash dev/jasp compatibility-port bayesian
bash dev/jasp compatibility-port plots
bash dev/jasp compatibility-port numeric
bash dev/jasp compatibility-port full
```

The command reads `port.path` from the existing compatibility cache by default.
Set `JASP_PORT` to test a different checkout, `JASP_COMPAT_CACHE` for a different
compatibility cache, and `JASP_RSCRIPT` for the appropriate host R executable.
Installation is explicit; individual test commands never reinstall dependencies.
Every command writes a timestamped log. Use `JASP_TRACE_JSON=1` with `turbines`
to investigate the inherited jsonlite expression serialization message.

To reproduce the corrected port without touching the old one:

```sh
bash dev/jasp compatibility-port prepare
export JASP_PORT="$PWD/dev/cache/compat-d668992267288ea7fbf68e4f14b683886b30a1ab/port-replay"
bash dev/jasp compatibility-port install
bash dev/jasp compatibility-port full
```

The replay uses the existing compatibility library. Preserve its generated
`compatibility.lock` separately after reviewing it for machine-specific paths.
A clean restoration of that lock and a GUI test are separate release gates.

The example migration tool changes only saved Regression module IDs; the
original analysis versions, options, datasets and resources are kept. First run
it without `--apply` to audit. After the targeted tests pass, migrate the
examples, reinstall the port (the data library is installed with the package)
and run `examples` and `full` again. Check opening and recalculating the examples
in JASP. Do not edit the historical fixtures in `tests/upgrades`.

```sh
PORT="$(cat dev/cache/compat-d668992267288ea7fbf68e4f14b683886b30a1ab/port.path)"
python3 "$PORT/tools/repoint_examples.py" --root "$PORT"
python3 "$PORT/tools/repoint_examples.py" --root "$PORT" --apply
```

The inherited warnings and four visual changes also occurred in official
upstream with the matched dependency stack. No snapshot has been accepted or
replaced. The collision guards and ignored histogram aesthetic have been
corrected locally; test the changes in the real JASP environment. The remaining
jsonlite, deprecated dependency APIs and QML runtime messages must be traced or
checked in JASP before claiming a warning-free release.

### Regression Plus in JASP Flatpak beta

Install official Regression in the beta GUI once. Close JASP before rebuilding.
Run `bash dev/jasp flatpak-port` to reuse its binary packages, compile the
validated port inside Flatpak and run a package-load smoke test plus the 27
independent numerical checks. The numerical checks source the build snapshot.
Set the developer library to `~/Desktop/JASP-Development/library` and the
module name to `jaspRegressionPlus`, then load the developer module in JASP.
`bash dev/jasp flatpak-port launch` opens the beta GUI; it does not automate GUI
registration or community archive installation.

Modes: `prepare` links dependencies; `install` prepares and compiles; `test`
checks the last installed snapshot; `all` runs install and test. `JASP_PORT`
selects another corrected source checkout. `JASP_JOBS` controls compiler jobs.
Logs and source snapshots are kept under the workspace. If official dependencies
change, use a fresh `JASP_FLATPAK_WORKSPACE` and update the GUI library path.
The links depend on JASP's binary cache; do not delete it or update modules while
building. Native libraries are excluded. This workflow targets beta only and
is not a standalone distribution package or a full integration test suite.
