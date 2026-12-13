# Development of Regression Plus

The main Git checkout is the source of truth. No historical port or compatibility cache is required for the current Flatpak installation. Install the original JASP module first; retain the existing compatible developer library. Run from a host terminal:

```sh
bash dev/jasp install  # compile only; no statistical tests
bash dev/jasp launch   # opens JASP; configure the displayed developer path
bash dev/jasp check    # syntax, Git whitespace and shared-file comparison
bash dev/jasp build    # R source archive from committed HEAD
bash dev/jasp bundle   # experimental Linux Flatpak bundle
```

`JASP_FLATPAK_WORKSPACE` overrides the default workspace. `JASP_FLATPAK_BRANCH` defaults to beta; the existing Regression installer supports beta only. The Mixed Models installer requires the existing developer workspace and uses its private extra-library; it does not bootstrap a new machine. Close JASP before replacing an installed package. The build commands use a separate distribution directory, not the developer library.

## Shared R code

`ResidualDependence.R` and `conditionalDiagnostics.R` are shared verbatim with the sibling Plus checkout. `bash dev/jasp shared check` compares them. After reviewing changes, `bash dev/jasp shared push --confirm` copies from the current checkout to the sibling, refusing uncommitted changes to the destination files. Review and commit both repositories separately.

## Bundle candidates

Review and pin a commit of [jaspModuleTools](https://github.com/jasp-stats/jaspModuleTools). Set `JASP_MODULE_TOOLS_REF` to its full SHA. Set `JASP_TARGET_VERSION` to the intended JASP version/cellar (default `development`). The compiler uses `renv.lock`, so review and update the lock before building. `bash dev/jasp lock` produces a candidate lock in the distribution directory; it never replaces the tracked lock. Compare its versions and commit a reviewed lock before running `bundle`. Linux builds use Flatpak R and source compilation, and may need additional system libraries. Windows and macOS ARM candidates use the manually dispatched GitHub workflow. No automatic release uploads or statistical tests are performed. Validate installation on the exact target platform and JASP version before publication.

## Explicit tests

Run `bash dev/jasp test` for the installed Flatpak snapshot, or `bash dev/jasp native test` for the native numerical and integration suites. Historical compatibility commands remain under `native` and may require reconstructing the archived cache. See [legacy notes](README-legacy.md) for historical details; these are not the current installation procedure.

## Shared distribution toolchain

Both Plus modules reuse a persistent toolchain under
`JASP-Distribution/tools/`.

The tool library is keyed by the Flatpak environment and the pinned
jaspModuleTools Git commit. Runtime dependencies remain isolated in
individual module build workspaces.

The first build installs the toolchain. Subsequent builds reuse it.
A file lock prevents concurrent builds from modifying the shared library.

Removing this generated tool library forces a fresh toolchain installation.
It does not remove installed JASP developer modules.

## Compilation resources

By default, local compilation uses every logical CPU available to the process. No fixed four-CPU cap or CPU-affinity change is imposed. `JASP_JOBS` optionally sets a lower total worker budget. For example, `JASP_JOBS=8 bash dev/jasp bundle` requests eight workers, subject to the existing operating-system constraints. Package installation is sequential by default, allowing a single package compilation to use the entire worker budget. To request parallel package installation where supported, set `JASP_PACKAGE_JOBS` (e.g. `JASP_PACKAGE_JOBS=3 bash dev/jasp bundle`); the Make/CMake worker budget is divided between package jobs. Support for package-level parallelism depends on the installer, and some build stages remain serial. Numerical-library threads are restricted only inside build processes to avoid nested parallelism. No memory-based worker cap is imposed: reduce `JASP_JOBS` if the build exhausts RAM. Windows/macOS workflows detect the available runner CPUs dynamically. The shared toolchain remains versioned and locked between builds; runtime dependencies remain isolated. No automated statistical tests are launched.
