#!/usr/bin/env bash
# Build the validated port with JASP's own Flatpak R and binary dependencies.
set -euo pipefail
root="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd -P)"
sha=d668992267288ea7fbf68e4f14b683886b30a1ab
cache="${JASP_COMPAT_CACHE:-$root/dev/cache/compat-$sha}"
branch="${JASP_FLATPAK_BRANCH:-beta}"
app=org.jaspstats.JASP
workspace="${JASP_FLATPAK_WORKSPACE:-$HOME/Desktop/JASP-Development}"
lib="$workspace/library"
official="${JASP_FLATPAK_OFFICIAL_LIB:-$HOME/.var/app/$app/data/JASP/JASP/Modules/module_libs/jaspRegression}"
mode="${1:-all}"
fail() { echo "ERROR: $*" >&2; exit 1; }
case "$mode" in prepare|install|test|all|launch) ;; *) fail 'Usage: flatpak-port {prepare|install|test|all|launch}' ;; esac
if [[ "$mode" == launch ]]; then
    [[ -f "$lib/jaspRegressionPlus/Description.qml" ]] || fail 'Install Regression Plus first.'
    exec flatpak run --branch="$branch" "$app"
fi
[[ "$branch" == beta ]] || fail 'This workflow is validated only for beta; use a separate workflow for stable.'
command -v flatpak >/dev/null || fail 'Flatpak not found.'
flatpak info "$app//$branch" >/dev/null
mkdir -p "$workspace/logs" "$workspace/sources"
workspace="$(cd "$workspace" && pwd -P)"
lib="$workspace/library"
[[ ! -L "$lib" ]] || fail 'Library must not be a symlink.'
mkdir -p "$lib"
exec 9>"$workspace/.build.lock"
flock -n 9 || fail 'Another Flatpak build is running.'
log="$workspace/logs/$mode-$(date +%Y%m%d-%H%M%S)-$$.log"
exec > >(tee -a "$log") 2>&1
printf 'Log: %s\n' "$log"
run_r() {
    flatpak run --branch="$branch" --devel \
        --env=R_LIBS="$lib" --env=R_LIBS_USER="$lib" --env=R_LIBS_SITE= \
        --env=R_MAKEVARS_USER=/dev/null --env=RENV_CONFIG_AUTOLOADER_ENABLED=false \
        --env=OMP_NUM_THREADS=1 --env=OPENBLAS_NUM_THREADS=1 --env=MKL_NUM_THREADS=1 \
        --env=JASP_JOBS="${JASP_JOBS:-}" \
        --command=/app/lib64/R/bin/Rscript "$app" --vanilla "$@"
}
prepare() {
    [[ -f "$official/jaspRegression/DESCRIPTION" ]] || fail 'Install official Regression in JASP beta first.'
    [[ ! -L "$lib/jaspRegressionPlus" ]] || fail 'Regression Plus must not be a symbolic link.'
    [[ ! -e "$lib/jaspRegression" && ! -L "$lib/jaspRegression" ]] || fail 'Official Regression must not be present in developer library.'
    # Validate all destinations before creating links. Never overwrite a package or
    # silently switch an existing library to a different dependency snapshot.
    for pkg in "$official"/*; do
        name="${pkg##*/}"
        [[ "$name" != jaspRegression && "$name" != jaspRegressionPlus ]] || continue
        [[ -f "$pkg/DESCRIPTION" ]] || continue
        target="$(realpath -e "$pkg")"
        if [[ -e "$lib/$name" || -L "$lib/$name" ]]; then
            [[ -L "$lib/$name" && "$(realpath -e "$lib/$name")" == "$target" ]] || fail "Dependency changed: $name. Choose a new JASP_FLATPAK_WORKSPACE rather than overwriting."
        fi
    done
    for pkg in "$official"/*; do
        name="${pkg##*/}"
        [[ "$name" != jaspRegression && "$name" != jaspRegressionPlus ]] || continue
        [[ -f "$pkg/DESCRIPTION" ]] || continue
        [[ -L "$lib/$name" ]] || ln -s "$(realpath -e "$pkg")" "$lib/$name"
    done
    # Refuse stale extra links from an older official library.
    for pkg in "$lib"/*; do
        [[ -L "$pkg" ]] || continue
        name="${pkg##*/}"
        [[ -f "$official/$name/DESCRIPTION" && "$(realpath -e "$pkg")" == "$(realpath -e "$official/$name")" ]] || fail "Stale dependency: $name. Choose a new workspace."
    done
    echo "Dependency library ready: $lib"
}
install() {
    prepare
    if [[ -n "${JASP_PORT:-}" ]]; then port="$JASP_PORT"; else port="$(cat "$cache/port.path")"; fi
    port="$(cd "$port" && pwd -P)"
    grep -qx 'Package: jaspRegressionPlus' "$port/DESCRIPTION" || fail 'Expected Regression Plus source.'
    [[ -f "$port/tools/validate_glm.R" && -f "$port/tools/repoint_examples.py" ]] || fail 'Use the corrected port, not the old source.'
    source_dir="$(mktemp -d "$workspace/sources/port-XXXXXXXX")"
    rsync -a --exclude='.git' --exclude='renv/' --exclude='.Rproj.user' \
        --exclude='*.o' --exclude='*.so' --exclude='*.new.svg' --exclude='*.new.rds' \
        --exclude='*.Rout.fail' "$port/" "$source_dir/"
    python3 "$source_dir/tools/repoint_examples.py" --root "$source_dir" --apply
    run_r - "$source_dir" "$lib" "$root/dev/resources.R" <<'RSCRIPT'
args <- commandArgs(TRUE)
src <- args[1]; lib <- args[2]
stopifnot(startsWith(R.home(), '/app/'))
.libPaths(c(lib, .Library), include.site = FALSE)
stopifnot(identical(normalizePath(.libPaths()[1]), normalizePath(lib)))
d <- read.dcf(file.path(src, 'DESCRIPTION'))
fields <- intersect(c('Depends', 'Imports', 'LinkingTo'), colnames(d))
deps <- unique(sub('\\s*\\(.*\\)', '', trimws(unlist(strsplit(paste(d[1, fields], collapse=','), ',')))))
deps <- setdiff(deps, c('R', ''))
missing <- setdiff(deps, rownames(installed.packages()))
if (length(missing)) stop('Missing dependencies: ', paste(missing, collapse=', '))
stopifnot(requireNamespace('jaspGraphs', quietly=TRUE),
          'materializeJaspPlotRecipe' %in% getNamespaceExports('jaspGraphs'))
source(args[3]); jasp_configure_jobs('compile')
status <- system2(file.path(R.home('bin'), 'R'), c('CMD', 'INSTALL', '--preclean',
                  shQuote(paste0('--library=', lib)), shQuote(src)))
if (status != 0L) quit(save='no', status=status)
RSCRIPT
    printf '%s\n' "$source_dir" > "$workspace/installed-source.path.tmp"
    mv "$workspace/installed-source.path.tmp" "$workspace/installed-source.path"
    echo "Installed source snapshot: $source_dir"
}
test_port() {
    [[ -f "$workspace/installed-source.path" ]] || fail 'Run install first.'
    source_dir="$(cat "$workspace/installed-source.path")"
    run_r - "$source_dir" "$lib" <<'RSCRIPT'
args <- commandArgs(TRUE)
.libPaths(c(args[2], .Library), include.site=FALSE)
stopifnot(startsWith(R.home(), '/app/'))
library(jaspRegressionPlus, lib.loc=args[2])
for (f in c('Description.qml', 'icons', 'qml', 'Meta'))
    stopifnot(file.exists(system.file(f, package='jaspRegressionPlus')))
cat('Installed module:', find.package('jaspRegressionPlus'), '\n')
print(sessionInfo())
# Independent numerical tests intentionally source the exact build snapshot.
setwd(args[1]); source('tools/validate_glm.R')
RSCRIPT
}
case "$mode" in
    prepare) prepare ;;
    install) install ;;
    test) test_port ;;
    all) install; test_port ;;
esac
printf '\nDeveloper path: %s\nModule name: jaspRegressionPlus\n' "$lib"
