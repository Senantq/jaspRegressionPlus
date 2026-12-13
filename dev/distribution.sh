#!/usr/bin/env bash
set -euo pipefail
source "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd -P)/build-resources.sh"
root=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd -P)
mode=${1:?build or bundle}
pkg=$(awk '/^Package:/{print $2}' "$root/DESCRIPTION")
branch=${JASP_FLATPAK_BRANCH:-beta}
base=${JASP_DISTRIBUTION_DIR:-$HOME/Desktop/JASP-Distribution}
mkdir -p "$base"
base=$(realpath "$base")
run=$(mktemp -d "$base/${pkg}-${mode}-XXXXXXXX")
mkdir -p "$run/source/$pkg" "$run/result" "$run/work"

tools="$run/tools"

if [[ $mode == bundle || $mode == lock ]]; then
    : "${JASP_MODULE_TOOLS_REF:?Set JASP_MODULE_TOOLS_REF}"

    [[ $JASP_MODULE_TOOLS_REF =~ ^[0-9a-f]{40}$ ]] || exit 2

    runtime_key="$(
        {
            flatpak info --show-commit "org.jaspstats.JASP//$branch"
            flatpak info --show-runtime "org.jaspstats.JASP//$branch"
            flatpak info --show-sdk "org.jaspstats.JASP//$branch"
        } | sha256sum | cut -c1-16
    )"

    tools="$base/tools/$branch-$runtime_key-$JASP_MODULE_TOOLS_REF"

    mkdir -p "$tools" "$base/cache"

    exec 9>"$tools/.build.lock"
    flock 9
fi

mkdir -p "$tools"
# Work from a committed snapshot, never from a legacy port or dirty tree.
[[ -z $(git -C "$root" status --porcelain) ]] || { echo 'Commit or stash changes before building a distribution snapshot.' >&2; exit 1; }
git -C "$root" archive HEAD | tar -xf - -C "$run/source/$pkg"
if [[ $pkg == jaspRegressionPlus ]]; then python3 "$run/source/$pkg/tools/repoint_examples.py" --root "$run/source/$pkg" --apply; fi
printf 'commit=%s\n' "$(git -C "$root" rev-parse HEAD)" > "$run/result/build-info.txt"
flatpak info "org.jaspstats.JASP//$branch" >> "$run/result/build-info.txt"
printf 'Build workspace: %s\n' "$run"
exec > >(tee "$run/build.log") 2>&1
r() { flatpak run --branch="$branch" --devel --env=USE_BUNDLED_LIBUV=1 --env=R_LIBS_USER="$tools" --env=R_LIBS_SITE= --env=R_LIBS= --env=R_MAKEVARS_USER=/dev/null --env=RENV_CONFIG_AUTOLOADER_ENABLED=false --env=MAKEFLAGS="$MAKEFLAGS" --env=RENV_CONFIG_INSTALL_JOBS="$JASP_PACKAGE_JOBS" --env=CMAKE_BUILD_PARALLEL_LEVEL="$JASP_MAKE_JOBS" --env=JASP_JOBS="$JASP_JOBS" --env=JASP_PACKAGE_JOBS="$JASP_PACKAGE_JOBS" --env=JASP_MAKE_JOBS="$JASP_MAKE_JOBS" --env=OMP_NUM_THREADS=1 --env=OMP_THREAD_LIMIT=1 --env=OPENBLAS_NUM_THREADS=1 --env=MKL_NUM_THREADS=1 --env=BLIS_NUM_THREADS=1 --command=/app/lib64/R/bin/Rscript org.jaspstats.JASP --vanilla "$@"; }
case "$mode" in
 build) r - "$run/source/$pkg" "$run/result" <<'RS'
a <- commandArgs(TRUE); setwd(a[2]); quit(status=system2(file.path(R.home('bin'),'R'),c('CMD','build','--no-build-vignettes','--no-manual','--no-resave-data',shQuote(a[1]))))
RS
 ;;
 bundle|lock) : "${JASP_MODULE_TOOLS_REF:?Set JASP_MODULE_TOOLS_REF to a reviewed jaspModuleTools commit SHA}"
 [[ $JASP_MODULE_TOOLS_REF =~ ^[0-9a-f]{40}$ ]] || exit 2
 r - "$run/source/$pkg" "$run/work" "$run/result" "$tools" "$JASP_MODULE_TOOLS_REF" "${JASP_TARGET_VERSION:-development}" "$mode" <<'RS'
a <- commandArgs(TRUE); .libPaths(c(a[4],.Library),include.site=FALSE)
options(repos=c(CRAN='https://cloud.r-project.org'),Ncpus=as.integer(Sys.getenv('JASP_PACKAGE_JOBS','1')),renv.config.install.jobs=as.integer(Sys.getenv('JASP_PACKAGE_JOBS','1')),warn=1)
if (!requireNamespace('remotes', quietly=TRUE))
    install.packages('remotes', lib=a[4])

ready <- requireNamespace('jaspModuleTools', quietly=TRUE)

if (ready) {
    sha <- packageDescription('jaspModuleTools',
                              lib.loc=a[4])$RemoteSha
    ready <- identical(tolower(sha), tolower(a[5]))
}

if (!ready) {
    remotes::install_github(
        paste0('jasp-stats/jaspModuleTools@', a[5]),
        lib=a[4],
        upgrade='never',
        dependencies=NA
    )
} else {
    message('Reusing shared jaspModuleTools: ', a[4])
}

options(warn=1)
setwd(a[2]); if (a[7] == 'lock') { setwd(dirname(a[1])); jaspModuleTools::updateLockfile(basename(a[1])); stopifnot(file.copy(file.path(a[1],'renv.lock'),file.path(a[3],'renv.candidate.lock'))); quit(status=0) }
if (!file.exists(file.path(a[1],'renv.lock'))) stop('Missing lockfile')
d <- read.dcf(file.path(a[1],'DESCRIPTION'))
f <- intersect(c('Depends','Imports','LinkingTo'),colnames(d))
deps <- unique(sub(' *\\(.*$', '', trimws(strsplit(paste(d[1,f],collapse=','),',')[[1]])))
base <- rownames(installed.packages(priority='base'))
lock <- renv::lockfile_read(file.path(a[1],'renv.lock'))
missing <- setdiff(deps,c('R','',base,names(lock$Packages)))
if (length(missing)) stop('Lockfile lacks: ',paste(missing,collapse=', '),'. Run dev/jasp lock, review, and commit the candidate first.')
jaspModuleTools::compile(moduledir=a[1],workdir=a[2],resultdir=a[3],buildforJaspVersion=a[6],repoName=a[6],useJASPRemoteCellar=FALSE,bundleAll=TRUE)
RS
 if [[ $mode == bundle ]]; then find "$run/result" -type f -name '*.JASPModule' -print | grep . || { echo 'No JASP bundle generated'; exit 1; }; fi;;
 *) exit 2;;
esac
(cd "$run/result"; find . -type f ! -name SHA256SUMS.txt -print0 | sort -z | xargs -0 sha256sum > SHA256SUMS.txt)
echo "Candidate output (not validated): $run/result"
