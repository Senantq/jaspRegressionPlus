#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
root="$PWD"
rscript="${JASP_RSCRIPT:-Rscript}"
if [[ -f /.flatpak-info ]]; then echo 'Use a host terminal.' >&2; exit 1; fi
mkdir -p dev/cache
# Exact source reference, recorded locally. Never merge upstream into the fork.
git fetch --no-tags https://github.com/jasp-stats/jaspRegression.git master
sha=$(git rev-parse FETCH_HEAD)
base=$(git merge-base HEAD "$sha")
cache="$root/dev/cache/compat-$sha"
mkdir -p "$cache/library"
upstream="$cache/upstream"
baseline="$cache/fork-base-$base"
if [[ ! -d "$upstream" ]]; then git worktree add --detach "$upstream" "$sha"; fi
if [[ ! -d "$baseline" ]]; then git worktree add --detach "$baseline" "$base"; fi
printf 'Upstream: %s\nFork base: %s\n' "$sha" "$base" | tee "$cache/refs.txt"
export QT_QPA_PLATFORM=offscreen CI=true TESTTHAT_PARALLEL=false
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export RENV_CONFIG_CACHE_SYMLINKS=FALSE
export R_MAKEVARS_USER="$root/dev/Makevars"
"$rscript" --vanilla dev/compatibility-restore.R "$upstream" "$cache/library" 2>&1 | tee "$cache/restore.log"
trial() {
  "$rscript" --vanilla "$root/dev/compatibility-test.R" "$cache/library" "$1" "$2"
}
trial "$upstream" setup 2>&1 | tee "$cache/setup.log"
# First prove that the matched upstream tools can run their own module.
if ! trial "$upstream" full 2>&1 | tee "$cache/upstream.log"; then
  echo "Official upstream tests failed; stop before changing the fork's lockfile. Logs: $cache" >&2
  exit 1
fi
# Same dependency environment, independent process, old upstream source control.
if ! trial "$baseline" full 2>&1 | tee "$cache/fork-base.log"; then
  echo "Original fork-base tests still fail with the matched upstream stack. Logs: $cache" >&2
  exit 1
fi
# Only now test the changed module, without touching its primary library.
trial "$root" glm 2>&1 | tee "$cache/regression-plus-glm.log"
