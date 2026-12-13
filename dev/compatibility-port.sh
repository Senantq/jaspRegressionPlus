#!/usr/bin/env bash
# Reuse the validated host library; never rebuild or overwrite the cache implicitly.
set -euo pipefail
root="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd -P)"
sha=d668992267288ea7fbf68e4f14b683886b30a1ab
cache="${JASP_COMPAT_CACHE:-$root/dev/cache/compat-$sha}"
patch="$root/dev/patches/regression-plus-$sha.patch"
mode="${1:-help}"
if [[ "$mode" == prepare ]]; then
    dest="${2:-$cache/port-replay}"
    [[ -f "$patch" ]] || { echo "Missing replay patch: $patch" >&2; exit 1; }
    [[ ! -e "$dest" ]] || { echo "Refusing to overwrite: $dest" >&2; exit 1; }
    git -C "$root" cat-file -e "$sha^{commit}" || { echo "Fetch the pinned upstream commit first: $sha" >&2; exit 1; }
    mkdir -p "$(dirname "$dest")"
    git -C "$root" worktree add --detach "$dest" "$sha"
    git -C "$dest" apply --check "$patch"
    git -C "$dest" apply "$patch"
    echo "Prepared $dest; original port.path unchanged."
    echo 'Set JASP_PORT to the new path for install and tests.'
    exit 0
fi
case "$mode" in
    install|numeric|turbines|glm|plots|bayesian|examples|full|audit) ;;
    *) echo "Usage: $0 {prepare [PATH]|install|numeric|turbines|glm|plots|bayesian|examples|full|audit}"; exit 2 ;;
esac
lib="$cache/library"
[[ -d "$lib" ]] || { echo "Missing compatibility library: $lib" >&2; exit 1; }
if [[ -n "${JASP_PORT:-}" ]]; then port="$JASP_PORT"; else port="$(cat "$cache/port.path")"; fi
port="$(cd "$port" && pwd -P)"
grep -qx 'Package: jaspRegressionPlus' "$port/DESCRIPTION" || { echo 'Expected Regression Plus source' >&2; exit 1; }
# The tests must not load a locally installed official Regression by mistake.
if grep -RnE '\bjaspRegression\b' "$port/tests" --include='*.R'; then
    echo 'Legacy package references in tests; review before testing.' >&2; exit 1
fi
if [[ "$mode" == audit ]]; then
    python3 "$port/tools/audit_module.py" --root "$port"
    python3 "$port/tools/repoint_examples.py" --root "$port"
    exit 0
fi
rscript="${JASP_RSCRIPT:-$HOME/.local/share/rig/r/4.5.2/lib/R/bin/Rscript}"
rscript="$(command -v "$rscript")"
export QT_QPA_PLATFORM=offscreen NOT_CRAN=true CI=true TESTTHAT_PARALLEL=false
export OMP_NUM_THREADS=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1
export R_LIBS="$lib" R_LIBS_USER="$lib" R_MAKEVARS_USER="$root/dev/Makevars"
log="$cache/port-$mode-$(date +%Y%m%d-%H%M%S).log"
if [[ "$mode" == install ]]; then
    "$(dirname "$rscript")/R" CMD INSTALL --preclean --library="$lib" "$port" 2>&1 | tee "$log"
else
    "$rscript" --vanilla "$root/dev/compatibility-test.R" "$lib" "$port" "$mode" 2>&1 | tee "$log"
fi
