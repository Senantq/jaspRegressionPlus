# Source from build scripts only. Use all CPUs available to the process by default.
# Do not change CPU affinity or impose a fixed upper limit.
if command -v nproc >/dev/null 2>&1; then
    available=$(env -u OMP_NUM_THREADS -u OMP_THREAD_LIMIT nproc)
else
    available=$(getconf _NPROCESSORS_ONLN 2>/dev/null || printf '1\n')
fi
[[ $available =~ ^[1-9][0-9]*$ ]] || available=1
requested=${JASP_JOBS:-$available}
packages=${JASP_PACKAGE_JOBS:-1}
[[ $requested =~ ^[1-9][0-9]*$ && $packages =~ ^[1-9][0-9]*$ ]] || {
    echo 'JASP_JOBS and JASP_PACKAGE_JOBS must be positive integers.' >&2; exit 2;
}
# Respect existing OS/runner restrictions, but never impose an artificial CPU cap.
JASP_JOBS=$(( requested < available ? requested : available ))
JASP_PACKAGE_JOBS=$(( packages < JASP_JOBS ? packages : JASP_JOBS ))
JASP_MAKE_JOBS=$(( JASP_JOBS / JASP_PACKAGE_JOBS ))
export JASP_JOBS JASP_PACKAGE_JOBS JASP_MAKE_JOBS
export MAKEFLAGS="-j$JASP_MAKE_JOBS"
export CMAKE_BUILD_PARALLEL_LEVEL="$JASP_MAKE_JOBS"
export RENV_CONFIG_INSTALL_JOBS="$JASP_PACKAGE_JOBS"
# Avoid nested numerical-library threads during the build, not in interactive JASP.
export OMP_NUM_THREADS=1 OMP_THREAD_LIMIT=1 OPENBLAS_NUM_THREADS=1 MKL_NUM_THREADS=1 BLIS_NUM_THREADS=1
printf 'Build resources: %s available CPU(s); %s requested workers; %s package job(s); %s compiler job(s) per package\n' \
    "$available" "$JASP_JOBS" "$JASP_PACKAGE_JOBS" "$JASP_MAKE_JOBS"
