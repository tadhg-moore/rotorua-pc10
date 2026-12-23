#!/bin/bash
# R (with ncdf4 and digest) and the shared libraries the Linux GLM build needs, from conda-forge, without root.
#   bash calibration/transient/setup_linux.sh [dir]        default dir: ~/.cache/rotorua-glm-env
# Prints the two lines to run before run_scenarios.R. Repeating it does nothing.
# The build 2026-12-18_zoop-fix links to libnetcdf.so.22, libgd.so.3, libX11.so.6 and libgfortran.so.5.
set -euo pipefail
D=${1:-$HOME/.cache/rotorua-glm-env}
if [ ! -x "$D/env/bin/Rscript" ]; then
  mkdir -p "$D"
  curl -fsSL -o "$D/mm.tar.bz2" https://conda.anaconda.org/conda-forge/linux-64/micromamba-2.0.5-0.tar.bz2
  echo "bfc2e3a414d651af7508c49998a12b5cf3c7029d56c5ef37c9a3248cd7faef78  $D/mm.tar.bz2" | sha256sum -c --quiet
  python3 -c "import tarfile,sys; tarfile.open(sys.argv[1]).extract('bin/micromamba', sys.argv[2])" "$D/mm.tar.bz2" "$D"
  # exact package builds from the lock file. To move to newer ones, install by name, rerun the comparison with the Windows reference, and save a new lock:
  #   r-base r-ncdf4 r-digest r-here libnetcdf=4.9.3 libgd xorg-libx11 libgfortran5
  "$D/bin/micromamba" create -y -q -p "$D/env" -f "$(dirname "$0")/environment-linux-64.lock"
fi
echo "export PATH=$D/env/bin:\$PATH"
echo "export GLM_LIB_PATH=$D/env/lib"
