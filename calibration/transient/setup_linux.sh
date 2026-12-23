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
  python3 -c "import tarfile,sys; tarfile.open(sys.argv[1]).extract('bin/micromamba', sys.argv[2])" "$D/mm.tar.bz2" "$D"
  "$D/bin/micromamba" create -y -q -p "$D/env" -c conda-forge r-base r-ncdf4 r-digest r-here "libnetcdf=4.9.3" libgd xorg-libx11 libgfortran5
fi
echo "export PATH=$D/env/bin:\$PATH"
echo "export GLM_LIB_PATH=$D/env/lib"
