#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/.."
base=$PWD/castle-engine-output/toolchain
src=$(realpath "${1:?Pass the Free Pascal 3.2.2 source directory}")
mkdir -p "$base/bin"
if patch --dry-run -s -d "$src" -p1 -N < build-scripts/fpc-android.patch; then
    patch -d "$src" -p1 < build-scripts/fpc-android.patch
else
    patch --dry-run -s -d "$src" -p1 -R < build-scripts/fpc-android.patch
fi

for cpu in arm aarch64; do
    case "$cpu" in
        arm) prefix=arm-linux-gnueabi; opt='-Cg -CpARMV7A -CfVFPV3 -CaEABI' ;;
        aarch64) prefix=aarch64-linux-gnu; opt=-Cg ;;
    esac
    bindir=$(dirname "$(command -v "$prefix-as")")
    make -C "$src" -j2 crossinstall OS_TARGET=android CPU_TARGET="$cpu" \
        INSTALL_PREFIX="$base" CROSSBINDIR="$bindir" BINUTILSPREFIX="$prefix-" \
        CROSSOPT="$opt" OPT=-O2
done
install -m 755 build-scripts/fpc "$base/bin/fpc"
