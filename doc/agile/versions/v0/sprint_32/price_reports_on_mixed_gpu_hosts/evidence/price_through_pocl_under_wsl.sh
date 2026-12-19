#!/bin/bash
# Price scripted trades on the NVIDIA card of a WSL host through PoCL.
#
# Run in a container that has the card:
#   podman run --rm -i --user 0 --entrypoint bash --cpus 4 --memory 6g --device /dev/dxg \
#     -v /usr/lib/wsl:/usr/lib/wsl:ro -v <trial directory>:/trial debian:sid-slim \
#     -s <trade prefix>... < price_through_pocl_under_wsl.sh
#
# The trial directory holds engine/, the unpacked ore-1.8.18.0-gpu-x64-linux.tar.gz, and
# job/Input, the input of a captured report job. The job of the task is
# ebaa87cf-96e8-44e6-b3bd-4a1bd2631c90.
#
# Trades that price:     547d38f3 (window barrier option), 657dd9b2 (rainbow option)
# Trades that abort ORE: cd8247c4 (basket variance swap), a69c9ced (generic barrier option)
#   CUDA_ERROR_LAUNCH_OUT_OF_RESOURCES: too many resources requested for launch
set -eu
[ $# -gt 0 ] || { echo "Name the trades to price, by the start of their ids." >&2; exit 2; }
card="OpenCL/Portable Computing Language/NVIDIA GeForce RTX 3060 Ti"

export DEBIAN_FRONTEND=noninteractive MAMBA_ROOT_PREFIX=/opt/r CONDA_OVERRIDE_CUDA=12.9
apt-get update -qq
apt-get install -y -qq --no-install-recommends curl ca-certificates bzip2 python3
mkdir -p /opt/m /opt/loader /usr/local/cuda/nvvm/libdevice
curl -fsSL https://micro.mamba.pm/api/micromamba/linux-64/latest | tar -xj -C /opt/m bin/micromamba
/opt/m/bin/micromamba create -y -q -p /opt/p -c conda-forge pocl=7.1 pocl-cuda=7.1 ocl-icd
# PoCL looks for libdevice in the CUDA toolkit. Without it no kernel of ORE builds.
/opt/m/bin/micromamba create -y -q --no-deps -p /opt/c -c conda-forge cuda-nvvm-tools=12.9
cp -L /opt/c/nvvm/libdevice/libdevice.10.bc /usr/local/cuda/nvvm/libdevice/
# The other libraries of conda must not hide those of the engine.
ln -s /opt/p/lib/libOpenCL.so.1 /opt/loader/

export TZ=UTC OCL_ICD_VENDORS=/opt/p/etc/OpenCL/vendors POCL_DEVICES=cuda
export LD_LIBRARY_PATH=/opt/loader:/usr/lib/wsl/lib
# The first run compiles the kernels.
for mode in single single single double double cpu cpu; do
    job=/tmp/$mode
    rm -rf "$job"
    mkdir -p "$job/Output"
    cp -r /trial/job/Input "$job/Input"
    cd "$job"
    python3 - "$mode" "$card" "$@" <<'PY'
import re
import sys

mode, card, trades = sys.argv[1], sys.argv[2], tuple(sys.argv[3:])


def edit(path, pattern, replacement, flags=0):
    with open(path) as h:
        text = h.read()
    text, count = re.subn(pattern, replacement, text, flags=flags)
    assert count, pattern
    with open(path, "w") as h:
        h.write(text)


edit("Input/portfolio.xml", r'\s*<Trade id="([^"]+)">.*?</Trade>',
     lambda m: m.group(0) if m.group(1).startswith(trades) else "", re.S)
engine = "Input/pricingengine.xml"
edit(engine, r'(name="UseExternalComputeDevice[^"]*">)[^<]*',
     r"\g<1>" + ("false" if mode == "cpu" else "true"))
edit(engine, r'(name="ExternalComputeDevice">)[^<]*', lambda m: m.group(1) + card)
edit(engine, r'(name="UseDoublePrecisionForExternalCalculation">)[^<]*',
     r"\g<1>" + ("true" if mode == "double" else "false"))
PY
    code=0
    /trial/engine/ore-1.8.18.0-gpu-x64-linux Input/ore.xml > engine.log 2>&1 || code=$?
    echo "== $mode: exit $code, $(grep 'run time' engine.log || grep -o 'CUDA_ERROR.*' engine.log || true)"
    # The cumulative pricing time is in microseconds.
    cat Output/pricingstats.csv 2>/dev/null || true
done
