#!/usr/bin/env bash
# Licensed under the Apache License, Version 2.0 or the MIT License.
# SPDX-License-Identifier: Apache-2.0 OR MIT
# Copyright Tock Contributors 2026.
#
# Generate the Verilog of the LiteX SoC which `boards/litex/sim` targets, for
# the `litex_sim` board of the integration test harness.
#
# Usage: litex-sim-verilog.sh <output-dir>
#
# This installs the LiteX release of tock-litex in a Python virtual environment
# and runs `litex_sim` with the options documented in boards/litex/sim, without
# compiling the simulation. It writes `sim.v`, its `sim_*.init` memory files
# and the Verilog of the VexRiscv CPU to <output-dir>, which the harness reads
# through `LITEX_SIM_VERILOG`.
#
# Requires `python3.11` and `git`. migen 0.9.2 does not support Python 3.11,
# and newer migen does not work with this LiteX release. We thus use the last
# migen commit before the release.

set -euo pipefail

OUT=$(realpath -m "${1:?output directory required}")
TOCK_LITEX_REV=2024011101-tock-ci-1
MIGEN_REV=50934ad10a87ade47219b796535978b9bdf24023

WORK=$(mktemp -d)
trap 'rm -rf "$WORK"' EXIT

git clone -q https://github.com/lschuermann/tock-litex "$WORK/tock-litex"
git -C "$WORK/tock-litex" checkout -q "$TOCK_LITEX_REV"

python3.11 -m venv "$WORK/venv"
# shellcheck disable=SC1091
. "$WORK/venv/bin/activate"
pip install -q "git+https://github.com/m-labs/migen@$MIGEN_REV"
pip install -q -r "$WORK/tock-litex/requirements.txt"

# The ROM contents are a placeholder, as the harness replaces the ROM's
# initialization file with the kernel and apps of each test:
head -c 4096 /dev/zero > "$WORK/rom.bin"
(
    cd "$WORK"
    litex_sim \
        --csr-data-width=32 \
        --integrated-rom-size=0x100000 \
        --integrated-main-ram-size=0x10000000 \
        --cpu-variant=tock+secure+imc \
        --with-ethernet \
        --timer-uptime \
        --with-gpio \
        --rom-init rom.bin \
        --non-interactive \
        --no-compile \
        --output-dir build
)

mkdir -p "$OUT"
cp "$WORK"/build/gateware/sim.v "$WORK"/build/gateware/sim_*.init "$OUT/"
cp "$(python -c 'import pythondata_cpu_vexriscv as p; print(p.data_location)')/VexRiscv_TockSecureIMC.v" "$OUT/"
(cd "$OUT" && sha256sum sim.v sim_*.init VexRiscv_TockSecureIMC.v > SHA256SUMS)
echo "wrote the LiteX SoC's Verilog to $OUT"
