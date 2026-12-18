// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

//! Arm MPS2 board with an AN386 FPGA image (Cortex-M4), emulated by QEMU.

use crate::boards::families::qemu::{Boot, Layout, Qemu, TIMING};
use crate::boards::{BOARDS, Board, Feature, admit_all};

#[linkme::distributed_slice(BOARDS)]
pub static AN386: Board = Board {
    name: "an386",
    dir: "boards/qemu_arm_mps2/an386",
    kernel: "target/thumbv7em-none-eabi/release/mps2-an386.bin",
    libtock_c_targets: &["cortex-m4"],
    features: &[Feature::ProcessConsole],
    admits: admit_all,
    timing: TIMING,
    open: |tock| {
        Box::new(Qemu::new(
            &AN386,
            tock,
            Layout {
                board: "mps2_an386",
                kernel: 0x0000_0000,
                apps: 0x0004_0000,
                // QEMU loads the kernel from its ELF or binary at 0x0, and the
                // apps from an image of the apps region:
                boot: Boot::KernelAndApps { flash: 0x0000_0000 },
            },
        ))
    },
};
