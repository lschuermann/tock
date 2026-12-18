// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::Step::Within;
use super::{Ctx, Requirement, Step, TESTS, TestCase};
use crate::boards::Board;
use crate::boards::an385::AN385;
use crate::boards::an386::AN386;
use crate::boards::earlgrey_cw310::EARLGREY_CW310;
use crate::boards::hifive1::HIFIVE1;
use crate::boards::qemu_rv32_virt::QEMU_RV32_VIRT;
use anyhow::Result;
use std::time::Duration;

/// Boot the kernel without apps, and check that it prints the board's boot
/// messages, up to entering its main loop.
#[linkme::distributed_slice(TESTS)]
static TEST: TestCase = TestCase {
    id: "boot",
    requires: &[Requirement::Uart],
    apps: &[],
    build_only_apps: &[],
    known_broken: &[],
    steps: &[Within(BOOT_BUDGET, expect_boot_messages)],
};

/// Budget for waiting for a board's boot messages.
const BOOT_BUDGET: Duration = Duration::from_secs(10);

/// Step which waits for the last message the board's kernel prints before it
/// enters its main loop, and thus starts to run apps.
pub const EXPECT_MAIN_LOOP: Step = Within(BOOT_BUDGET, |ctx| {
    let messages = boot_messages(ctx.board());
    ctx.expect(messages[messages.len() - 1]).map(drop)
});

/// Messages which the kernel of each board prints while it boots, in order.
///
/// The kernels of other boards are only checked to print [`DEFAULT`].
static BOOT_MESSAGES: &[(&Board, &[&str])] = &[
    (
        &EARLGREY_CW310,
        &["OpenTitan initialisation complete.", "Entering main loop"],
    ),
    (
        &AN386,
        &[
            "QEMU MPS2 AN386 (Cortex-M4) initialization complete.",
            "Entering main loop.",
        ],
    ),
    (
        &AN385,
        &[
            "QEMU MPS2 AN385 (Cortex-M3) initialization complete.",
            "Entering main loop.",
        ],
    ),
    (
        &HIFIVE1,
        &["HiFive1 initialization complete.", "Entering main loop."],
    ),
    (
        &QEMU_RV32_VIRT,
        &[
            "QEMU RISC-V 32-bit \"virt\" machine, initialization complete.",
            "Starting main kernel loop.",
        ],
    ),
];

/// Messages of the boards not in [`BOOT_MESSAGES`], which most kernels print
/// once they enter their main loop. Each board's last message marks the start
/// of its main loop (see [`EXPECT_MAIN_LOOP`]).
const DEFAULT: &[&str] = &["Entering main loop"];

/// Return the boot messages of `board`.
fn boot_messages(board: &Board) -> &'static [&'static str] {
    BOOT_MESSAGES
        .iter()
        .find(|(b, _)| *b == board)
        .map_or(DEFAULT, |(_, messages)| messages)
}

/// Wait for each boot message of the board, in order.
fn expect_boot_messages(ctx: &mut Ctx) -> Result<()> {
    for message in boot_messages(ctx.board()) {
        ctx.expect(message)?;
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::{DEFAULT, boot_messages};
    use crate::boards::hifive1::HIFIVE1;
    use crate::boards::qemu_rv64_virt::QEMU_RV64_VIRT;

    #[test]
    fn boards_without_messages_use_the_default() {
        assert_eq!(
            boot_messages(&HIFIVE1)[0],
            "HiFive1 initialization complete."
        );
        assert_eq!(boot_messages(&QEMU_RV64_VIRT), DEFAULT);
    }
}
