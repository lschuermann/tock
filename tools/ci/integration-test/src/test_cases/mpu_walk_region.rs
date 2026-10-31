// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

//! Tests of the `mpu_walk_region` app, which walks its flash and memory regions
//! in turn, and overruns a region if `button0` is held while it starts to walk
//! it.

use super::Step::Within;
use super::util::BUTTON0;
use super::{Ctx, Requirement, TESTS, TestCase};
use crate::boards::{Board, litex_sim, qemu};
use anyhow::{Result, bail};
use std::time::Duration;

#[linkme::distributed_slice(TESTS)]
static FLASH: TestCase = TestCase {
    id: "mpu_walk_region_flash",
    requires: &[Requirement::Uart, BUTTON0],
    apps: &["tests/mpu/mpu_walk_region"],
    unsupported: &[(&qemu::RV64_VIRT, "checks for a Cortex-M fault report")],
    steps: &[Within(Duration::from_secs(20), |ctx| {
        check_overrun_fault(ctx, "memory", "flash")
    })],
};

#[linkme::distributed_slice(TESTS)]
static MEMORY: TestCase = TestCase {
    id: "mpu_walk_region_memory",
    requires: &[Requirement::Uart, BUTTON0],
    apps: &["tests/mpu/mpu_walk_region"],
    unsupported: &[(&qemu::RV64_VIRT, "checks for a Cortex-M fault report")],
    steps: &[Within(Duration::from_secs(20), |ctx| {
        check_overrun_fault(ctx, "flash", "memory")
    })],
};

/// Make the app walk past the end of `region` (`flash` or `memory`) after it
/// walked `other`, and check that this faults.
fn check_overrun_fault(ctx: &mut Ctx, other: &str, region: &str) -> Result<()> {
    ctx.expect("[TEST] MPU Walk Regions")?;
    // The app reads the button before announcing a walk. Thus, pressing it
    // after the announcement only affects the following walk:
    ctx.expect(&format!("Walking {other}"))?;
    ctx.press("button0")?;
    let walk = ctx.expect("! Will overrun")?;
    if !walk.contains(&format!("Walking {region}")) || walk.contains(&format!("Walking {other}")) {
        bail!("the app did not overrun {region} after walking {other}");
    }
    ctx.expect("mpu_walk_region had a fault")?;
    ctx.expect(fault_report(ctx.board()))?;
    Ok(())
}

/// Return the text with which the kernel of `board` reports the load access
/// fault of a process.
fn fault_report(board: &Board) -> &'static str {
    match board == &litex_sim::BOARD {
        true => "mcause: 0x00000005 (Load access fault)",
        false => "---| Cortex-M Fault Status |---",
    }
}
