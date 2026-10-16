// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::Requirement;
use crate::boards::GpioMode;
use anyhow::{Result, ensure};
use std::time::Duration;

/// Requirement of a button with the logical name `button0`.
pub const BUTTON0: Requirement = Requirement::Gpio {
    name: "button0",
    mode: GpioMode::DigitalOut,
};
/// Requirement of the userspace GPIO pin 0, which the host reads.
pub const GPIO0: Requirement = Requirement::Gpio {
    name: "gpio0",
    mode: GpioMode::DigitalIn,
};

/// Maximum deviation of an observed GPIO edge from its expected time.
pub const EDGE_TOLERANCE: Duration = Duration::from_millis(25);

/// Convert `times` to whole milliseconds, for messages.
pub fn millis(times: &[Duration]) -> Vec<u128> {
    times.iter().map(Duration::as_millis).collect()
}

/// Check that `edges` match `expected` one-to-one, within [`EDGE_TOLERANCE`].
pub fn check_edge_times(
    pin: &str,
    edges: &[Duration],
    expected: impl IntoIterator<Item = Duration>,
) -> Result<()> {
    let expected: Vec<Duration> = expected.into_iter().collect();
    let matches = edges.len() == expected.len()
        && (edges.iter().zip(&expected)).all(|(edge, want)| edge.abs_diff(*want) <= EDGE_TOLERANCE);
    log::debug!("  {pin}: edges at {:?} ms", millis(edges));
    ensure!(
        matches,
        "{pin}: expected edges at {:?} ms, observed {:?} ms",
        millis(&expected),
        millis(edges)
    );
    Ok(())
}
