// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::Step::{Expect, Within};
use super::{App, Requirement, TESTS, TestCase};
use crate::boards::Feature;
use crate::boards::families::qemu::Qemu;
use std::time::Duration;

/// Check that an app receives button presses, on a kernel which maps keys of a
/// VirtIO keyboard to buttons.
#[linkme::distributed_slice(TESTS)]
static TEST: TestCase = TestCase {
    id: "button_print",
    requires: &[
        Requirement::Uart,
        Requirement::Feature(Feature::VirtioKeyboard),
    ],
    apps: &[App::LibtockCExample("tests/button_print")],
    build_only_apps: &[],
    known_broken: &[],
    steps: &[
        Expect("[TEST] Button Press"),
        Within(Duration::from_secs(10), |ctx| {
            for _ in 0..2 {
                ctx.backend::<Qemu>()?.send_key_event(BUTTON0_KEY, true)?;
                ctx.expect("Button Press! Button: 0 Status: 0")?;
                ctx.backend::<Qemu>()?.send_key_event(BUTTON0_KEY, false)?;
                // Time for the kernel to process the release:
                ctx.sleep(Duration::from_millis(50))?;
            }
            Ok(())
        }),
    ],
};

/// Key which the kernel maps to the first button.
const BUTTON0_KEY: &str = "up";
