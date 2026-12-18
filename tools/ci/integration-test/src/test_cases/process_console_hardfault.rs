// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::Step::{Expect, SendFatal};
use super::{Requirement, TESTS, TestCase};
use crate::boards::Feature;
use crate::boards::an385::AN385;
use crate::boards::an386::AN386;
use crate::boards::an386_appload::AN386_APPLOAD;
use crate::boards::hifive1::HIFIVE1;

#[linkme::distributed_slice(TESTS)]
static TEST: TestCase = TestCase {
    id: "process_console_hardfault",
    requires: &[
        Requirement::Uart,
        Requirement::Feature(Feature::ProcessConsole),
    ],
    apps: &[],
    build_only_apps: &[],
    // The panic handlers of these boards create a `Uart`, and with it a
    // `DeferredCall`. This panics in the HardFault or trap handler, as the state
    // of deferred calls is a `SingleThreadValue` bound to the main thread. Thus,
    // the panic handler panics recursively without printing a report, until it
    // overflows the stack. On the Arm boards, this locks up the CPU (which makes
    // QEMU exit). On hifive1, it traps again, which repeats forever.
    known_broken: &[
        (
            &AN385,
            "the panic handler panics recursively in the HardFault handler",
        ),
        (
            &AN386,
            "the panic handler panics recursively in the HardFault handler",
        ),
        (
            &AN386_APPLOAD,
            "the panic handler panics recursively in the HardFault handler",
        ),
        (
            &HIFIVE1,
            "the panic handler panics recursively in the trap handler",
        ),
    ],
    // The `hardfault` command makes the kernel fault, which ends in the
    // kernel's panic report on every architecture.
    steps: &[
        Expect("tock$ "),
        SendFatal("hardfault\r\n"),
        Expect("Kernel version"),
    ],
};
