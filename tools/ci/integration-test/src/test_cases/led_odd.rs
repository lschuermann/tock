// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::Step::{Screen, Sleep};
use super::boot::EXPECT_MAIN_LOOP;
use super::util::DRAW_TIME;
use super::{App, Requirement, TESTS, TestCase};
use crate::boards::Feature;
use crate::boards::qemu_rv64_virt::QEMU_RV64_VIRT;

#[linkme::distributed_slice(TESTS)]
static TEST: TestCase = TestCase {
    id: "led_odd",
    requires: &[Requirement::Uart, Requirement::Feature(Feature::Display)],
    apps: &[App::LibtockCExample("tests/led/led-odd")],
    build_only_apps: &[],
    known_broken: &[],
    steps: &[
        EXPECT_MAIN_LOOP,
        Sleep(DRAW_TIME),
        Screen(&[(
            &QEMU_RV64_VIRT,
            "c4d49a185592f23074ae5b83caa7d506967fbe8f93a547fa60de93bc2ddd282f",
        )]),
    ],
};
