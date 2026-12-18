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
    id: "tock_logo",
    requires: &[Requirement::Uart, Requirement::Feature(Feature::Display)],
    apps: &[App::LibtockCExample("tests/u8g2-demos/tock-logo")],
    build_only_apps: &[],
    known_broken: &[],
    steps: &[
        EXPECT_MAIN_LOOP,
        Sleep(DRAW_TIME),
        Screen(&[(
            &QEMU_RV64_VIRT,
            "4150b38c3cf468a388c0a09eb309ac8c480f692599cc0fc3e2684e0fafb5463d",
        )]),
    ],
};
