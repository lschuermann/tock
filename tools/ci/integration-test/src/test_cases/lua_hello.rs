// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::Step::Expect;
use super::{App, Requirement, TESTS, TestCase};
use crate::boards::hifive1::HIFIVE1;
use crate::boards::qemu_rv32_virt::QEMU_RV32_VIRT;
use crate::boards::qemu_rv64_virt::QEMU_RV64_VIRT;

#[linkme::distributed_slice(TESTS)]
static TEST: TestCase = TestCase {
    id: "lua_hello",
    requires: &[Requirement::Uart],
    apps: &[App::LibtockCExample("lua-hello")],
    build_only_apps: &[],
    known_broken: &[
        (
            &HIFIVE1,
            "QEMU exits while the app runs (not yet investigated)",
        ),
        (
            &QEMU_RV32_VIRT,
            "the app faults, and QEMU exits (not yet investigated)",
        ),
        (
            &QEMU_RV64_VIRT,
            "the app runs, but never prints (cause not yet investigated)",
        ),
    ],
    steps: &[Expect("Hello from Lua!")],
};
