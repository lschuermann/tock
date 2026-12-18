// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::Step::{Expect, Send};
use super::{App, Requirement, TESTS, TestCase};
use crate::boards::Feature;

#[linkme::distributed_slice(TESTS)]
static TEST: TestCase = TestCase {
    id: "hello_world_process_console",
    requires: &[
        Requirement::Uart,
        Requirement::Feature(Feature::ProcessConsole),
    ],
    apps: &[App::LibtockCExample("c_hello")],
    build_only_apps: &[],
    known_broken: &[],
    steps: &[Expect("Hello World!"), Send("\r\n"), Expect("tock$ ")],
};
