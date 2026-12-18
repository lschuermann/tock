// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::Step::{Check, Expect, Send};
use super::util::process_pid;
use super::{App, Requirement, TESTS, TestCase};
use crate::boards::Feature;

#[linkme::distributed_slice(TESTS)]
static TEST: TestCase = TestCase {
    id: "process_console_list",
    requires: &[
        Requirement::Uart,
        Requirement::Feature(Feature::ProcessConsole),
    ],
    apps: &[
        App::LibtockCExample("c_hello"),
        App::LibtockCExample("blink"),
    ],
    build_only_apps: &[],
    known_broken: &[],
    steps: &[
        Expect("tock$ "),
        Send("list\r\n"),
        Expect("tock$ "),
        Check(|out, _| {
            process_pid(out, "c_hello")
                .and(process_pid(out, "blink"))
                .map(drop)
        }),
    ],
};
