// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::Step::{Check, Expect, Send};
use super::util::check_process_state;
use super::{App, Requirement, TESTS, TestCase};
use crate::boards::Feature;
use crate::boards::hifive1::HIFIVE1;

#[linkme::distributed_slice(TESTS)]
static TEST: TestCase = TestCase {
    id: "process_console_stop_start",
    requires: &[
        Requirement::Uart,
        Requirement::Feature(Feature::ProcessConsole),
    ],
    apps: &[App::LibtockCExample("tests/whileone")],
    build_only_apps: &[],
    known_broken: &[(
        &HIFIVE1,
        "QEMU's SiFive UART corrupts or drops the input the board receives",
    )],
    steps: &[
        Expect("tock$ "),
        Send("list\r\n"),
        Expect("tock$ "),
        Check(|out, _| check_process_state(out, "whileone", "Running")),
        Send("stop whileone\r\n"),
        Expect("tock$ "),
        Send("list\r\n"),
        Expect("tock$ "),
        Check(|out, _| check_process_state(out, "whileone", "Stopped(Running)")),
        Send("start whileone\r\n"),
        Expect("tock$ "),
        Send("list\r\n"),
        Expect("tock$ "),
        Check(|out, _| check_process_state(out, "whileone", "Running")),
    ],
};
