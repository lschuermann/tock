// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::Step::Expect;
use super::{App, Requirement, TESTS, TestCase};
use crate::boards::Feature;

/// Check that the SHA-256 driver computes the expected digest.
#[linkme::distributed_slice(TESTS)]
static TEST: TestCase = TestCase {
    id: "sha256",
    requires: &[Requirement::Uart, Requirement::Feature(Feature::Sha)],
    apps: &[App::LibtockCExample("tests/sha")],
    build_only_apps: &[],
    known_broken: &[],
    steps: &[Expect("SHA computation correct.")],
};
