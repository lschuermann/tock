// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

//! Tests which load apps at runtime, by sending them to libtock-c's
//! `loader-ymodem` app over the board's second UART with the YMODEM protocol.
//!
//! A transfer runs on a thread of its own, while the test keeps reading the
//! console: the loader stalls after loading an app until its console output is
//! read, before it asks for the next file, so the transfer cannot complete
//! without the console being read meanwhile.

use super::Step::Within;
use super::{App, Ctx, Requirement, TESTS, TestCase, tab};
use crate::boards::Feature;
use anyhow::{Context, Result, bail, ensure};
use fs_err as fs;
use log::info;
use std::io;
use std::thread::JoinHandle;
use std::time::{Duration, Instant};

const REQUIRES: &[Requirement] = &[Requirement::Uart, Requirement::Feature(Feature::SecondUart)];
const LOADER: App = App::LibtockCExample("tests/dynamic-app-loading/loader-ymodem");
const HELLO_LOOP: App = App::LibtockCExample("tests/hello_loop");
const C_HELLO: App = App::LibtockCExample("c_hello");
const PRINTF_LONG: App = App::LibtockCExample("tests/printf_long");

/// Longest time a transfer of an app may take.
const TRANSFER_TIME: Duration = Duration::from_secs(10);

/// Load an app next to an installed one.
#[linkme::distributed_slice(TESTS)]
static HELLO_LOOP_NEXT_TO_C_HELLO: TestCase = TestCase {
    id: "app_loader_ymodem_hello_loop",
    requires: REQUIRES,
    apps: &[C_HELLO, LOADER],
    build_only_apps: &[HELLO_LOOP],
    known_broken: &[],
    steps: &[Within(Duration::from_secs(40), |ctx| {
        // The installed apps print in either order:
        let out = ctx.expect("[AppLoader] ymodem app started")?;
        if !out.contains("Hello World!") {
            ctx.expect("Hello World!")?;
        }
        let transfer = Transfer::start(ctx, HELLO_LOOP)?;
        for _ in 0..5 {
            ctx.expect("Hello")?;
        }
        transfer.finish()
    })],
};

/// Load two apps, one after the other.
#[linkme::distributed_slice(TESTS)]
static TWO_APPS: TestCase = TestCase {
    id: "app_loader_ymodem_two_apps",
    requires: REQUIRES,
    apps: &[LOADER],
    build_only_apps: &[C_HELLO, PRINTF_LONG],
    known_broken: &[],
    steps: &[Within(Duration::from_secs(40), |ctx| {
        ctx.expect("[AppLoader] ymodem app started")?;
        let transfer = Transfer::start(ctx, C_HELLO)?;
        ctx.expect("Hello World!")?;
        transfer.finish()?;
        let transfer = Transfer::start(ctx, PRINTF_LONG)?;
        ctx.expect("This test makes sure that a greater than 64 byte message can be printed.")?;
        ctx.expect("And a short message.")?;
        transfer.finish()
    })],
};

/// Transfer of the TBF of an app for the board over its second UART with
/// YMODEM, which runs on a thread of its own.
struct Transfer {
    app: App,
    start: Instant,
    thread: JoinHandle<io::Result<u64>>,
}

impl Transfer {
    /// Start sending the TBF of `app`.
    fn start(ctx: &mut Ctx, app: App) -> Result<Transfer> {
        let board = ctx.board();
        let target = board
            .libtock_c_targets
            .first()
            .with_context(|| format!("{board} has no libtock-c targets"))?;
        let tbf = tab::tbf(ctx.tab(app)?, target)?;
        // The YMODEM header carries the name of the file:
        let dir = tempfile::tempdir()?;
        let path = dir.path().join(format!("{}.tbf", tab::tbf_name(target)));
        fs::write(&path, tbf)?;

        ctx.charge(TRANSFER_TIME)?;
        info!("  sending {app:?} over YMODEM");
        let uart = ctx.second_uart()?;
        let (input, mut output) = (uart.try_clone()?, uart.try_clone()?);
        let thread = std::thread::spawn(move || {
            let _dir = dir;
            let mut reader = rzsz::serial::reader::ModemReader::new(input, 16384);
            rzsz::ymodem::ymodem_send(&mut reader, &mut output, &[&path], true, 0)
        });
        Ok(Transfer {
            app,
            start: Instant::now(),
            thread,
        })
    }

    /// Wait for the transfer to complete, for at most [`TRANSFER_TIME`] since
    /// it started.
    ///
    /// A transfer which does not complete in time is left running: it fails
    /// once the board is reset, which closes its UART.
    fn finish(self) -> Result<()> {
        let app = self.app;
        while !self.thread.is_finished() {
            ensure!(
                self.start.elapsed() <= TRANSFER_TIME,
                "YMODEM transfer of {app:?} took longer than {TRANSFER_TIME:?}"
            );
            std::thread::sleep(POLL_INTERVAL);
        }
        match self.thread.join() {
            Ok(result) => result
                .map(drop)
                .with_context(|| format!("YMODEM transfer of {app:?} failed")),
            Err(_) => bail!("YMODEM transfer of {app:?} panicked"),
        }
    }
}

/// Interval in which [`Transfer::finish`] checks whether a transfer completed.
const POLL_INTERVAL: Duration = Duration::from_millis(20);
