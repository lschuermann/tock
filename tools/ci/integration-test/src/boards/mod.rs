// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

pub mod families;
pub mod helpers;

// Board definitions in modules:
pub mod an385;
pub mod an386;
pub mod an386_appload;
pub mod earlgrey_cw310;
pub mod hifive1;
pub mod qemu_rv32_virt;
pub mod qemu_rv64_virt;

use crate::test_cases::{Requirement, TestCase};
use anyhow::{Result, anyhow, bail};
use std::any::Any;
use std::collections::HashMap;
use std::io::{Read, Write};
use std::os::fd::AsFd;
use std::os::unix::net::UnixStream;
use std::path::Path;
use std::sync::LazyLock;
use std::time::Duration;

/// Collection of boards supported by this end-to-end harness.
#[linkme::distributed_slice]
pub static BOARDS: [Board];

/// Boards of [`BOARDS`] by their name.
///
/// Panics on first use if two boards share a name.
static BOARDS_BY_NAME: LazyLock<HashMap<&'static str, &'static Board>> = LazyLock::new(|| {
    let mut boards = HashMap::new();
    for board in BOARDS {
        if boards.insert(board.name, board).is_some() {
            panic!("board name {:?} is used twice", board.name);
        }
    }
    boards
});

/// Description of a board supported by this harness.
///
/// Each board is registered in [`BOARDS`]. Boards are compared by their
/// [`name`](Board::name).
#[derive(Debug)]
pub struct Board {
    /// Name of the board in plans, test ids and on the command line. This name
    /// must be unique among [`BOARDS`].
    pub name: &'static str,
    /// Tock board directory in which the kernel is built, relative to the Tock
    /// repository.
    pub dir: &'static str,
    /// Path of the kernel binary produced by the build, relative to the Tock
    /// repository.
    pub kernel: &'static str,
    /// libtock-c `TOCK_TARGETS` to build apps for.
    ///
    /// Apps are only built for specific boards, which accelerates builds and
    /// avoids us having to depend on compilers for architecture we don't intend
    /// to execute on.
    ///
    /// Entries can reference variables from libtock-c's `Configuration.mk` as
    /// those get expanded by the call to `make`.
    pub libtock_c_targets: &'static [&'static str],
    /// Features which the board provides to tests, beyond its console.
    pub features: &'static [Feature],
    /// Check if the board admits a test which it provides all requirements of,
    /// or return the reason it does not.
    ///
    /// This is for limits of the board other than missing features, such as
    /// the number of apps its kernel can load. Most boards admit every test
    /// ([`admit_all`]).
    pub admits: fn(&TestCase) -> Result<(), String>,
    /// Upper bounds on the duration of certain board-specific operations.
    pub timing: Timing,
    /// Open the board for running tests, with the Tock repository at the given
    /// path.
    pub open: fn(&Path) -> Box<dyn Dut>,
}

/// Upper bounds on the duration of a board's operations.
///
/// A test's worst-case duration is computed from these bounds.
#[derive(Debug)]
pub struct Timing {
    /// Maximum time to write the kernel and apps to the board and start them.
    ///
    /// Exceeding this time will abort tests and report an error.
    pub flash: Duration,
    /// Maximum time for the board to boot after flashing.
    ///
    /// This time is added to the timeout of the test's first wait, or following
    /// every board reset.
    pub boot: Duration,
    /// Maximum time a test waits for expected console output.
    pub expect: Duration,
}

/// Feature of a board, beyond its console, which tests may require.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Feature {
    /// The board has a screen, which its backend captures through
    /// [`Dut::screen`].
    Display,
    /// The board has a VirtIO keyboard, which its QEMU backend sends key events
    /// to through
    /// [`Qemu::send_key_event`](families::qemu::Qemu::send_key_event).
    VirtioKeyboard,
    /// The board has a second UART, which its backend exposes through
    /// [`Dut::second_uart`].
    SecondUart,
    /// The kernel has a process console on its console UART, which has the
    /// `hardfault` command to cause a kernel HardFault (or its equivalent).
    ProcessConsole,
    /// The kernel has the IPC driver.
    Ipc,
    /// The kernel has the SHA-256 driver.
    Sha,
    /// The kernel has the syscall-return test driver of the `test-ci`
    /// configurations.
    SyscallReturnTest,
    /// The kernel has the isolated nonvolatile storage driver.
    IsolatedNonvolatileStorage,
}

/// Admit every test (see [`Board::admits`]).
pub fn admit_all(_: &TestCase) -> Result<(), String> {
    Ok(())
}

/// Admit the tests which install at most `N` apps (see [`Board::admits`]).
pub fn admit_up_to_apps<const N: usize>(test: &TestCase) -> Result<(), String> {
    match test.apps.len() {
        n if n > N => Err(format!(
            "the test installs {n} apps, but the board loads up to {N}"
        )),
        _ => Ok(()),
    }
}

impl Board {
    /// Look up a board in [`BOARDS`] by name.
    ///
    /// Returns an error which lists all boards if no board has this name.
    pub fn from_name(name: &str) -> Result<&'static Board> {
        BOARDS_BY_NAME.get(name).copied().ok_or_else(|| {
            let mut names: Vec<_> = BOARDS_BY_NAME.keys().copied().collect();
            names.sort();
            anyhow!(
                "unknown board {name:?}, expected one of: {}",
                names.join(", ")
            )
        })
    }

    /// Check if the board provides `requirement`.
    pub fn provides(&self, requirement: Requirement) -> bool {
        match requirement {
            Requirement::Uart => true,
            Requirement::Feature(feature) => self.features.contains(&feature),
        }
    }
}

impl PartialEq for Board {
    fn eq(&self, other: &Self) -> bool {
        self.name == other.name
    }
}

impl std::fmt::Display for Board {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str(self.name)
    }
}

/// Serialize and deserialize a [`Board`] by its name.
///
/// Module for use with `#[serde(with = ...)]` to serialize a Board to its name,
/// and to deserialize a name of a board by trying to find a match in
/// [`BOARDS`](super::BOARDS).
pub mod by_name {
    use super::Board;
    use serde::{Deserialize, Deserializer, Serializer};
    use std::borrow::Cow;

    pub fn serialize<S: Serializer>(board: &&'static Board, s: S) -> Result<S::Ok, S::Error> {
        s.serialize_str(board.name)
    }

    /// Deserialize a board name and look up the board in
    /// [`BOARDS`](super::BOARDS).
    pub fn deserialize<'de, D: Deserializer<'de>>(d: D) -> Result<&'static Board, D::Error> {
        let name = Cow::<'de, str>::deserialize(d)?;
        Board::from_name(&name).map_err(serde::de::Error::custom)
    }
}

/// Console of a board.
///
/// Implementations provide [`Uart::send`] and [`Uart::receive_until`]. Callers
/// use [`Uart::write_slowly`] and [`Uart::wait_for`].
pub trait Uart {
    /// Send `bytes` on the console.
    fn send(&mut self, bytes: &[u8]) -> Result<()>;
    /// Wait up to `timeout` for `needle` on the console. This returns the
    /// output up to and including `needle`.
    fn receive_until(&mut self, needle: &str, timeout: Duration) -> Result<String>;
    /// Return all output received since the console was opened.
    fn transcript(&mut self) -> &[u8];

    /// Send `bytes` one at a time, with `delay` after each byte.
    ///
    /// Consoles may drop input which arrives faster than they process it. This
    /// logs the sent text once.
    fn write_slowly(&mut self, bytes: &[u8], delay: Duration) -> Result<()> {
        log::info!("  typing {:?}", String::from_utf8_lossy(bytes));
        for byte in bytes {
            self.send(std::slice::from_ref(byte))?;
            std::thread::sleep(delay);
        }
        Ok(())
    }

    /// Wait up to `timeout` for `needle` on the console. This behaves like
    /// [`Uart::receive_until`], and additionally logs the wait and the received
    /// output.
    fn wait_for(&mut self, needle: &str, timeout: Duration) -> Result<String> {
        log::info!("  waiting for {needle:?} (up to {timeout:?})");
        let out = self.receive_until(needle, timeout)?;
        log::debug!("  received {out:?}");
        Ok(out)
    }
}

/// Device under test.
///
/// Whereas a [`Board`] statically describes a board "kind", a `Dut` is a single
/// instance of that kind, opened through [`Board::open`], and able to run
/// tests.
///
/// It holds the state of this device, such as connections to an emulator or to
/// the device's console.
pub trait Dut: Any {
    /// Return the board this device is an instance of.
    fn board(&self) -> &'static Board;
    /// Write `kernel` and `apps` to the device and start them.
    fn flash(&mut self, kernel: &Path, apps: &[&Path]) -> Result<()>;
    /// Stop the software running on the device. A subsequent [`Dut::flash`]
    /// starts it again.
    fn reset(&mut self) -> Result<()>;
    /// Return the device's console, or `None` if the device has no console.
    fn uart(&mut self) -> Option<&mut dyn Uart>;
    /// Capture the device's screen as a PPM image.
    ///
    /// The default implementation returns an error, for devices without a
    /// screen.
    fn screen(&mut self) -> Result<Vec<u8>> {
        bail!("{} has no screen", self.board())
    }

    /// Return the device's second UART, as a raw byte stream.
    ///
    /// The default implementation returns an error, for devices without a
    /// second UART.
    fn second_uart(&mut self) -> Result<&mut dyn RawUart> {
        bail!("{} has no second UART", self.board())
    }
}

/// Raw byte stream of a UART, for tests which speak a protocol over it.
pub trait RawUart: Read + Write + AsFd + Send {
    /// Return another handle to the same UART, such that tests can read and
    /// write it at once, or use it from another thread.
    fn try_clone(&self) -> std::io::Result<Box<dyn RawUart>>;
}

impl RawUart for UnixStream {
    fn try_clone(&self) -> std::io::Result<Box<dyn RawUart>> {
        Ok(Box::new(UnixStream::try_clone(self)?))
    }
}

#[cfg(test)]
mod tests {
    use super::{BOARDS, BOARDS_BY_NAME, Board, LazyLock, by_name};

    /// Return the words of the Makefile variable `name`, which may continue
    /// over several lines.
    fn makefile_list(makefile: &str, name: &str) -> Vec<String> {
        let start = format!("{name} :=");
        let mut lines = makefile.lines().skip_while(|l| !l.starts_with(&start));
        let mut words = Vec::new();
        let mut line = lines.next().map(|l| &l[start.len()..]);
        while let Some(l) = line {
            let continued = l.trim_end().ends_with('\\');
            words.extend(
                l.trim_end()
                    .trim_end_matches('\\')
                    .split_whitespace()
                    .map(String::from),
            );
            line = if continued { lines.next() } else { None };
        }
        words
    }

    /// CI tests the boards which the Makefile lists, so a board missing there
    /// would silently go untested.
    #[test]
    fn ci_tests_every_board() {
        let makefile = include_str!("../../../../../Makefile");
        let ci_boards = makefile_list(makefile, "QEMU_VIRT_BOARDS");
        for board in BOARDS {
            assert!(
                ci_boards.iter().any(|b| b == board.name),
                "{board} is not in QEMU_VIRT_BOARDS of the Makefile, so CI does \
                 not test it"
            );
        }
        for name in &ci_boards {
            assert!(Board::from_name(name).is_ok(), "{name}");
        }
    }

    #[test]
    fn board_names_are_unique() {
        LazyLock::force(&BOARDS_BY_NAME);
    }

    #[test]
    fn serialized_as_name() {
        for board in BOARDS {
            let json = by_name::serialize(&board, serde_json::value::Serializer).unwrap();
            assert_eq!(json, board.name);
            let back = by_name::deserialize(json).unwrap();
            assert_eq!(back, board);
        }
    }
}
