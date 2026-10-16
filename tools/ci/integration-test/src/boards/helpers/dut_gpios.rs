// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

use super::gpio_wiring::GpioPinSpec;
use super::linux_gpiochip::{self, LinuxGpiochipLine};
use crate::boards::{Board, Gpio};
use anyhow::{Context, Result, bail};
use std::collections::BTreeMap;
use std::collections::btree_map::Entry;

/// Host GPIOs which are wired to the GPIOs of a DUT, by logical name.
///
/// Each GPIO is opened when it is first used.
pub struct DutGpios {
    board: &'static Board,
    /// GPIOs of the DUT which are wired to the host, by the board's own pin
    /// name.
    wiring: BTreeMap<String, GpioPinSpec>,
    open: BTreeMap<&'static str, Box<dyn Gpio>>,
}

impl DutGpios {
    /// Construct the GPIOs of a DUT, a `board`, whose pins are wired to the
    /// host as given by `wiring`.
    pub fn new(board: &'static Board, wiring: BTreeMap<String, GpioPinSpec>) -> Self {
        DutGpios {
            board,
            wiring,
            open: BTreeMap::new(),
        }
    }

    /// Return the host GPIO wired to the GPIO with the logical name `name`.
    pub fn get(&mut self, name: &str) -> Result<&mut dyn Gpio> {
        let pin = (self.board.pin(name))
            .with_context(|| format!("{} has no GPIO {name:?}", self.board))?;
        let gpio = match self.open.entry(pin.name) {
            Entry::Occupied(entry) => entry.into_mut(),
            Entry::Vacant(entry) => {
                let wiring = (self.wiring.get(pin.pin))
                    .with_context(|| format!("{name} ({}) is not wired to the host", pin.pin))?;
                let gpio = open_gpio(wiring)
                    .with_context(|| format!("failed to open {name} ({})", pin.pin))?;
                entry.insert(gpio)
            }
        };
        Ok(gpio.as_mut())
    }

    /// Close all GPIOs, which returns their lines to inputs.
    pub fn close(&mut self) {
        self.open.clear();
    }
}

/// Open the host GPIO wired to `pin`.
pub fn open_gpio(pin: &GpioPinSpec) -> Result<Box<dyn Gpio>> {
    let controller = (pin.controller_spec.as_ref())
        .with_context(|| format!("controller {:?} is not resolved", pin.controller))?;
    match controller.driver.as_str() {
        linux_gpiochip::DRIVER => Ok(Box::new(LinuxGpiochipLine::new(&controller.config, pin)?)),
        driver => bail!("GPIO driver {driver:?} is not supported"),
    }
}
