// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

//! Subset of a v2 host spec which the harness uses.
//!
//! Unknown fields are ignored, as are unknown console kinds and GPIO drivers,
//! such that additions to the schema do not break the harness.

use crate::boards::helpers::gpio_wiring::{GpioControllerSpec, GpioPinSpec};
use crate::boards::{AttachedDut, Board, DutConfig, Level};
use anyhow::{Context, Result, bail, ensure};
use fs_err as fs;
use serde::Deserialize;
use std::collections::BTreeMap;
use std::path::Path;

/// Description of a host and the DUTs attached to it.
#[derive(Debug, Clone, Deserialize)]
pub struct HostSpec {
    pub spec_version: String,
    /// Name of the host (e.g., `pton-rpi2003`).
    #[serde(default)]
    pub name: Option<String>,
    #[serde(default)]
    pub platform: Option<PlatformSpec>,
    #[serde(default)]
    pub gpio_controllers: BTreeMap<String, GpioControllerSpec>,
    #[serde(default)]
    pub duts: Vec<DutSpec>,
}

impl HostSpec {
    /// Read the host spec at `path`.
    pub fn load(path: &Path) -> Result<HostSpec> {
        let text = fs::read_to_string(path)?;
        serde_json::from_str::<serde_json::Value>(&text)
            .map_err(anyhow::Error::from)
            .and_then(HostSpec::from_value)
            .with_context(|| format!("failed to parse {}", path.display()))
    }

    /// Parse a host spec from its JSON representation.
    pub fn from_value(value: serde_json::Value) -> Result<HostSpec> {
        let spec: HostSpec = serde_json::from_value(value).context("invalid host spec")?;
        spec.resolve()
    }

    /// Check the spec's version, resolve the controller of each GPIO, and check
    /// that the active level of each GPIO matches the board's pin map.
    fn resolve(mut self) -> Result<HostSpec> {
        if self.spec_version != "v2" {
            bail!(
                "unsupported host spec version {:?}, expected \"v2\"",
                self.spec_version
            );
        }
        for dut in &mut self.duts {
            let board = Board::from_name(&dut.board).ok();
            for (name, pin) in &mut dut.gpio {
                let controller = self
                    .gpio_controllers
                    .get(&pin.wiring.controller)
                    .with_context(|| {
                        format!(
                            "GPIO {name:?} of DUT {:?} references unknown controller {:?}",
                            dut.board, pin.wiring.controller
                        )
                    })?;
                pin.wiring.controller_spec = Some(controller.clone());

                let mapped = board.and_then(|b| b.pins.iter().find(|p| p.pin == name));
                if let (Some(active), Some(expected)) = (pin.active, mapped.and_then(|p| p.active))
                {
                    let matches = matches!(
                        (active, expected),
                        (GpioActive::Low, Level::Low) | (GpioActive::High, Level::High)
                    );
                    ensure!(
                        matches,
                        "GPIO {name:?} of DUT {:?} is active {active:?}, but {expected:?} in the \
                         board's pin map",
                        dut.board
                    );
                }
            }
        }
        Ok(self)
    }

    /// Return the name of the host, along with its architecture if known.
    pub fn summary(&self) -> String {
        let name = self.name.as_deref().unwrap_or("unnamed host");
        match self.platform.as_ref().and_then(|p| p.arch.as_deref()) {
            Some(arch) => format!("{name} ({arch})"),
            None => name.to_string(),
        }
    }
}

#[derive(Debug, Clone, Deserialize)]
pub struct PlatformSpec {
    /// CPU architecture of the host (e.g., `aarch64`).
    #[serde(default)]
    pub arch: Option<String>,
}

/// DUT attached to the host.
#[derive(Debug, Clone, Deserialize)]
pub struct DutSpec {
    /// Name of the board (e.g., `nrf52840dk`).
    pub board: String,
    #[serde(default)]
    pub debug: Option<DebugSpec>,
    #[serde(default)]
    pub console: Option<ConsoleSpec>,
    /// Connections of the DUT to the host besides its debug probe and console
    /// (e.g., `usb` for its own USB port).
    #[serde(default)]
    pub connectivity: Vec<String>,
    /// GPIOs of the DUT which are wired to the host, by the board's own pin
    /// name (e.g., `P0.13`).
    #[serde(default)]
    pub gpio: BTreeMap<String, GpioSpec>,
}

impl DutSpec {
    /// Return the DUT as it is attached to the host, or `None` if the harness
    /// does not know its board.
    ///
    /// The baud rate of the console is defined by the board, so the baud rate
    /// in the spec is not used.
    pub fn attached(&self) -> Option<AttachedDut> {
        Some(AttachedDut {
            board: Board::from_name(&self.board).ok()?,
            config: DutConfig {
                probe: self.debug.as_ref().and_then(|d| d.probe.serial.clone()),
                console: match &self.console {
                    Some(ConsoleSpec::Uart { device }) => Some(device.clone()),
                    Some(ConsoleSpec::Unsupported) | None => None,
                },
                usb: self.connectivity.iter().any(|c| c == "usb"),
                gpio: (self.gpio.iter())
                    .map(|(name, pin)| (name.clone(), pin.wiring.clone()))
                    .collect(),
            },
        })
    }
}

/// GPIO of a DUT which is wired to the host.
#[derive(Debug, Clone, Deserialize)]
pub struct GpioSpec {
    #[serde(flatten)]
    pub wiring: GpioPinSpec,
    /// Level of the DUT pin while the component connected to it (e.g., a
    /// button or an LED) is active. It must match the board's pin map.
    #[serde(default)]
    pub active: Option<GpioActive>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum GpioActive {
    Low,
    High,
    /// Level which the harness does not support.
    #[serde(other)]
    Unsupported,
}

#[derive(Debug, Clone, Deserialize)]
pub struct DebugSpec {
    pub probe: ProbeSpec,
}

#[derive(Debug, Clone, Deserialize)]
pub struct ProbeSpec {
    #[serde(default)]
    pub serial: Option<String>,
}

#[derive(Debug, Clone, Deserialize)]
#[serde(tag = "kind", rename_all = "snake_case")]
pub enum ConsoleSpec {
    Uart {
        device: String,
    },
    /// Console of a kind which the harness does not support.
    #[serde(other)]
    Unsupported,
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::boards::helpers::dut_gpios::open_gpio;
    use crate::boards::helpers::gpio_wiring::GpioDrive;
    use crate::boards::nrf52;

    fn parse(json: &str) -> HostSpec {
        let file = tempfile::NamedTempFile::new().unwrap();
        std::fs::write(file.path(), json).unwrap();
        HostSpec::load(file.path()).unwrap()
    }

    #[test]
    fn parses_v2_and_ignores_unknown_fields() {
        let spec = parse(
            r#"{
              "spec_version": "v2",
              "id": "0679be07-6106-48aa-8057-b1d4f2e18a99",
              "name": "host",
              "site": "site",
              "platform": {"kind": "physical", "arch": "aarch64", "profiles": [],
                           "vendor": "Raspberry Pi", "model": "Raspberry Pi 5"},
              "resources": {"cpu_cores": 4, "memory_mb": 8192, "storage_gb": 32},
              "labels": {},
              "future_top_level_field": [1, 2, 3],
              "gpio_controllers": {
                "rp1": {"driver": "linux-gpiochip", "config": {"label": "pinctrl-rp1"},
                        "future_field": true},
                "exp": {"driver": "some-future-driver", "config": {}}
              },
              "duts": [
                {
                  "vendor": "Nordic", "board": "nrf52840dk", "arch": ["cortex-m4"],
                  "connectivity": [], "labels": {}, "future_dut_field": {},
                  "console": {"kind": "uart", "device": "/dev/ttyACM0", "baud": 115200,
                              "future_field": 1},
                  "debug": {"protocol": "swd", "future_field": 1,
                            "probe": {"vendor": "SEGGER", "model": "J-Link OB",
                                      "serial": "123", "future_field": 1}},
                  "gpio": {
                    "P0.13": {"controller": "rp1", "config": {"offset": 21}, "label": "LED1",
                              "modes": ["digital_in", "analog_in"], "future_field": 1,
                              "active": "low", "inverted": true, "drive": "open_drain",
                              "note": "NPN, 1k base"},
                    "P0.14": {"controller": "exp", "config": {}, "modes": []}
                  }
                },
                {
                  "vendor": "Raspberry Pi", "board": "raspberry_pi_pico_2", "arch": [],
                  "connectivity": [], "labels": {}, "gpio": {},
                  "console": {"kind": "some-future-console"},
                  "debug": null
                }
              ]
            }"#,
        );
        assert_eq!(spec.summary(), "host (aarch64)");
        let nrf = &spec.duts[0];
        let attached = nrf.attached().unwrap();
        assert_eq!(attached.board, &nrf52::NRF52840DK);
        assert_eq!(attached.config.probe.as_deref(), Some("123"));
        assert_eq!(attached.config.console.as_deref(), Some("/dev/ttyACM0"));
        assert_eq!(nrf.gpio["P0.13"].active, Some(GpioActive::Low));
        let led = &nrf.gpio["P0.13"].wiring;
        assert!(led.inverted);
        assert_eq!(led.drive, Some(GpioDrive::OpenDrain));
        let other = &nrf.gpio["P0.14"].wiring;
        assert!(!other.inverted);
        assert_eq!(other.drive, None);
        assert_eq!(
            led.controller_spec.as_ref().unwrap().driver,
            "linux-gpiochip"
        );
        assert!(open_gpio(led).is_ok());
        // A driver which the harness does not support:
        assert!(open_gpio(other).is_err());

        let pico = spec.duts[1].attached().unwrap().config;
        assert_eq!(pico.probe, None);
        assert_eq!(pico.console, None);
    }

    #[test]
    #[should_panic(expected = "unsupported host spec version")]
    fn rejects_other_versions() {
        parse(r#"{"spec_version": "v1", "duts": []}"#);
    }

    #[test]
    #[should_panic(expected = "but Low in the board's pin map")]
    fn rejects_active_levels_other_than_the_boards() {
        // The LEDs of the nRF52840DK are active low:
        parse(
            r#"{"spec_version": "v2",
                "gpio_controllers": {"rp1": {"driver": "linux-gpiochip"}},
                "duts": [{"board": "nrf52840dk", "gpio": {
                  "P0.13": {"controller": "rp1", "active": "high"}
                }}]}"#,
        );
    }

    #[test]
    #[should_panic(expected = "unknown controller")]
    fn rejects_unknown_controllers() {
        parse(
            r#"{"spec_version": "v2", "gpio_controllers": {}, "duts": [
                  {"board": "b", "gpio": {"P0": {"controller": "nope", "config": {}, "modes": []}}}
                ]}"#,
        );
    }
}
