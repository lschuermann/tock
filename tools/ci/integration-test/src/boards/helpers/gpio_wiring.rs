// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

//! Wiring of the pins of DUTs to GPIO controllers of the host.
//!
//! The wiring mirrors the `gpio_controllers` of a v2 host spec, and the `gpio`
//! of its DUTs, which deserialize into the types of this module. On the command
//! line, each controller is given by `--gpio-controller`, as
//!
//! ```text
//! <name>,driver=<driver>[,config.<key>=<value>]...
//! ```
//!
//! and each pin of a DUT by a `gpio` setting of `--dut`, as
//!
//! ```text
//! gpio=<pin>:controller=<name>[:config.<key>=<value>]...[:modes=<mode>[+<mode>]...]
//!     [:inverted=<true|false>][:drive=<push_pull|open_drain|open_source>]
//! ```
//!
//! where `<pin>` is the board's own name of the pin (e.g., `P0.11`). The values
//! of `config.<key>` settings are strings, which the driver of the controller
//! interprets.

use super::linux_gpiochip;
use crate::boards::{AttachedDut, GpioMode};
use anyhow::{Context, Result, bail};
use serde::Deserialize;
use std::collections::BTreeSet;

/// Driver-specific settings of a GPIO controller or pin.
pub type GpioConfig = serde_json::Map<String, serde_json::Value>;

/// GPIO controller of the host (e.g., the pin controller of its SoC).
#[derive(Debug, Clone, Deserialize)]
pub struct GpioControllerSpec {
    /// Driver through which the host accesses the controller (e.g.,
    /// `linux-gpiochip`).
    pub driver: String,
    /// Driver-specific settings which locate the controller.
    #[serde(default)]
    pub config: GpioConfig,
}

/// GPIO controller of the host, with the name by which pins reference it.
#[derive(Debug, Clone)]
pub struct NamedGpioController {
    pub name: String,
    pub spec: GpioControllerSpec,
}

impl std::str::FromStr for NamedGpioController {
    type Err = anyhow::Error;

    /// Parse a controller of the form
    /// `<name>,driver=<driver>[,config.<key>=<value>]...`.
    fn from_str(s: &str) -> Result<Self> {
        let mut fields = s.split(',');
        let name = (fields.next())
            .filter(|name| !name.is_empty())
            .context("GPIO controller has no name")?;

        let mut driver = None;
        let mut config = GpioConfig::new();
        for field in fields {
            let (key, value) = (field.split_once('=')).with_context(|| {
                format!("setting {field:?} of GPIO controller {name} has no value")
            })?;
            match (key, key.strip_prefix("config.")) {
                ("driver", _) => driver = Some(value.to_string()),
                (_, Some(key)) => {
                    config.insert(key.to_string(), value.into());
                }
                _ => bail!(
                    "unknown setting {key:?} of GPIO controller {name}, expected driver or \
                     config.<key>"
                ),
            }
        }

        Ok(NamedGpioController {
            name: name.to_string(),
            spec: GpioControllerSpec {
                driver: driver.with_context(|| format!("GPIO controller {name} has no driver"))?,
                config,
            },
        })
    }
}

/// Pin of a DUT which is wired to a GPIO controller of the host.
#[derive(Debug, Clone, Deserialize)]
pub struct GpioPinSpec {
    /// Name of the controller.
    pub controller: String,
    /// Driver-specific settings which locate the pin on its controller.
    #[serde(default)]
    pub config: GpioConfig,
    /// Modes in which the host may use the pin (e.g., `digital_in` or
    /// `digital_out`).
    #[serde(default)]
    pub modes: Vec<String>,
    /// Whether the wiring inverts the signal, such that the DUT pin is at the
    /// opposite level of the host line.
    #[serde(default)]
    pub inverted: bool,
    /// How the DUT pin may be driven, which limits how the host line drives it
    /// (push-pull if unset).
    #[serde(default)]
    pub drive: Option<GpioDrive>,
    /// Controller of the pin, resolved from `controller` by [`resolve`], or
    /// by [`HostSpec::from_value`](crate::host_spec::HostSpec::from_value).
    #[serde(skip)]
    pub controller_spec: Option<GpioControllerSpec>,
}

impl GpioPinSpec {
    /// Parse the wiring of a pin, of the form
    /// `<pin>:controller=<name>[:<setting>]...`, and return the pin's name and
    /// its wiring.
    pub fn parse(s: &str) -> Result<(String, GpioPinSpec)> {
        let mut fields = s.split(':');
        let pin = (fields.next())
            .filter(|pin| !pin.is_empty())
            .context("GPIO wiring has no pin")?;

        let mut controller = None;
        let mut config = GpioConfig::new();
        let mut modes = Vec::new();
        let mut inverted = false;
        let mut drive = None;
        for field in fields {
            let (key, value) = (field.split_once('='))
                .with_context(|| format!("setting {field:?} of GPIO {pin} has no value"))?;
            match (key, key.strip_prefix("config.")) {
                ("controller", _) => controller = Some(value.to_string()),
                ("modes", _) => modes = value.split('+').map(str::to_string).collect(),
                ("inverted", _) => {
                    inverted = (value.parse()).with_context(|| {
                        format!("invalid inverted={value:?} of GPIO {pin}, expected true or false")
                    })?;
                }
                ("drive", _) => {
                    drive = Some(
                        (value.parse()).with_context(|| format!("invalid drive of GPIO {pin}"))?,
                    );
                }
                (_, Some(key)) => {
                    config.insert(key.to_string(), value.into());
                }
                _ => bail!("unknown setting {key:?} of GPIO {pin}"),
            }
        }

        let spec = GpioPinSpec {
            controller: controller.with_context(|| format!("GPIO {pin} has no controller"))?,
            config,
            modes,
            inverted,
            drive,
            controller_spec: None,
        };
        Ok((pin.to_string(), spec))
    }

    /// Check if the host may use the pin in `mode`.
    pub fn has_mode(&self, mode: GpioMode) -> bool {
        self.modes.iter().any(|m| m == mode.as_str())
    }

    /// Check if the host may use the pin in `mode`, through a driver which the
    /// harness supports.
    pub fn supports(&self, mode: GpioMode) -> bool {
        self.has_mode(mode)
            && (self.controller_spec.as_ref()).is_some_and(|c| c.driver == linux_gpiochip::DRIVER)
    }
}

/// How a DUT pin may be driven.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum GpioDrive {
    PushPull,
    OpenDrain,
    OpenSource,
    /// Drive which the harness does not support.
    #[serde(other)]
    Unsupported,
}

impl std::str::FromStr for GpioDrive {
    type Err = anyhow::Error;

    fn from_str(s: &str) -> Result<Self> {
        match s {
            "push_pull" => Ok(GpioDrive::PushPull),
            "open_drain" => Ok(GpioDrive::OpenDrain),
            "open_source" => Ok(GpioDrive::OpenSource),
            _ => bail!("unknown drive {s:?}, expected push_pull, open_drain or open_source"),
        }
    }
}

/// Resolve the controller of each GPIO of `duts` among `controllers`.
pub fn resolve(duts: &mut [AttachedDut], controllers: &[NamedGpioController]) -> Result<()> {
    let mut names = BTreeSet::new();
    for controller in controllers {
        if !names.insert(&controller.name) {
            bail!("GPIO controller {} is given twice", controller.name);
        }
    }
    for dut in duts {
        for (name, pin) in &mut dut.config.gpio {
            let controller = (controllers.iter())
                .find(|c| c.name == pin.controller)
                .with_context(|| {
                    format!(
                        "GPIO {name} of DUT {} references unknown controller {:?}",
                        dut.board, pin.controller
                    )
                })?;
            pin.controller_spec = Some(controller.spec.clone());
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    #[test]
    fn controllers_parse_from_their_driver_and_config() {
        let c: NamedGpioController = "rp1,driver=linux-gpiochip,config.label=pinctrl-rp1"
            .parse()
            .unwrap();
        assert_eq!(c.name, "rp1");
        assert_eq!(c.spec.driver, "linux-gpiochip");
        assert_eq!(json!(c.spec.config), json!({"label": "pinctrl-rp1"}));
        assert!("rp1".parse::<NamedGpioController>().is_err());
        assert!(
            "rp1,driver=x,label=y"
                .parse::<NamedGpioController>()
                .is_err()
        );
    }

    #[test]
    fn pins_parse_from_their_settings() {
        let (pin, spec) = GpioPinSpec::parse(
            "P0.13:controller=rp1:config.offset=21:modes=digital_in+digital_out:\
             inverted=true:drive=open_drain",
        )
        .unwrap();
        assert_eq!(pin, "P0.13");
        assert_eq!(spec.controller, "rp1");
        // Config values are strings, which the driver interprets:
        assert_eq!(json!(spec.config), json!({"offset": "21"}));
        assert_eq!(spec.modes, ["digital_in", "digital_out"]);
        assert!(spec.inverted);
        assert_eq!(spec.drive, Some(GpioDrive::OpenDrain));

        let (_, spec) = GpioPinSpec::parse("P1.01:controller=rp1").unwrap();
        assert!(!spec.inverted && spec.drive.is_none());

        for invalid in [
            "P0.13",
            "P0.13:config.offset=21",
            // The active level of a pin is a property of the board:
            "P0.13:controller=rp1:active=low",
            "P0.13:controller=rp1:drive=strong",
            "P0.13:controller=rp1:inverted=yes",
            "P0.13:controller=rp1:offset=21",
            ":controller=rp1",
        ] {
            assert!(GpioPinSpec::parse(invalid).is_err(), "{invalid}");
        }
    }

    #[test]
    fn pins_resolve_their_controller() {
        let controllers: Vec<NamedGpioController> =
            vec!["rp1,driver=linux-gpiochip".parse().unwrap()];
        let mut duts: Vec<AttachedDut> =
            vec!["nrf52840dk,gpio=P0.11:controller=rp1".parse().unwrap()];
        resolve(&mut duts, &controllers).unwrap();
        let spec = duts[0].config.gpio["P0.11"].controller_spec.as_ref();
        assert_eq!(spec.unwrap().driver, "linux-gpiochip");

        let mut unknown: Vec<AttachedDut> =
            vec!["nrf52840dk,gpio=P0.11:controller=exp".parse().unwrap()];
        assert!(resolve(&mut unknown, &controllers).is_err());
        let twice = [controllers[0].clone(), controllers[0].clone()];
        assert!(resolve(&mut duts, &twice).is_err());
    }
}
