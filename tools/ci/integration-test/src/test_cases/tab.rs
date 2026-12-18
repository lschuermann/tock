// Licensed under the Apache License, Version 2.0 or the MIT License.
// SPDX-License-Identifier: Apache-2.0 OR MIT
// Copyright Tock Contributors 2026.

//! Reading TBFs out of TABs (Tock Application Bundles), which are tar archives
//! with one TBF per target the app was built for.

use anyhow::{Context, Result, bail};
use fs_err as fs;
use std::path::Path;

/// Size of a tar header, and the unit in which tar stores file contents.
const BLOCK: usize = 512;

/// Return the TBF which the TAB at `tab` holds for the libtock-c target
/// `target` (an entry of
/// [`Board::libtock_c_targets`](crate::boards::Board::libtock_c_targets)).
pub fn tbf(tab: &Path, target: &str) -> Result<Vec<u8>> {
    let name = format!("{}.tbf", tbf_name(target));
    let archive = fs::read(tab)?;
    find(&archive, &name)
        .with_context(|| format!("failed to read {}", tab.display()))?
        .with_context(|| format!("{} holds no {name}", tab.display()))
}

/// Return the name of the TBF which libtock-c builds for `target`.
///
/// A target is either an architecture (e.g., `cortex-m4`), or has the form
/// `<arch>|<name>|<flash>|<ram>` for apps which are not position-independent.
pub fn tbf_name(target: &str) -> &str {
    target.split('|').nth(1).unwrap_or(target)
}

/// Return the contents of the file `name` in the tar archive `archive`, or
/// `None` if it holds no such file.
fn find(archive: &[u8], name: &str) -> Result<Option<Vec<u8>>> {
    let mut offset = 0;
    while let Some(header) = archive.get(offset..offset + BLOCK) {
        // An empty block ends the archive:
        if header.iter().all(|&b| b == 0) {
            break;
        }
        let path = field(&header[0..100]);
        let size = usize::from_str_radix(field(&header[124..136]).trim(), 8)
            .with_context(|| format!("bad size of {path:?} in the archive"))?;
        let start = offset + BLOCK;
        let Some(contents) = archive.get(start..start + size) else {
            bail!("the archive ends within {path:?}");
        };
        // elf2tab names its files without a directory, but other tools prefix
        // them with `./`:
        if path.strip_prefix("./").unwrap_or(path) == name {
            return Ok(Some(contents.to_vec()));
        }
        offset = start + size.div_ceil(BLOCK) * BLOCK;
    }
    Ok(None)
}

/// Return the text of a NUL-terminated header field.
fn field(bytes: &[u8]) -> &str {
    let end = bytes.iter().position(|&b| b == 0).unwrap_or(bytes.len());
    std::str::from_utf8(&bytes[..end]).unwrap_or("")
}

#[cfg(test)]
mod tests {
    use super::{BLOCK, find, tbf_name};

    /// Return a tar archive holding `files`.
    fn archive(files: &[(&str, &[u8])]) -> Vec<u8> {
        let mut tar = Vec::new();
        for (name, contents) in files {
            let mut header = [0u8; BLOCK];
            header[..name.len()].copy_from_slice(name.as_bytes());
            let size = format!("{:011o}", contents.len());
            header[124..135].copy_from_slice(size.as_bytes());
            tar.extend_from_slice(&header);
            tar.extend_from_slice(contents);
            tar.resize(tar.len().div_ceil(BLOCK) * BLOCK, 0);
        }
        tar.extend_from_slice(&[0; 2 * BLOCK]);
        tar
    }

    #[test]
    fn finds_files_after_others() {
        let long = [7u8; BLOCK + 1];
        let tar = archive(&[("metadata.toml", &long), ("./cortex-m4.tbf", b"tbf")]);
        assert_eq!(find(&tar, "cortex-m4.tbf").unwrap().unwrap(), b"tbf");
        assert_eq!(find(&tar, "metadata.toml").unwrap().unwrap(), long);
        assert!(find(&tar, "rv32imc.tbf").unwrap().is_none());
    }

    #[test]
    fn names_follow_from_targets() {
        assert_eq!(tbf_name("cortex-m4"), "cortex-m4");
        assert_eq!(
            tbf_name("rv32imc|rv32imc.0x20030080.0x10005000|0x20030080|0x10005000"),
            "rv32imc.0x20030080.0x10005000"
        );
    }
}
