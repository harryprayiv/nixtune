//! What the deck keeps across a restart: Kissaten mode and its fade, and
//! the level last asked for. One line in one file under the deck's
//! StateDirectory, replaced whole (written beside it, then renamed over
//! it), so a power cut leaves either the old line or the new one.
//!
//!   kissaten fade_ms order pivot target_percent
//!   1 2500 3 50 62

use crate::core::Settings;
use crate::proto::{FADE_LEAST, FADE_MOST};
use std::fs;
use std::io;
use std::path::{Path, PathBuf};

pub struct Store {
    path: PathBuf,
}

impl Store {
    pub fn new(dir: &Path) -> Store {
        Store {
            path: dir.join("settings"),
        }
    }

    /// The stored settings and level, or the defaults and none when there
    /// is no file or it does not read as one.
    pub fn load(&self) -> (Settings, Option<u32>) {
        fs::read_to_string(&self.path)
            .ok()
            .and_then(|text| parse(&text))
            .map_or((Settings::DEFAULT, None), |(s, t)| (s, Some(t)))
    }

    pub fn save(&self, settings: Settings, target: u32) -> io::Result<()> {
        let fresh = self.path.with_extension("new");
        fs::write(&fresh, line(settings, target))?;
        fs::rename(&fresh, &self.path)
    }
}

fn line(s: Settings, target: u32) -> String {
    format!(
        "{} {} {} {} {}\n",
        u8::from(s.kissaten),
        s.fade_ms,
        s.order,
        s.pivot,
        target
    )
}

fn parse(text: &str) -> Option<(Settings, u32)> {
    let n: Vec<u32> = text
        .split_whitespace()
        .map(str::parse)
        .collect::<Result<_, _>>()
        .ok()?;
    let [k, fade, order, pivot, target] = n.as_slice() else {
        return None;
    };
    let ok = *k <= 1
        && (FADE_LEAST..=FADE_MOST).contains(fade)
        && (1..=5).contains(order)
        && *pivot <= 100
        && *target <= 100;
    ok.then_some((
        Settings {
            kissaten: *k == 1,
            fade_ms: *fade,
            order: *order as u8,
            pivot: *pivot as u8,
        },
        *target,
    ))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_line_reads_back_as_itself() {
        let s = Settings {
            kissaten: true,
            fade_ms: 4000,
            order: 5,
            pivot: 20,
        };
        assert_eq!(parse(&line(s, 62)), Some((s, 62)));
    }

    #[test]
    fn anything_else_is_not_read() {
        for bad in [
            "",
            "1 2500 3 50",
            "2 2500 3 50 62",
            "1 100 3 50 62",
            "1 2500 9 50 62",
            "1 2500 3 50 101",
            "x",
        ] {
            assert_eq!(parse(bad), None, "{bad}");
        }
    }

    #[test]
    fn saved_and_loaded_through_a_file() {
        let dir = std::env::temp_dir().join(format!("nixtune-deck-test-{}", std::process::id()));
        fs::create_dir_all(&dir).unwrap();
        let store = Store::new(&dir);
        assert_eq!(store.load(), (Settings::DEFAULT, None));
        store.save(Settings::DEFAULT, 40).unwrap();
        assert_eq!(store.load(), (Settings::DEFAULT, Some(40)));
        fs::remove_dir_all(&dir).unwrap();
    }
}