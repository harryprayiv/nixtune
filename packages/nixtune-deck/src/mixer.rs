//! Writing the level, and finding out at start what it is written in.
//!
//! A card with a control of its own is written through ONE amixer that
//! stays running and reads `sset` lines on its standard input (amixer
//! -s, which keeps the mixer handle open between lines). Starting amixer
//! once per step, as the shell helper did, cost a process and a parse of
//! alsa-lib's configuration every 15 ms of every fade.
//!
//! MPD cannot write these controls: on the DAC2 HD its setvol lands on
//! the mute value every time (nixtune.allium decision 14). MPD still
//! READS them correctly, which is how the deck hears about a level
//! somebody else set.
//!
//! A host with no control (HDMI) has MPD's software mixer, written with
//! setvol (mpd.rs, SoftwareLevel).

use crate::mpd::SoftwareLevel;
use crate::scale::{self, Scale};
use std::io::{self, Write};
use std::path::PathBuf;
use std::process::{Child, ChildStdin, Command, Stdio};

pub struct Card {
    pub amixer: PathBuf,
    pub index: u32,
    pub control: String,
}

impl Card {
    /// The card by its id, as /proc/asound/cards names it.
    pub fn find(amixer: PathBuf, id: &str, control: &str) -> io::Result<Card> {
        if control.contains(['\'', '"', '\n']) {
            return Err(io::Error::other(format!(
                "a control name the deck cannot quote: {control}"
            )));
        }
        let cards = std::fs::read_to_string("/proc/asound/cards")?;
        let index = scale::card_index(&cards, id)
            .ok_or_else(|| io::Error::other(format!("no card called {id}")))?;
        Ok(Card {
            amixer,
            index,
            control: control.to_string(),
        })
    }

    fn amixer(&self, args: &[&str]) -> io::Result<String> {
        let out = Command::new(&self.amixer)
            .arg("-c")
            .arg(self.index.to_string())
            .args(args)
            .stdin(Stdio::null())
            .stderr(Stdio::null())
            .output()?;
        if !out.status.success() {
            return Err(io::Error::other(format!(
                "amixer {} failed",
                args.join(" ")
            )));
        }
        Ok(String::from_utf8_lossy(&out.stdout).into_owned())
    }

    /// What the control is moved in, and where it is now. A control with
    /// a plain decibel scale wider than 24 dB is moved in its raw steps;
    /// any other is moved in ALSA's mapped percent.
    pub fn calibrate(&self) -> io::Result<(Scale, i64)> {
        let sget = self.amixer(&["sget", &self.control])?;
        let cget = self
            .amixer(&["cget", &format!("name='{} Playback Volume'", self.control)])
            .unwrap_or_default();
        if let (Some((lo, hi)), Some((step, mute)), Some(raw)) = (
            scale::parse_limits(&sget),
            scale::parse_db_scale(&cget),
            scale::parse_raw(&sget),
        ) {
            let s = Scale::from_card(lo, hi, step, mute);
            if s.decibel() {
                return Ok((s, raw));
            }
        }
        let mapped = self.amixer(&["-M", "sget", &self.control])?;
        let pct = mapped
            .lines()
            .find_map(|l| {
                let open = l.find('[')?;
                let close = l[open..].find("%]")? + open;
                l[open + 1..close].parse::<i64>().ok()
            })
            .ok_or_else(|| io::Error::other("amixer did not report the level"))?;
        Ok((Scale::PERCENT, pct))
    }
}

/// The one amixer that writes the card.
pub struct CardLevel {
    card: Card,
    decibel: bool,
    child: Option<(Child, ChildStdin)>,
}

impl CardLevel {
    pub fn new(card: Card, scale: Scale) -> CardLevel {
        CardLevel {
            card,
            decibel: scale.decibel(),
            child: None,
        }
    }

    fn spawn(&self) -> io::Result<(Child, ChildStdin)> {
        let mut cmd = Command::new(&self.card.amixer);
        cmd.arg("-q").arg("-c").arg(self.card.index.to_string());
        if !self.decibel {
            cmd.arg("-M");
        }
        let mut child = cmd
            .arg("-s")
            .stdin(Stdio::piped())
            .stdout(Stdio::null())
            .stderr(Stdio::inherit())
            .spawn()?;
        let stdin = child
            .stdin
            .take()
            .ok_or_else(|| io::Error::other("amixer has no stdin"))?;
        Ok((child, stdin))
    }

    /// Write one level. A write that fails starts a fresh amixer and is
    /// tried once more on it.
    pub fn set(&mut self, units: i64) {
        let line = if self.decibel {
            format!("sset '{}' {}\n", self.card.control, units)
        } else {
            format!("sset '{}' {}%\n", self.card.control, units)
        };
        for _ in 0..2 {
            if self.child.is_none() {
                match self.spawn() {
                    Ok(c) => self.child = Some(c),
                    Err(e) => {
                        eprintln!("nixtune-deck: cannot start amixer: {e}");
                        return;
                    }
                }
            }
            if let Some((_, stdin)) = self.child.as_mut() {
                if stdin
                    .write_all(line.as_bytes())
                    .and_then(|_| stdin.flush())
                    .is_ok()
                {
                    return;
                }
            }
            if let Some((mut child, _)) = self.child.take() {
                let _ = child.kill();
                let _ = child.wait();
            }
        }
        eprintln!("nixtune-deck: the level could not be written");
    }
}

pub enum Level {
    Card(CardLevel),
    Software(SoftwareLevel),
}

impl Level {
    pub fn set(&mut self, units: i64) {
        match self {
            Level::Card(c) => c.set(units),
            Level::Software(s) => s.set(units),
        }
    }
}