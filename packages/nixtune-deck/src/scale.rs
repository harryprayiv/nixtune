//! What the level is written in, and how MPD's 0 to 100 maps onto it.
//!
//! The page and MPD speak 0 to 100, ALSA's normalized mapping, where the
//! percentage is 10^(dB/60): 100 is 0 dB, 50 is -18 dB, 10 is -60 dB. One
//! step of that scale is 0.3 dB near 50 and 4.8 dB near 5, so the level is
//! never moved in it. A card whose control has a plain decibel scale wider
//! than 24 dB is moved in its own raw steps (half a decibel each on the
//! DAC2 HD), and every step is then the same size to the ear. A control
//! without one, and MPD's software mixer, are moved in whole percent,
//! because there is nothing finer.

/// A control's range and step, as calibrated at start.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct Scale {
    /// The raw value that is mute (decibel scale), or 0 (percent).
    pub lo: i64,
    /// The raw value that is full level, or 100.
    pub hi: i64,
    /// Hundredths of a decibel per raw step; 0 for a percent scale.
    pub step_cdb: i64,
    /// Whether the control's lowest value is mute rather than a level.
    pub lowest_is_mute: bool,
}

impl Scale {
    pub const PERCENT: Scale = Scale {
        lo: 0,
        hi: 100,
        step_cdb: 0,
        lowest_is_mute: true,
    };

    pub fn decibel(&self) -> bool {
        self.step_cdb > 0
    }

    /// The scale for a control with these raw limits and this decibel
    /// step, or the percent scale when the control's range is 24 dB or
    /// less: there ALSA maps the percentage in a straight line, and whole
    /// percent is then as fine as the card is.
    pub fn from_card(lo: i64, hi: i64, step_cdb: i64, lowest_is_mute: bool) -> Scale {
        if step_cdb > 0 && hi > lo && (hi - lo) * step_cdb > 2400 {
            Scale {
                lo,
                hi,
                step_cdb,
                lowest_is_mute,
            }
        } else {
            Scale::PERCENT
        }
    }

    fn min_norm(&self) -> f64 {
        let range_db = ((self.hi - self.lo) * self.step_cdb) as f64 / 100.0;
        10f64.powf(-range_db / 60.0)
    }

    /// A level on MPD's scale as the nearest unit.
    pub fn to_units(self, percent: u32) -> i64 {
        let p = percent.min(100);
        if !self.decibel() {
            return i64::from(p);
        }
        if p == 0 {
            return self.lo;
        }
        let mut n = f64::from(p) / 100.0;
        if !self.lowest_is_mute {
            let mn = self.min_norm();
            n = n * (1.0 - mn) + mn;
        }
        let u = self.hi as f64 + (60.0 * n.log10()) / (self.step_cdb as f64 / 100.0);
        (u.round() as i64).clamp(self.lo, self.hi)
    }

    /// A unit as the level MPD reports for it.
    pub fn to_percent(self, units: i64) -> u32 {
        if !self.decibel() {
            return units.clamp(0, 100) as u32;
        }
        if units <= self.lo {
            return 0;
        }
        let db = ((units.min(self.hi) - self.hi) * self.step_cdb) as f64 / 100.0;
        let mut n = 10f64.powf(db / 60.0);
        if !self.lowest_is_mute {
            let mn = self.min_norm();
            n = (n - mn) / (1.0 - mn);
        }
        (n * 100.0).round().clamp(0.0, 100.0) as u32
    }

    /// Units in this many hundredths of a decibel, or the whole range on a
    /// percent scale.
    fn of_cdb(&self, cdb: i64) -> f64 {
        if self.decibel() {
            cdb as f64 / self.step_cdb as f64
        } else {
            (self.hi - self.lo) as f64
        }
    }

    /// How far a fade travels before the level is muted: 48 dB, which is
    /// inaudible against what was playing. On a percent scale, all of it.
    pub fn span(&self) -> f64 {
        self.of_cdb(4800)
    }

    /// Levels more than 72 dB down are not travelled through when a
    /// person moves the level. On a percent scale there is no floor.
    pub fn floor(&self) -> f64 {
        if self.decibel() {
            (self.hi as f64 - self.of_cdb(7200)).max(self.lo as f64)
        } else {
            self.lo as f64
        }
    }

    /// The fastest a person's move climbs, units a second: 24 dB a
    /// second, or 14 percent.
    pub fn up_speed(&self) -> f64 {
        if self.decibel() {
            2400.0 / self.step_cdb as f64
        } else {
            14.0
        }
    }

    /// The fastest a person's move falls: 60 dB a second, or 30 percent.
    pub fn down_speed(&self) -> f64 {
        if self.decibel() {
            6000.0 / self.step_cdb as f64
        } else {
            30.0
        }
    }
}

/// The card's index from /proc/asound/cards, whose lines name each card
/// as ` 0 [sndrpihifiberry]: ...`. amixer wants the index; resolving the
/// id through alsa-lib's configuration reports a missing control device
/// as an invalid card number.
pub fn card_index(cards: &str, id: &str) -> Option<u32> {
    cards.lines().find_map(|line| {
        let open = line.find('[')?;
        let close = line[open..].find(']')? + open;
        if line[open + 1..close].trim() == id {
            line[..open].trim().parse().ok()
        } else {
            None
        }
    })
}

/// The raw limits from `amixer sget`: the line `Limits: Playback 0 - 255`.
pub fn parse_limits(sget: &str) -> Option<(i64, i64)> {
    let line = sget.lines().find(|l| l.contains("Limits:"))?;
    let words: Vec<&str> = line.split_whitespace().collect();
    let at = words.iter().position(|w| *w == "Playback")?;
    let lo = words.get(at + 1)?.parse().ok()?;
    let hi = words.get(at + 3)?.parse().ok()?;
    Some((lo, hi))
}

/// The raw level from `amixer sget`: the first `: Playback N [` line.
pub fn parse_raw(sget: &str) -> Option<i64> {
    sget.lines().find_map(|line| {
        let (_, rest) = line.split_once(": Playback ")?;
        let mut words = rest.split_whitespace();
        let value = words.next()?.parse().ok()?;
        words.next().filter(|w| w.starts_with('['))?;
        Some(value)
    })
}

/// The decibel step and whether the lowest value is mute, from `amixer
/// cget`: the line `| dBscale-min=-127.50dB,step=0.50dB,mute=1`.
pub fn parse_db_scale(cget: &str) -> Option<(i64, bool)> {
    let line = cget.lines().find(|l| l.contains("dBscale-min="))?;
    let step = line.split("step=").nth(1)?.split("dB").next()?;
    let mute = line.split("mute=").nth(1)?.trim();
    let step: f64 = step.trim().parse().ok()?;
    let mute: i64 = mute
        .chars()
        .take_while(char::is_ascii_digit)
        .collect::<String>()
        .parse()
        .ok()?;
    Some(((step * 100.0).round() as i64, mute == 1))
}

#[cfg(test)]
mod tests {
    use super::*;

    const DAC2HD: Scale = Scale {
        lo: 0,
        hi: 255,
        step_cdb: 50,
        lowest_is_mute: true,
    };

    #[test]
    fn full_and_mute_are_the_ends() {
        assert_eq!(DAC2HD.to_units(100), 255);
        assert_eq!(DAC2HD.to_units(0), 0);
        assert_eq!(DAC2HD.to_percent(255), 100);
        assert_eq!(DAC2HD.to_percent(0), 0);
    }

    #[test]
    fn the_mapping_is_alsas_normalized_one() {
        // 50 is -18.06 dB, 36 half-decibel steps under full.
        assert_eq!(DAC2HD.to_units(50), 255 - 36);
        // 10 is -60 dB.
        assert_eq!(DAC2HD.to_units(10), 255 - 120);
    }

    #[test]
    fn percent_survives_the_round_trip() {
        for p in 0..=100 {
            let back = DAC2HD.to_percent(DAC2HD.to_units(p));
            assert!(back.abs_diff(p) <= 1, "{p} came back as {back}");
        }
    }

    #[test]
    fn a_control_without_mute_at_the_bottom_maps_its_lowest_to_zero() {
        let s = Scale::from_card(0, 100, 50, false);
        assert!(s.decibel());
        assert_eq!(s.to_units(0), 0);
        assert_eq!(s.to_percent(0), 0);
        assert_eq!(s.to_units(100), 100);
        for p in 1..=100 {
            let back = s.to_percent(s.to_units(p));
            assert!(back.abs_diff(p) <= 1, "{p} came back as {back}");
        }
    }

    #[test]
    fn a_narrow_control_is_moved_in_percent() {
        assert_eq!(Scale::from_card(0, 40, 50, true), Scale::PERCENT);
        assert_eq!(Scale::from_card(0, 255, 0, true), Scale::PERCENT);
    }

    #[test]
    fn span_floor_and_speeds_are_in_decibels() {
        assert_eq!(DAC2HD.span(), 96.0);
        assert_eq!(DAC2HD.floor(), 255.0 - 144.0);
        assert_eq!(DAC2HD.up_speed(), 48.0);
        assert_eq!(DAC2HD.down_speed(), 120.0);
        assert_eq!(Scale::PERCENT.span(), 100.0);
        assert_eq!(Scale::PERCENT.floor(), 0.0);
    }

    #[test]
    fn cards_are_found_by_id() {
        let cards = " 0 [vc4hdmi        ]: vc4-hdmi - vc4-hdmi\n                      vc4-hdmi\n 1 [sndrpihifiberry]: HifiberryDacp - snd_rpi_hifiberry_dacplus\n";
        assert_eq!(card_index(cards, "sndrpihifiberry"), Some(1));
        assert_eq!(card_index(cards, "vc4hdmi"), Some(0));
        assert_eq!(card_index(cards, "nothing"), None);
    }

    #[test]
    fn amixer_output_is_read() {
        let sget = "Simple mixer control 'DAC',0\n  Capabilities: pvolume\n  Playback channels: Front Left - Front Right\n  Limits: Playback 0 - 255\n  Mono:\n  Front Left: Playback 207 [81%] [-24.00dB]\n  Front Right: Playback 207 [81%] [-24.00dB]\n";
        assert_eq!(parse_limits(sget), Some((0, 255)));
        assert_eq!(parse_raw(sget), Some(207));
        let cget = "numid=1,iface=MIXER,name='DAC Playback Volume'\n  ; type=INTEGER,access=rw---R--,values=2,min=0,max=255,step=0\n  : values=207,207\n  | dBscale-min=-127.50dB,step=0.50dB,mute=1\n";
        assert_eq!(parse_db_scale(cget), Some((50, true)));
    }
}