//! The lines a page sends the deck, and the lines the deck sends back.
//!
//! One line per request, over a websocket that websocat turns into a TCP
//! connection with a newline after every message:
//!
//!   level N            the level wanted, 0 to 100 on MPD's scale
//!   cut K              the next K lines are MPD commands that change what
//!                      is audible; the deck runs them as one command list
//!                      in silence
//!   hold               stay silent after cuts until `release` (a scrub)
//!   release
//!   kissaten 0|1       Kissaten mode off or on
//!   fade MS            Kissaten mode's fade time, 500 to 12000
//!   curve ORDER PIVOT  its curve: order 1 to 5, pivot 0 to 100
//!
//! The deck says:
//!
//!   settings K FADE ORDER PIVOT   when a page connects and on every change
//!   level TARGET SOUNDING CUT     where the level is going, where it is,
//!                                 and 1 while a cut is under way (from the
//!                                 start of its fade down to the end of its
//!                                 fade up), at most ten times a second
//!   err REASON                    to the page whose request was refused
//!
//! A cut may only carry the commands below. The deck is not a security
//! boundary (a page already speaks MPD), but a command outside this list
//! could end the deck's own MPD connection (`close`), leave it waiting
//! forever (`idle`), or answer in a way it does not read (binary replies).

/// The verbs a cut may carry.
pub const CUT_VERBS: &[&str] = &[
    "play",
    "playid",
    "pause",
    "stop",
    "next",
    "previous",
    "seek",
    "seekid",
    "seekcur",
    "clear",
    "add",
    "addid",
    "findadd",
    "searchadd",
    "load",
    "delete",
    "deleteid",
];

/// The most lines one cut may carry: Kissaten mode queues at most 4000
/// tracks at once, each an `add`, plus `clear` and `play`.
pub const CUT_MOST: usize = 10_000;

pub const FADE_LEAST: u32 = 500;
pub const FADE_MOST: u32 = 12_000;

#[derive(Clone, Debug, PartialEq)]
pub enum Request {
    Level(u32),
    Cut(Vec<String>),
    Hold,
    Release,
    Kissaten(bool),
    Fade(u32),
    Curve(u8, u8),
}

/// Turns one connection's lines into requests. It holds the lines of a
/// cut until the last of them has arrived.
#[derive(Debug, Default)]
pub struct Framer {
    cut: Option<(usize, Vec<String>)>,
}

impl Framer {
    /// One line in. Nothing out while a cut is still arriving.
    pub fn line(&mut self, raw: &str) -> Option<Result<Request, String>> {
        let line = raw.trim_end_matches(['\r', '\n']);
        if let Some((want, mut lines)) = self.cut.take() {
            lines.push(line.to_string());
            if lines.len() < want {
                self.cut = Some((want, lines));
                return None;
            }
            return Some(check_cut(lines));
        }
        let line = line.trim();
        if line.is_empty() {
            return None;
        }
        let mut words = line.split_whitespace();
        let verb = words.next().unwrap_or("");
        let args: Vec<&str> = words.collect();
        Some(match (verb, args.as_slice()) {
            ("level", [n]) => number(n, 0, 100).map(Request::Level),
            ("cut", [k]) => match k.parse::<usize>() {
                Ok(k) if (1..=CUT_MOST).contains(&k) => {
                    self.cut = Some((k, Vec::with_capacity(k)));
                    return None;
                }
                _ => Err(format!("cut takes 1 to {CUT_MOST} lines")),
            },
            ("hold", []) => Ok(Request::Hold),
            ("release", []) => Ok(Request::Release),
            ("kissaten", ["0"]) => Ok(Request::Kissaten(false)),
            ("kissaten", ["1"]) => Ok(Request::Kissaten(true)),
            ("fade", [ms]) => number(ms, FADE_LEAST, FADE_MOST).map(Request::Fade),
            ("curve", [o, p]) => {
                number(o, 1, 5).and_then(|o| number(p, 0, 100).map(|p| Request::Curve(o as u8, p as u8)))
            }
            _ => Err("expected: level N, cut K, hold, release, kissaten 0|1, fade MS or curve ORDER PIVOT".into()),
        })
    }
}

fn number(s: &str, least: u32, most: u32) -> Result<u32, String> {
    match s.parse::<u32>() {
        Ok(n) if (least..=most).contains(&n) => Ok(n),
        _ => Err(format!("not a number from {least} to {most}: {s}")),
    }
}

fn check_cut(lines: Vec<String>) -> Result<Request, String> {
    for l in &lines {
        let verb = l.split_whitespace().next().unwrap_or("");
        if !CUT_VERBS.contains(&verb) {
            return Err(format!("a cut cannot carry: {verb}"));
        }
    }
    Ok(Request::Cut(lines))
}

#[cfg(test)]
mod tests {
    use super::*;

    fn feed(f: &mut Framer, lines: &[&str]) -> Vec<Result<Request, String>> {
        lines.iter().filter_map(|l| f.line(l)).collect()
    }

    #[test]
    fn simple_requests() {
        let mut f = Framer::default();
        assert_eq!(
            feed(
                &mut f,
                &[
                    "level 40",
                    "hold",
                    "release",
                    "kissaten 1",
                    "fade 2500",
                    "curve 3 50"
                ]
            ),
            vec![
                Ok(Request::Level(40)),
                Ok(Request::Hold),
                Ok(Request::Release),
                Ok(Request::Kissaten(true)),
                Ok(Request::Fade(2500)),
                Ok(Request::Curve(3, 50)),
            ]
        );
    }

    #[test]
    fn a_cut_arrives_whole() {
        let mut f = Framer::default();
        assert_eq!(f.line("cut 3"), None);
        assert_eq!(f.line("clear"), None);
        assert_eq!(f.line("add \"a b/c.flac\""), None);
        assert_eq!(
            f.line("play"),
            Some(Ok(Request::Cut(vec![
                "clear".into(),
                "add \"a b/c.flac\"".into(),
                "play".into()
            ])))
        );
        assert_eq!(f.line("level 3"), Some(Ok(Request::Level(3))));
    }

    #[test]
    fn a_cut_refuses_what_could_upset_the_connection() {
        let mut f = Framer::default();
        assert_eq!(f.line("cut 2"), None);
        assert_eq!(f.line("next"), None);
        assert!(matches!(f.line("close"), Some(Err(_))));
        assert_eq!(f.line("level 3"), Some(Ok(Request::Level(3))));
        for bad in ["idle", "command_list_begin", "albumart x 0", "setvol 3"] {
            let mut f = Framer::default();
            f.line("cut 1");
            assert!(matches!(f.line(bad), Some(Err(_))), "{bad}");
        }
    }

    #[test]
    fn out_of_range_is_refused() {
        let mut f = Framer::default();
        for bad in [
            "level 101",
            "level -1",
            "fade 499",
            "fade 12001",
            "curve 0 50",
            "curve 3 101",
            "cut 0",
            "cut 10001",
            "kissaten 2",
            "level",
            "dip",
        ] {
            assert!(matches!(f.line(bad), Some(Err(_))), "{bad}");
        }
    }

    #[test]
    fn blank_lines_are_nothing() {
        let mut f = Framer::default();
        assert_eq!(f.line(""), None);
        assert_eq!(f.line("   \r"), None);
    }
}