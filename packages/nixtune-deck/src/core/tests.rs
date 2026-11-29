//! The deck against a pretend MPD and a pretend clock.
//!
//! The pretend MPD behaves the way the real one does where it matters: a
//! cut takes a while to be answered, the old sound is gone once it is
//! answered (MPD cancels its outputs before it answers a skip or a seek),
//! and the new sound starts a while after that. Every run checks the
//! rules the deck exists to keep:
//!
//!   S1  a cut that changes what is audible lands while the level is muted
//!   S2  between a cut being asked for and MPD carrying it out, the level
//!       only goes down
//!   S3  new sound starts at a level no higher than 48 dB under the target
//!   S4  while something plays the level never jumps, except to mute from
//!       48 dB down and from mute to 48 dB under the target
//!   S5  every cut is carried out exactly once, in the order asked, and
//!       the deck comes to rest at the level asked for

use super::*;
use crate::proto::Request;
use std::cmp::Reverse;
use std::collections::BinaryHeap;

const DAC: Scale = Scale {
    lo: 0,
    hi: 255,
    step_cdb: 50,
    lowest_is_mute: true,
};

fn config() -> Config {
    Config {
        scale: DAC,
        fade_out: 320,
        fade_in: 900,
        crossfade_off: Some(6),
    }
}

/// A small, fixed random number generator, so a failing seed fails the
/// same way every time.
struct Rng(u64);

impl Rng {
    fn next(&mut self) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0
    }
    fn below(&mut self, n: u64) -> u64 {
        self.next() % n
    }
}

#[derive(Clone, Debug)]
enum Pending {
    Page(ConnId, Request),
    Core(Event),
    /// The pretend MPD carries out a cut.
    Carry(Vec<String>),
    /// The new sound after a cut reaches the room.
    AudioStarts(u64),
}

/// The pretend MPD.
struct Mpd {
    state: PlayState,
    song: u64,
    elapsed: f64,
    /// Changes with every cut that changes what is audible.
    epoch: u64,
    /// Whether sound is coming out, and since when.
    sounding: bool,
    sounding_since: Ms,
    volume: i32,
    xfade: u32,
    answer: (Ms, Ms),
    start: (Ms, Ms),
    executed: Vec<Vec<String>>,
}

impl Mpd {
    fn status(&self) -> Status {
        Status {
            state: self.state,
            songid: Some(self.song),
            elapsed: Some(self.elapsed),
            volume: Some(self.volume),
            xfade: Some(self.xfade),
        }
    }

    /// Carry out a cut. Returns whether new sound is on its way.
    fn run(&mut self, lines: &[String]) -> bool {
        self.executed.push(lines.to_vec());
        let before = (self.state, self.epoch);
        for l in lines {
            let mut w = l.split_whitespace();
            match (w.next().unwrap_or(""), w.next()) {
                ("next", _) => {
                    self.song += 1;
                    self.elapsed = 0.0;
                    self.state = PlayState::Play;
                    self.epoch += 1;
                }
                ("previous", _) => {
                    self.song = self.song.saturating_sub(1);
                    self.elapsed = 0.0;
                    self.state = PlayState::Play;
                    self.epoch += 1;
                }
                ("play", _) | ("playid", _) => {
                    if self.state != PlayState::Play {
                        self.elapsed = 0.0;
                    }
                    self.state = PlayState::Play;
                    self.epoch += 1;
                }
                ("pause", Some("1")) => {
                    if self.state == PlayState::Play {
                        self.state = PlayState::Pause;
                    }
                }
                ("pause", Some("0")) => {
                    if self.state == PlayState::Pause {
                        self.state = PlayState::Play;
                        self.epoch += 1;
                    }
                }
                ("seekcur", Some(t)) => {
                    if self.state != PlayState::Stop {
                        self.elapsed = t.parse().unwrap_or(0.0);
                        self.epoch += 1;
                    }
                }
                ("clear", _) | ("stop", _) => {
                    self.state = PlayState::Stop;
                    self.elapsed = 0.0;
                }
                _ => {}
            }
        }
        let changed = (self.state, self.epoch) != before;
        if changed || self.state != PlayState::Play {
            self.sounding = false;
        }
        changed && self.state == PlayState::Play
    }
}

struct World {
    core: Core,
    mpd: Mpd,
    now: Ms,
    queue: BinaryHeap<Reverse<(Ms, u64, usize)>>,
    items: Vec<Option<Pending>>,
    seq: u64,
    rng: Rng,
    gain: i64,
    /// Cuts asked for and not yet carried out.
    pending_cuts: usize,
    asked_cuts: Vec<Vec<String>>,
    violations: Vec<String>,
}

impl World {
    fn new(seed: u64, settings: Settings) -> World {
        let mut w = World {
            core: Core::new(config(), settings, Some(80), DAC.to_units(80), 0),
            mpd: Mpd {
                state: PlayState::Play,
                song: 1,
                elapsed: 10.0,
                epoch: 0,
                sounding: true,
                sounding_since: 0,
                volume: 80,
                xfade: 0,
                answer: (1, 120),
                start: (20, 600),
                executed: Vec::new(),
            },
            now: 0,
            queue: BinaryHeap::new(),
            items: Vec::new(),
            seq: 0,
            rng: Rng(seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1),
            gain: DAC.to_units(80),
            pending_cuts: 0,
            asked_cuts: Vec::new(),
            violations: Vec::new(),
        };
        w.at(0, Pending::Core(Event::Link(true)));
        let s = w.mpd.status();
        w.at(
            1,
            Pending::Core(Event::Report {
                status: s,
                mixer: true,
            }),
        );
        w.at(2, Pending::Core(Event::Opened(1)));
        w
    }

    fn at(&mut self, t: Ms, p: Pending) {
        self.seq += 1;
        self.items.push(Some(p));
        self.queue
            .push(Reverse((t, self.seq, self.items.len() - 1)));
    }

    fn page(&mut self, t: Ms, r: Request) {
        self.at(t, Pending::Page(1, r));
    }

    fn latency(&mut self, (a, b): (Ms, Ms)) -> Ms {
        a + self.rng.below(b - a + 1)
    }

    /// Run until nothing is left to happen or the clock passes `until`.
    fn run_all(&mut self, until: Ms) {
        loop {
            let next_item = self.queue.peek().map(|Reverse((t, _, _))| *t);
            let wake = self.core.next_wake();
            let t = match (next_item, wake) {
                (Some(a), Some(b)) => a.min(b),
                (Some(a), None) => a,
                (None, Some(b)) => b,
                (None, None) => break,
            };
            if t > until {
                break;
            }
            if self.mpd.sounding && self.mpd.state == PlayState::Play {
                let from = self.now.max(self.mpd.sounding_since);
                if t > from {
                    self.mpd.elapsed += (t - from) as f64 / 1000.0;
                }
            }
            self.now = t;
            let item = if next_item == Some(t) {
                let Reverse((_, _, i)) = self.queue.pop().unwrap();
                self.items[i].take()
            } else {
                None
            };
            let effects = match item {
                None => self.core.step(t, None),
                Some(Pending::Core(e)) => self.core.step(t, Some(e)),
                Some(Pending::Page(c, r)) => {
                    // The deck catches up to now first: what it writes on
                    // the way was decided before the request arrived.
                    let before = self.core.step(t, None);
                    self.apply(before);
                    if let Request::Cut(lines) = &r {
                        self.asked_cuts.push(lines.clone());
                        self.pending_cuts += 1;
                    }
                    self.core.step(t, Some(Event::Asked(c, r)))
                }
                Some(Pending::Carry(lines)) => {
                    self.pending_cuts -= 1;
                    if self.mpd.sounding && self.gain != DAC.lo {
                        self.violations
                            .push(format!("S1 at {t}: {lines:?} ran at level {}", self.gain));
                    }
                    if self.mpd.run(&lines) {
                        let epoch = self.mpd.epoch;
                        let d = self.latency(self.mpd.start);
                        self.at(t + d, Pending::AudioStarts(epoch));
                    }
                    let s = self.mpd.status();
                    self.at(
                        t + 1,
                        Pending::Core(Event::Report {
                            status: s,
                            mixer: false,
                        }),
                    );
                    Vec::new()
                }
                Some(Pending::AudioStarts(epoch)) => {
                    if self.mpd.epoch == epoch && self.mpd.state == PlayState::Play {
                        self.mpd.sounding = true;
                        self.mpd.sounding_since = t;
                        let ceiling = (self.core.target - DAC.span()).max(0.0) + 1.0;
                        if self.gain as f64 > ceiling {
                            self.violations.push(format!(
                                "S3 at {t}: new sound started at {} (target {})",
                                self.gain, self.core.target
                            ));
                        }
                    }
                    self.core.step(t, None)
                }
            };
            self.apply(effects);
        }
    }

    fn apply(&mut self, effects: Vec<Effect>) {
        for e in effects {
            match e {
                Effect::Gain(u) => {
                    let audible = self.mpd.sounding;
                    let lo = DAC.lo;
                    let floor = DAC.floor() as i64;
                    let jump = (u - self.gain).abs();
                    let silencing =
                        u == lo && matches!(self.core.phase_name(), "running" | "waiting");
                    let reopening = self.gain == lo
                        && u as f64 <= (self.core.target - DAC.span()).max(0.0) + 1.0;
                    let unheard = u <= floor && self.gain <= floor;
                    if audible && jump > 20 && !silencing && !reopening && !unheard {
                        self.violations.push(format!(
                            "S4 at {}: jump {} -> {} ({})",
                            self.now,
                            self.gain,
                            u,
                            self.core.phase_name()
                        ));
                    }
                    if audible && u > self.gain && self.pending_cuts > 0 {
                        self.violations.push(format!(
                            "S2 at {}: level rose {} -> {} with a cut pending",
                            self.now, self.gain, u
                        ));
                    }
                    self.gain = u;
                    self.mpd.volume = DAC.to_percent(u) as i32;
                }
                Effect::Mpd(job, Work::Cut(lines)) => {
                    let t = self.now + self.latency(self.mpd.answer);
                    self.at(t, Pending::Carry(lines));
                    self.at(t, Pending::Core(Event::Done(job, Ok(()))));
                }
                Effect::Mpd(job, Work::Status) => {
                    let t = self.now + self.latency((1, 8));
                    let s = self.mpd.status();
                    self.at(t, Pending::Core(Event::Polled(job, Ok(s))));
                }
                Effect::Mpd(job, Work::Crossfade(n)) => {
                    self.mpd.xfade = n;
                    self.at(self.now + 2, Pending::Core(Event::Done(job, Ok(()))));
                }
                Effect::Send(_, _) | Effect::Broadcast(_) | Effect::Save(_, _) => {}
            }
        }
    }
}

fn cut(lines: &[&str]) -> Request {
    Request::Cut(lines.iter().map(|s| s.to_string()).collect())
}

fn settle(w: &mut World, until: Ms) {
    w.run_all(until);
    assert!(w.violations.is_empty(), "{:#?}", w.violations);
}

#[test]
fn a_skip_goes_down_runs_and_comes_back() {
    let mut w = World::new(1, Settings::DEFAULT);
    w.page(1000, cut(&["next"]));
    settle(&mut w, 1010);
    assert_eq!(w.core.phase_name(), "lowering");
    settle(&mut w, 20_000);
    assert_eq!(w.core.phase_name(), "open");
    assert_eq!(w.gain, DAC.to_units(80));
    assert_eq!(w.mpd.executed, vec![vec!["next".to_string()]]);
    assert_eq!(w.mpd.song, 2);
}

#[test]
fn three_skips_in_a_second_are_one_silence_and_run_in_order() {
    let mut w = World::new(2, Settings::DEFAULT);
    w.page(1000, cut(&["next"]));
    w.page(1100, cut(&["next"]));
    w.page(1300, cut(&["next"]));
    settle(&mut w, 20_000);
    assert_eq!(w.mpd.executed.len(), 3);
    assert_eq!(w.mpd.song, 4);
    assert_eq!(w.gain, DAC.to_units(80));
}

#[test]
fn a_pause_comes_back_to_the_level_at_once_and_a_resume_fades_in() {
    let mut w = World::new(3, Settings::DEFAULT);
    w.page(1000, cut(&["pause 1"]));
    settle(&mut w, 5_000);
    assert_eq!(w.mpd.state, PlayState::Pause);
    assert_eq!(w.core.phase_name(), "open");
    assert_eq!(w.gain, DAC.to_units(80));
    w.page(6_000, cut(&["pause 0"]));
    settle(&mut w, 6_001);
    // Paused, so down at once: nothing is sounding.
    assert_eq!(w.gain, DAC.lo);
    settle(&mut w, 20_000);
    assert_eq!(w.mpd.state, PlayState::Play);
    assert_eq!(w.gain, DAC.to_units(80));
}

#[test]
fn a_held_scrub_stays_silent_until_released() {
    let mut w = World::new(4, Settings::DEFAULT);
    w.page(1000, Request::Hold);
    for i in 0..10 {
        w.page(1000 + i * 220, cut(&[&format!("seekcur {}", 20 + i * 4)]));
    }
    settle(&mut w, 3_500);
    assert_eq!(w.gain, DAC.lo, "still held");
    w.page(3_500, cut(&["seekcur 60"]));
    w.page(3_501, Request::Release);
    settle(&mut w, 20_000);
    assert_eq!(w.gain, DAC.to_units(80));
    assert_eq!(w.mpd.executed.len(), 11);
}

#[test]
fn a_hold_that_is_never_released_lapses() {
    let mut w = World::new(5, Settings::DEFAULT);
    w.page(1000, Request::Hold);
    w.page(1000, cut(&["seekcur 30"]));
    settle(&mut w, 1000 + HOLD_PATIENCE - 10);
    assert_eq!(w.gain, DAC.lo);
    settle(&mut w, 30_000);
    assert_eq!(w.gain, DAC.to_units(80));
}

#[test]
fn a_page_going_away_releases_its_hold() {
    let mut w = World::new(6, Settings::DEFAULT);
    w.page(1000, Request::Hold);
    w.page(1000, cut(&["seekcur 30"]));
    w.at(2000, Pending::Core(Event::Closed(1)));
    settle(&mut w, 2_100);
    assert_ne!(w.core.phase_name(), "waiting");
    settle(&mut w, 30_000);
    assert_eq!(w.gain, DAC.to_units(80));
}

#[test]
fn a_cut_during_the_rise_turns_it_around_without_a_jump() {
    let mut w = World::new(7, Settings::DEFAULT);
    w.mpd.answer = (5, 5);
    w.mpd.start = (50, 50);
    w.page(1000, cut(&["next"]));
    // Down by about 1330, MPD answers and the sound starts by about
    // 1400, the rise runs 900 ms after that.
    w.page(1700, cut(&["next"]));
    settle(&mut w, 1701);
    assert_eq!(w.core.phase_name(), "lowering");
    settle(&mut w, 20_000);
    assert_eq!(w.mpd.song, 3);
}

#[test]
fn a_level_asked_for_in_the_silence_is_the_one_the_rise_goes_to() {
    let mut w = World::new(8, Settings::DEFAULT);
    w.mpd.answer = (400, 400);
    w.page(1000, cut(&["next"]));
    w.page(1500, Request::Level(40));
    settle(&mut w, 20_000);
    assert_eq!(w.gain, DAC.to_units(40));
}

/// A lone deck with a hand-written MPD: `answer` sees every job and may
/// answer it 5 ms later. Returns the last level written and every line
/// sent to a page.
fn drive(
    core: &mut Core,
    from: Ms,
    until: Ms,
    mut answer: impl FnMut(JobId, &Work, Ms) -> Option<Event>,
) -> (Option<i64>, Vec<String>) {
    let mut now = from;
    let mut last = None;
    let mut said = Vec::new();
    let mut later: Vec<(Ms, Event)> = Vec::new();
    while now < until {
        let wake = core.next_wake();
        let soonest = later.iter().map(|(t, _)| *t).min();
        let t = match (wake, soonest) {
            (Some(a), Some(b)) => a.min(b),
            (Some(a), None) => a,
            (None, Some(b)) => b,
            (None, None) => break,
        };
        now = t.max(now);
        let event = later
            .iter()
            .position(|(at, _)| *at == t)
            .map(|i| later.remove(i).1);
        for e in core.step(now, event) {
            match e {
                Effect::Gain(u) => last = Some(u),
                Effect::Send(_, l) | Effect::Broadcast(l) => said.push(l),
                Effect::Mpd(job, work) => {
                    if let Some(ev) = answer(job, &work, now) {
                        later.push((now + 5, ev));
                    }
                }
                Effect::Save(_, _) => {}
            }
        }
    }
    (last, said)
}

fn playing(elapsed: f64) -> Status {
    Status {
        state: PlayState::Play,
        songid: Some(1),
        elapsed: Some(elapsed),
        volume: Some(80),
        xfade: Some(6),
    }
}

fn started() -> Core {
    let mut core = Core::new(config(), Settings::DEFAULT, Some(80), DAC.to_units(80), 0);
    let _ = core.step(0, Some(Event::Link(true)));
    let _ = core.step(
        1,
        Some(Event::Report {
            status: playing(5.0),
            mixer: true,
        }),
    );
    core
}

#[test]
fn mpd_refusing_a_cut_still_brings_the_level_back() {
    let mut core = started();
    let _ = core.step(1000, Some(Event::Asked(1, cut(&["next"]))));
    let mut elapsed = 5.0;
    let (last, said) = drive(&mut core, 1000, 30_000, |job, work, _| match work {
        Work::Cut(_) => Some(Event::Done(job, Err("ACK [50@0] {next} nope".into()))),
        Work::Status => {
            elapsed += 0.03;
            Some(Event::Polled(job, Ok(playing(elapsed))))
        }
        Work::Crossfade(_) => Some(Event::Done(job, Ok(()))),
    });
    assert!(said.iter().any(|l| l.starts_with("err")));
    assert_eq!(last, Some(DAC.to_units(80)));
    assert_eq!(core.phase_name(), "open");
}

#[test]
fn mpd_that_never_answers_does_not_leave_the_room_silent() {
    let mut core = started();
    let _ = core.step(1000, Some(Event::Asked(1, cut(&["next"]))));
    let (last, said) = drive(
        &mut core,
        1000,
        1000 + 320 + MPD_PATIENCE + AUDIO_PATIENCE + 2_000,
        |_, _, _| None,
    );
    assert!(said.iter().any(|l| l.starts_with("err")));
    assert_eq!(last, Some(DAC.to_units(80)));
    assert_eq!(core.phase_name(), "open");
}

#[test]
fn the_link_going_down_mid_cut_brings_the_level_back_gently() {
    let mut core = started();
    let _ = core.step(1000, Some(Event::Asked(1, cut(&["next"]))));
    let mut now = 1000;
    while now < 1200 {
        now = core.next_wake().unwrap();
        let _ = core.step(now, None);
    }
    let mut prev = None;
    let _ = core.step(now, Some(Event::Link(false)));
    assert_eq!(core.phase_name(), "raising");
    while core.phase_name() != "open" {
        now = core.next_wake().unwrap();
        for e in core.step(now, None) {
            if let Effect::Gain(u) = e {
                if let Some(p) = prev {
                    assert!(u >= p, "the rise only rises");
                    assert!(u - p <= 20, "and never jumps");
                }
                prev = Some(u);
            }
        }
    }
}

#[test]
fn kissaten_settings_reach_every_page_and_set_the_crossfade() {
    let mut core = Core::new(config(), Settings::DEFAULT, Some(80), DAC.to_units(80), 0);
    let up = core.step(0, Some(Event::Link(true)));
    assert!(up.contains(&Effect::Mpd(1, Work::Crossfade(6))));
    let _ = core.step(5, Some(Event::Done(1, Ok(()))));
    let on = core.step(10, Some(Event::Asked(2, Request::Kissaten(true))));
    assert!(on.contains(&Effect::Broadcast("settings 1 2500 3 50".into())));
    assert!(on.contains(&Effect::Mpd(2, Work::Crossfade(3))));
    let _ = core.step(15, Some(Event::Done(2, Ok(()))));
    // Somebody sets MPD's crossfade by hand; the deck puts it back.
    let status = Status {
        state: PlayState::Play,
        songid: Some(1),
        elapsed: Some(5.0),
        volume: Some(80),
        xfade: Some(9),
    };
    let back = core.step(
        20,
        Some(Event::Report {
            status,
            mixer: false,
        }),
    );
    assert!(
        back.contains(&Effect::Mpd(3, Work::Crossfade(3))),
        "{back:?}"
    );
    let saved = core.step(2_000, None);
    assert!(saved.contains(&Effect::Save(
        Settings {
            kissaten: true,
            ..Settings::DEFAULT
        },
        80
    )));
}

#[test]
fn a_level_set_elsewhere_is_adopted_only_while_the_deck_is_still() {
    let mut core = Core::new(config(), Settings::DEFAULT, Some(80), DAC.to_units(80), 0);
    let _ = core.step(0, Some(Event::Link(true)));
    let mut status = Status {
        state: PlayState::Play,
        songid: Some(1),
        elapsed: Some(5.0),
        volume: Some(80),
        xfade: Some(6),
    };
    let _ = core.step(
        1,
        Some(Event::Report {
            status: status.clone(),
            mixer: true,
        }),
    );
    // An AirPlay sender moves the card to 30.
    status.volume = Some(30);
    let lvl = core.step(
        1000,
        Some(Event::Report {
            status: status.clone(),
            mixer: true,
        }),
    );
    assert!(
        lvl.contains(&Effect::Broadcast("level 30 30 0".into())),
        "{lvl:?}"
    );
    assert!(
        !lvl.iter().any(|e| matches!(e, Effect::Gain(_))),
        "an adopted level is not written back"
    );
    // While the deck moves, a report is its own echo and is ignored.
    let _ = core.step(2000, Some(Event::Asked(1, Request::Level(70))));
    status.volume = Some(35);
    let _ = core.step(
        2010,
        Some(Event::Report {
            status,
            mixer: true,
        }),
    );
    let mut now = 2010;
    let mut last = None;
    while core.next_wake().is_some() && now < 10_000 {
        now = core.next_wake().unwrap();
        for e in core.step(now, None) {
            if let Effect::Gain(u) = e {
                last = Some(u);
            }
        }
    }
    assert_eq!(last, Some(DAC.to_units(70)));
}

#[test]
fn a_deck_that_stopped_mid_cut_brings_the_level_back_when_it_starts() {
    let mut core = Core::new(config(), Settings::DEFAULT, Some(80), DAC.lo, 0);
    let _ = core.step(0, Some(Event::Link(true)));
    let status = Status {
        state: PlayState::Play,
        songid: Some(1),
        elapsed: Some(5.0),
        volume: Some(0),
        xfade: Some(6),
    };
    let first = core.step(
        1,
        Some(Event::Report {
            status,
            mixer: true,
        }),
    );
    assert_eq!(core.phase_name(), "raising");
    assert!(first
        .iter()
        .any(|e| matches!(e, Effect::Gain(u) if *u == DAC.to_units(80) - 96)));
}

#[test]
fn cuts_are_refused_while_mpd_is_away() {
    let mut core = Core::new(config(), Settings::DEFAULT, Some(80), DAC.to_units(80), 0);
    let out = core.step(10, Some(Event::Asked(4, cut(&["next"]))));
    assert!(out
        .iter()
        .any(|e| matches!(e, Effect::Send(4, l) if l.starts_with("err"))));
    assert_eq!(core.phase_name(), "open");
}

/// Random sessions: levels, cuts, scrubs and settings at random times
/// against an MPD with random delays, checked against S1 to S5.
#[test]
fn random_sessions_keep_every_rule() {
    for seed in 1..=400u64 {
        let mut w = World::new(seed, Settings::DEFAULT);
        let mut rng = Rng(seed.wrapping_mul(0xD6E8_FEB8_6659_FD93) | 1);
        let mut t = 500;
        let mut held = false;
        let mut target = 80;
        for _ in 0..40 {
            t += 1 + rng.below(1500);
            match rng.below(12) {
                0..=2 => w.page(t, cut(&["next"])),
                3 => w.page(t, cut(&["previous"])),
                4 => w.page(t, cut(&["pause 1"])),
                5 => w.page(t, cut(&["pause 0"])),
                6 => w.page(t, cut(&["clear", "add \"x.flac\"", "play"])),
                7 => {
                    target = 1 + rng.below(100) as u32;
                    w.page(t, Request::Level(target));
                }
                8 => {
                    held = !held;
                    w.page(
                        t,
                        if held {
                            Request::Hold
                        } else {
                            Request::Release
                        },
                    );
                }
                9 => w.page(t, cut(&[&format!("seekcur {}", rng.below(200))])),
                10 => w.page(t, Request::Kissaten(rng.below(2) == 1)),
                _ => w.page(t, Request::Fade(500 + 500 * rng.below(8) as u32)),
            }
        }
        if held {
            w.page(t + 1, Request::Release);
        }
        w.page(t + 2, cut(&["play"]));
        w.run_all(t + 60_000);
        assert!(w.violations.is_empty(), "seed {seed}: {:#?}", w.violations);
        assert_eq!(
            w.mpd.executed, w.asked_cuts,
            "seed {seed}: every cut once, in order"
        );
        assert_eq!(w.core.phase_name(), "open", "seed {seed}");
        assert_eq!(
            w.gain,
            DAC.to_units(target),
            "seed {seed}: rests at the level asked for"
        );
    }
}