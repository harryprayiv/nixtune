//! The deck's whole behaviour, as a state machine with no input or output
//! of its own. main.rs feeds it events and the clock and carries out the
//! effects it returns; nothing in here touches a socket, a file or a
//! child process, which is what lets the tests drive every path of it
//! with a pretend clock and a pretend MPD.
//!
//! THE RULE IT KEEPS: nothing that changes what is audible happens while
//! the room can hear it. A cut (a skip, a pause, a seek, a new queue) is
//! run only when the level is down, and the level comes back only once
//! MPD has answered the cut AND has been seen playing the new sound. MPD
//! drops what is in the output before it answers a skip or a seek
//! (Player::SeekDecoder cancels the outputs before CommandFinished), so
//! after the answer nothing of the old sound can still come out.
//!
//! THE PHASES of a cut:
//!
//!   Open      the level follows its target; nothing is pending
//!   Lowering  the level fades 48 dB down along the fade's curve, then
//!             mutes; cuts that arrive meanwhile wait
//!   Running   one cut is with MPD; the level is muted; later cuts wait
//!   Waiting   every cut is done; the level stays muted until MPD's
//!             elapsed time is seen advancing, or a held scrub ends
//!   Raising   the level fades back from 48 dB under its target
//!
//! A cut that arrives while Raising turns the fade around from where it
//! is. When MPD is not playing there is nothing to fade: the level is put
//! down at once, and after a cut that leaves MPD not playing it is put
//! back at once.
//!
//! EVERY WAIT HAS AN END. MPD gets MPD_PATIENCE to answer a cut, the
//! sound gets AUDIO_PATIENCE to start, a hold lapses HOLD_PATIENCE after
//! the last word from its page. The longest the room can be silent for a
//! cut is therefore the fade down, plus those, plus the fade up.

use crate::curve::{Curve, Fade, Spring};
use crate::proto::Request;
use crate::scale::Scale;
use std::collections::{BTreeMap, VecDeque};

pub type Ms = u64;
pub type ConnId = u64;
pub type JobId = u64;

/// How often the level is stepped while it moves.
pub const TICK: Ms = 10;
/// How often MPD is asked whether the new sound has started.
pub const POLL: Ms = 25;
/// How long MPD has to answer a cut.
pub const MPD_PATIENCE: Ms = 10_000;
/// How long the new sound has to start once MPD has answered.
pub const AUDIO_PATIENCE: Ms = 10_000;
/// How long a hold lasts after the last line from the page that holds it.
pub const HOLD_PATIENCE: Ms = 3_000;
/// The least time between two reports of the level to the pages.
pub const LEVEL_EVERY: Ms = 100;
/// How long the level must have been still before a change MPD reports
/// is taken as somebody else's (AirPlay, another MPD client) rather than
/// the echo of the deck's own last writes.
pub const SETTLE: Ms = 300;
/// How long after a change the settings are written to disk.
pub const SAVE_AFTER: Ms = 1_000;
/// The damper outside Kissaten mode: 95% of a move in about 1.35 s.
pub const DAMPER_PLAIN: Ms = 1_354;
/// The damper in Kissaten mode.
pub const DAMPER_KISSATEN: Ms = 2_800;
/// The longest step the spring takes, so a stalled process does not jump.
pub const MAX_DT: Ms = 50;

/// What the pages tune, the same for every page: the deck holds it, and
/// a page shows what the deck says.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Settings {
    pub kissaten: bool,
    pub fade_ms: u32,
    pub order: u8,
    pub pivot: u8,
}

impl Settings {
    pub const DEFAULT: Settings = Settings {
        kissaten: false,
        fade_ms: 2_500,
        order: 3,
        pivot: 50,
    };

    pub fn line(&self) -> String {
        format!(
            "settings {} {} {} {}",
            u8::from(self.kissaten),
            self.fade_ms,
            self.order,
            self.pivot
        )
    }
}

/// What the host was built with.
#[derive(Clone, Copy, Debug)]
pub struct Config {
    pub scale: Scale,
    /// The fades outside Kissaten mode (transitions.fadeOutMs, fadeInMs).
    pub fade_out: Ms,
    pub fade_in: Ms,
    /// MPD's crossfade outside Kissaten mode, or None to leave it alone.
    pub crossfade_off: Option<u32>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum PlayState {
    Play,
    Pause,
    Stop,
}

/// The part of MPD's `status` the deck reads.
#[derive(Clone, Debug, PartialEq)]
pub struct Status {
    pub state: PlayState,
    pub songid: Option<u64>,
    pub elapsed: Option<f64>,
    pub volume: Option<i32>,
    pub xfade: Option<u32>,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Event {
    Opened(ConnId),
    Closed(ConnId),
    Asked(ConnId, Request),
    Refused(ConnId, String),
    /// The idle connection to MPD came up or went down.
    Link(bool),
    /// MPD's status, read after it reported a change.
    Report {
        status: Status,
        mixer: bool,
    },
    /// A cut or a crossfade finished.
    Done(JobId, Result<(), String>),
    /// A status poll was answered.
    Polled(JobId, Result<Status, String>),
}

#[derive(Clone, Debug, PartialEq)]
pub enum Work {
    Cut(Vec<String>),
    Crossfade(u32),
    Status,
}

#[derive(Clone, Debug, PartialEq)]
pub enum Effect {
    /// Write the level, in units.
    Gain(i64),
    Mpd(JobId, Work),
    Send(ConnId, String),
    Broadcast(String),
    Save(Settings, u32),
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Motion {
    Rest,
    Spring { vel: f64 },
    Fade(Fade),
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Poll {
    Due(Ms),
    Out(JobId),
    Idle,
}

#[derive(Clone, Copy, Debug, PartialEq)]
enum Phase {
    Open,
    Lowering,
    Running {
        job: JobId,
        conn: ConnId,
        since: Ms,
    },
    Waiting {
        since: Ms,
        base: Option<(Option<u64>, f64)>,
        poll: Poll,
        flowing: bool,
    },
    Raising {
        start: f64,
    },
}

pub struct Core {
    cfg: Config,
    settings: Settings,
    /// Where the level should be when something is sounding, in units,
    /// and the percentage it was asked for as.
    target: f64,
    target_pct: u32,
    /// Where the level is, in units, and the last unit written.
    pos: f64,
    written: i64,
    motion: Motion,
    phase: Phase,
    /// Cuts waiting for the silence, in the order they were asked for.
    queue: VecDeque<(ConnId, Vec<String>)>,
    /// What MPD was last seen doing; None until it has been seen.
    playing: Option<bool>,
    link: bool,
    booted: bool,
    /// Pages holding the level down, with when each last said anything.
    holders: BTreeMap<ConnId, Ms>,
    next_job: JobId,
    xfade_job: Option<JobId>,
    xfade_seen: Option<u32>,
    last_tick: Ms,
    rest_since: Ms,
    level_sent: Option<(u32, u32, bool)>,
    level_at: Ms,
    level_due: Option<Ms>,
    save_due: Option<Ms>,
}

impl Core {
    /// A deck that has just started: the level the card is at now, and
    /// the target and settings it was left with, if any were stored.
    pub fn new(
        cfg: Config,
        settings: Settings,
        stored_target: Option<u32>,
        now_units: i64,
        now: Ms,
    ) -> Core {
        let units = now_units.clamp(cfg.scale.lo, cfg.scale.hi);
        let (target, target_pct) = match stored_target {
            Some(p) => (cfg.scale.to_units(p) as f64, p),
            None => (units as f64, cfg.scale.to_percent(units)),
        };
        Core {
            cfg,
            settings,
            target,
            target_pct,
            pos: units as f64,
            written: units,
            motion: Motion::Rest,
            phase: Phase::Open,
            queue: VecDeque::new(),
            playing: None,
            link: false,
            booted: false,
            holders: BTreeMap::new(),
            next_job: 1,
            xfade_job: None,
            xfade_seen: None,
            last_tick: now,
            rest_since: now,
            level_sent: None,
            level_at: 0,
            level_due: None,
            save_due: None,
        }
    }

    /// The phase, by name, for the journal and the tests.
    pub fn phase_name(&self) -> &'static str {
        match self.phase {
            Phase::Open => "open",
            Phase::Lowering => "lowering",
            Phase::Running { .. } => "running",
            Phase::Waiting { .. } => "waiting",
            Phase::Raising { .. } => "raising",
        }
    }

    /// When the deck next needs the clock, or None when it needs nothing
    /// until an event arrives.
    pub fn next_wake(&self) -> Option<Ms> {
        if self.motion != Motion::Rest {
            return Some(self.last_tick + TICK);
        }
        let mut at: Option<Ms> = None;
        let mut soon = |t: Ms| at = Some(at.map_or(t, |a| a.min(t)));
        match self.phase {
            Phase::Running { since, .. } => soon(since + MPD_PATIENCE),
            Phase::Waiting { since, poll, .. } => {
                soon(since + AUDIO_PATIENCE);
                if let Poll::Due(t) = poll {
                    soon(t);
                }
            }
            _ => {}
        }
        for last in self.holders.values() {
            soon(last + HOLD_PATIENCE);
        }
        if let Some(t) = self.save_due {
            soon(t);
        }
        if let Some(t) = self.level_due {
            soon(t);
        }
        at
    }

    /// Advance the clock to now and take one event, if there is one.
    pub fn step(&mut self, now: Ms, event: Option<Event>) -> Vec<Effect> {
        let mut out = Vec::new();
        self.advance(now, &mut out);
        if let Some(e) = event {
            self.take(e, now, &mut out);
        }
        self.housekeep(now, &mut out);
        out
    }

    // -----------------------------------------------------------------
    // The clock
    // -----------------------------------------------------------------

    fn advance(&mut self, now: Ms, out: &mut Vec<Effect>) {
        let dt = now.saturating_sub(self.last_tick).min(MAX_DT) as f64 / 1000.0;
        self.last_tick = now;
        match self.motion {
            Motion::Rest => {}
            Motion::Fade(f) => {
                self.pos = f.at(now);
                if f.done(now) {
                    self.pos = f.to;
                    self.motion = Motion::Rest;
                    self.rest_since = now;
                    self.fade_ended(now, out);
                }
            }
            Motion::Spring { vel } => {
                let floor = self.cfg.scale.floor();
                if self.target < self.pos && self.pos <= floor {
                    // Down, and already under the floor: nothing left to hear.
                    self.pos = self.target;
                    self.motion = Motion::Rest;
                    self.rest_since = now;
                } else {
                    let (pos, vel, arrived) = self.spring().step(self.pos, vel, self.target, dt);
                    self.pos = pos;
                    if arrived {
                        self.motion = Motion::Rest;
                        self.rest_since = now;
                    } else {
                        self.motion = Motion::Spring { vel };
                    }
                }
            }
        }
        self.write(out);
    }

    fn fade_ended(&mut self, now: Ms, out: &mut Vec<Effect>) {
        match self.phase {
            Phase::Lowering => {
                // 48 dB down is inaudible against what was playing; now mute.
                self.pos = self.cfg.scale.lo as f64;
                self.write(out);
                self.run_next(now, out);
            }
            Phase::Raising { .. } => self.phase = Phase::Open,
            _ => {}
        }
    }

    fn housekeep(&mut self, now: Ms, out: &mut Vec<Effect>) {
        // Holds lapse when their page has gone quiet.
        let before = self.holders.len();
        self.holders.retain(|_, last| *last + HOLD_PATIENCE > now);
        let lapsed = self.holders.len() != before;

        match self.phase {
            Phase::Running { conn, since, .. } if now >= since + MPD_PATIENCE => {
                out.push(Effect::Send(conn, "err MPD did not answer".into()));
                self.abandon_queue("err MPD did not answer", out);
                self.wait(now);
            }
            Phase::Waiting { since, .. } if now >= since + AUDIO_PATIENCE => {
                // The sound has not been seen starting. The room is not
                // left silent for longer than this.
                self.begin_raising(now, out);
            }
            Phase::Waiting {
                since,
                base,
                poll: Poll::Due(t),
                flowing,
            } if now >= t => {
                let job = self.job();
                self.phase = Phase::Waiting {
                    since,
                    base,
                    poll: Poll::Out(job),
                    flowing,
                };
                out.push(Effect::Mpd(job, Work::Status));
            }
            Phase::Waiting { flowing: true, .. } if lapsed && !self.held() => {
                self.begin_raising(now, out);
            }
            _ => {}
        }

        if self.save_due.is_some_and(|t| now >= t) {
            self.save_due = None;
            out.push(Effect::Save(self.settings, self.target_pct));
        }
        self.report_level(now, out);
    }

    // -----------------------------------------------------------------
    // Events
    // -----------------------------------------------------------------

    fn take(&mut self, event: Event, now: Ms, out: &mut Vec<Effect>) {
        match event {
            Event::Opened(conn) => {
                out.push(Effect::Send(conn, self.settings.line()));
                out.push(Effect::Send(conn, self.level_line()));
            }
            Event::Closed(conn) => {
                self.holders.remove(&conn);
                self.maybe_release(now, out);
            }
            Event::Refused(conn, why) => out.push(Effect::Send(conn, format!("err {why}"))),
            Event::Asked(conn, request) => {
                if let Some(last) = self.holders.get_mut(&conn) {
                    *last = now;
                }
                self.asked(conn, request, now, out);
            }
            Event::Link(up) => {
                self.link = up;
                if up {
                    self.xfade_seen = None;
                    self.enforce_crossfade(out);
                } else {
                    self.playing = None;
                    self.xfade_job = None;
                    if matches!(
                        self.phase,
                        Phase::Lowering | Phase::Running { .. } | Phase::Waiting { .. }
                    ) {
                        // MPD has gone away mid-cut. Whatever is queued
                        // cannot be run; the level comes back gently.
                        if let Phase::Running { conn, .. } = self.phase {
                            out.push(Effect::Send(conn, "err MPD went away".into()));
                        }
                        self.abandon_queue("err MPD went away", out);
                        self.begin_raising(now, out);
                    }
                }
            }
            Event::Report { status, mixer } => self.report(status, mixer, now, out),
            Event::Done(job, result) => self.done(job, result, now, out),
            Event::Polled(job, result) => self.polled(job, result, now, out),
        }
    }

    fn asked(&mut self, conn: ConnId, request: Request, now: Ms, out: &mut Vec<Effect>) {
        match request {
            Request::Level(pct) => self.set_target(pct, now),
            Request::Cut(lines) => self.cut(conn, lines, now, out),
            Request::Hold => {
                self.holders.insert(conn, now);
            }
            Request::Release => {
                self.holders.remove(&conn);
                self.maybe_release(now, out);
            }
            Request::Kissaten(on) => self.tune(
                Settings {
                    kissaten: on,
                    ..self.settings
                },
                now,
                out,
            ),
            Request::Fade(ms) => self.tune(
                Settings {
                    fade_ms: ms,
                    ..self.settings
                },
                now,
                out,
            ),
            Request::Curve(order, pivot) => self.tune(
                Settings {
                    order,
                    pivot,
                    ..self.settings
                },
                now,
                out,
            ),
        }
    }

    fn tune(&mut self, s: Settings, now: Ms, out: &mut Vec<Effect>) {
        if s == self.settings {
            return;
        }
        self.settings = s;
        self.save_due = Some(now + SAVE_AFTER);
        out.push(Effect::Broadcast(s.line()));
        self.enforce_crossfade(out);
    }

    fn report(&mut self, status: Status, mixer: bool, now: Ms, out: &mut Vec<Effect>) {
        let playing = status.state == PlayState::Play;
        self.playing = Some(playing);
        if let Some(x) = status.xfade {
            if self.xfade_job.is_none() {
                self.xfade_seen = Some(x);
                self.enforce_crossfade(out);
            }
        }
        if !self.booted {
            self.booted = true;
            self.boot(playing, now, out);
            return;
        }
        // A level somebody else set (AirPlay, a knob, another MPD
        // client) is adopted, but only while the deck is still: while it
        // moves, MPD is reporting the deck's own writes.
        if let Some(v) = status.volume.filter(|v| *v >= 0) {
            let quiet = self.phase == Phase::Open
                && self.motion == Motion::Rest
                && now >= self.rest_since + SETTLE;
            let ours = self.cfg.scale.to_percent(self.written);
            if mixer && quiet && (v as u32).abs_diff(ours) > 1 {
                let units = self.cfg.scale.to_units(v as u32);
                self.pos = units as f64;
                self.written = units;
                self.target = units as f64;
                self.target_pct = v as u32;
                self.save_due = Some(now + SAVE_AFTER);
            }
        }
    }

    /// The first status after a start. A deck that stopped half way
    /// through a cut left the card muted; it is brought back.
    fn boot(&mut self, playing: bool, now: Ms, out: &mut Vec<Effect>) {
        let lo = self.cfg.scale.lo as f64;
        if (self.pos - self.target).abs() < 0.5 {
            return;
        }
        if !playing {
            self.pos = self.target;
            self.write(out);
        } else if self.pos <= lo + 0.5 {
            self.begin_raising(now, out);
        } else {
            self.motion = Motion::Spring { vel: 0.0 };
        }
    }

    fn done(&mut self, job: JobId, result: Result<(), String>, now: Ms, out: &mut Vec<Effect>) {
        if self.xfade_job == Some(job) {
            self.xfade_job = None;
            return;
        }
        if let Phase::Running { job: j, conn, .. } = self.phase {
            if j != job {
                return;
            }
            if let Err(e) = result {
                out.push(Effect::Send(conn, format!("err {e}")));
            }
            if self.queue.is_empty() {
                self.wait(now);
            } else {
                self.run_next(now, out);
            }
        }
    }

    fn polled(
        &mut self,
        job: JobId,
        result: Result<Status, String>,
        now: Ms,
        out: &mut Vec<Effect>,
    ) {
        let Phase::Waiting {
            since,
            base,
            poll: Poll::Out(j),
            flowing,
        } = self.phase
        else {
            return;
        };
        if j != job {
            return;
        }
        let again = |base| Phase::Waiting {
            since,
            base,
            poll: Poll::Due(now + POLL),
            flowing,
        };
        let status = match result {
            Ok(s) => s,
            Err(_) => {
                self.phase = again(base);
                return;
            }
        };
        self.playing = Some(status.state == PlayState::Play);
        if status.state != PlayState::Play {
            // The cut left MPD not playing (a pause, a clear). Nothing is
            // sounding, so the level is put back at once.
            self.phase = Phase::Open;
            self.motion = Motion::Rest;
            self.pos = self.target;
            self.rest_since = now;
            self.write(out);
            return;
        }
        let here = (status.songid, status.elapsed.unwrap_or(0.0));
        match base {
            Some((song, at)) if song == here.0 && here.1 > at => {
                if self.held() {
                    self.phase = Phase::Waiting {
                        since,
                        base: Some(here),
                        poll: Poll::Idle,
                        flowing: true,
                    };
                } else {
                    self.begin_raising(now, out);
                }
            }
            _ => self.phase = again(Some(here)),
        }
    }

    // -----------------------------------------------------------------
    // Cuts
    // -----------------------------------------------------------------

    fn cut(&mut self, conn: ConnId, lines: Vec<String>, now: Ms, out: &mut Vec<Effect>) {
        if !self.link {
            out.push(Effect::Send(conn, "err MPD is not connected".into()));
            return;
        }
        self.queue.push_back((conn, lines));
        let lo = self.cfg.scale.lo as f64;
        match self.phase {
            Phase::Open => {
                if self.playing == Some(false) || self.pos <= lo + 0.5 {
                    // Nothing is sounding: down at once.
                    self.motion = Motion::Rest;
                    self.pos = lo;
                    self.write(out);
                    self.run_next(now, out);
                } else {
                    let quiet = (self.pos.round() - self.cfg.scale.span()).max(lo);
                    self.begin_lowering(now, quiet, self.fade_out_ms());
                }
            }
            Phase::Lowering | Phase::Running { .. } => {}
            Phase::Waiting { .. } => self.run_next(now, out),
            Phase::Raising { start } => {
                // Turned around from where it is, at the speed it would
                // have gone down from the top.
                let whole = self.target - start;
                let share = if whole > 0.0 {
                    ((self.pos - start) / whole).clamp(0.0, 1.0)
                } else {
                    0.0
                };
                let length = ((self.fade_out_ms() as f64 * share).round() as Ms).max(TICK);
                self.begin_lowering(now, start, length);
            }
        }
    }

    fn begin_lowering(&mut self, now: Ms, quiet: f64, length: Ms) {
        self.phase = Phase::Lowering;
        self.motion = Motion::Fade(Fade {
            from: self.pos,
            to: quiet,
            start: now,
            length,
            curve: self.curve(),
        });
    }

    /// Send the first waiting cut to MPD. The level is muted.
    fn run_next(&mut self, now: Ms, out: &mut Vec<Effect>) {
        match self.queue.pop_front() {
            Some((conn, lines)) => {
                let job = self.job();
                self.phase = Phase::Running {
                    job,
                    conn,
                    since: now,
                };
                out.push(Effect::Mpd(job, Work::Cut(lines)));
            }
            None => self.wait(now),
        }
    }

    fn wait(&mut self, now: Ms) {
        self.phase = Phase::Waiting {
            since: now,
            base: None,
            poll: Poll::Due(now),
            flowing: false,
        };
    }

    fn begin_raising(&mut self, now: Ms, out: &mut Vec<Effect>) {
        let lo = self.cfg.scale.lo as f64;
        if self.target <= lo + 0.5 {
            self.phase = Phase::Open;
            self.motion = Motion::Rest;
            self.pos = lo;
            self.rest_since = now;
            self.write(out);
            return;
        }
        let start = (self.target - self.cfg.scale.span())
            .max(lo)
            .max(self.pos.min(self.target));
        self.pos = start;
        self.phase = Phase::Raising { start };
        self.motion = Motion::Fade(Fade {
            from: start,
            to: self.target,
            start: now,
            length: self.fade_in_ms(),
            curve: self.curve(),
        });
        self.write(out);
    }

    fn maybe_release(&mut self, now: Ms, out: &mut Vec<Effect>) {
        if let Phase::Waiting { flowing: true, .. } = self.phase {
            if !self.held() {
                self.begin_raising(now, out);
            }
        }
    }

    fn held(&self) -> bool {
        !self.holders.is_empty()
    }

    fn abandon_queue(&mut self, why: &str, out: &mut Vec<Effect>) {
        for (conn, _) in self.queue.drain(..) {
            out.push(Effect::Send(conn, why.to_string()));
        }
    }

    // -----------------------------------------------------------------
    // The level asked for
    // -----------------------------------------------------------------

    fn set_target(&mut self, pct: u32, now: Ms) {
        let scale = self.cfg.scale;
        self.target_pct = pct;
        self.target = scale.to_units(pct) as f64;
        self.save_due = Some(now + SAVE_AFTER);
        match self.phase {
            Phase::Open | Phase::Raising { .. } => {
                self.phase = Phase::Open;
                self.follow(now);
            }
            // Down for a cut: the rise goes to the new target.
            _ => {}
        }
    }

    /// Start moving toward the target from wherever the level is.
    fn follow(&mut self, now: Ms) {
        let scale = self.cfg.scale;
        let lo = scale.lo as f64;
        let floor = scale.floor();
        let goal = self.target;
        if goal > self.pos && self.pos <= lo + 0.5 && self.playing != Some(false) {
            // Up from mute while something plays: a fade in, from 48 dB
            // under where it is going.
            let start = (goal - scale.span()).max(lo);
            self.pos = start;
            self.motion = Motion::Fade(Fade {
                from: start,
                to: goal,
                start: now,
                length: self.fade_in_ms(),
                curve: self.curve(),
            });
            return;
        }
        if goal > self.pos && self.pos < floor {
            // Up from under the floor: start at the floor, or at the goal
            // when that is under it too.
            self.pos = goal.min(floor);
            self.motion = Motion::Spring { vel: 0.0 };
            return;
        }
        let vel = match self.motion {
            Motion::Spring { vel } => vel,
            _ => 0.0,
        };
        self.motion = Motion::Spring { vel };
    }

    // -----------------------------------------------------------------
    // Small things
    // -----------------------------------------------------------------

    fn job(&mut self) -> JobId {
        let j = self.next_job;
        self.next_job += 1;
        j
    }

    fn write(&mut self, out: &mut Vec<Effect>) {
        let u = (self.pos.round() as i64).clamp(self.cfg.scale.lo, self.cfg.scale.hi);
        if u != self.written {
            self.written = u;
            out.push(Effect::Gain(u));
        }
    }

    fn spring(&self) -> Spring {
        let damper = if self.settings.kissaten {
            DAMPER_KISSATEN
        } else {
            DAMPER_PLAIN
        };
        Spring {
            w: Spring::stiffness(damper),
            up: self.cfg.scale.up_speed(),
            down: self.cfg.scale.down_speed(),
        }
    }

    fn curve(&self) -> Curve {
        if self.settings.kissaten {
            Curve::from_settings(self.settings.order, self.settings.pivot)
        } else {
            Curve::PLAIN
        }
    }

    fn fade_out_ms(&self) -> Ms {
        if self.settings.kissaten {
            Ms::from(self.settings.fade_ms)
        } else {
            self.cfg.fade_out
        }
    }

    fn fade_in_ms(&self) -> Ms {
        if self.settings.kissaten {
            Ms::from(self.settings.fade_ms)
        } else {
            self.cfg.fade_in
        }
    }

    /// MPD's crossfade, the overlap at the natural end of a track: the
    /// fade time in whole seconds in Kissaten mode, the host's setting
    /// otherwise. The deck sets it whenever MPD reports anything else, so
    /// it cannot drift whoever changes it.
    fn wanted_crossfade(&self) -> Option<u32> {
        if self.settings.kissaten {
            Some(((self.settings.fade_ms + 500) / 1000).max(1))
        } else {
            self.cfg.crossfade_off
        }
    }

    fn enforce_crossfade(&mut self, out: &mut Vec<Effect>) {
        let Some(want) = self.wanted_crossfade() else {
            return;
        };
        if self.link && self.xfade_job.is_none() && self.xfade_seen != Some(want) {
            let job = self.job();
            self.xfade_job = Some(job);
            self.xfade_seen = Some(want);
            out.push(Effect::Mpd(job, Work::Crossfade(want)));
        }
    }

    /// Whether a cut is under way: from the start of the fade down to the
    /// end of the fade back up.
    fn cutting(&self) -> bool {
        self.phase != Phase::Open
    }

    fn level_line(&self) -> String {
        format!(
            "level {} {} {}",
            self.target_pct,
            self.cfg.scale.to_percent(self.written),
            u8::from(self.cutting())
        )
    }

    /// Tell the pages where the level is going and where it is: at once
    /// when it last said so long enough ago, otherwise when it has been.
    fn report_level(&mut self, now: Ms, out: &mut Vec<Effect>) {
        let here = (
            self.target_pct,
            self.cfg.scale.to_percent(self.written),
            self.cutting(),
        );
        if self.level_sent == Some(here) {
            self.level_due = None;
            return;
        }
        if now >= self.level_at + LEVEL_EVERY {
            self.level_sent = Some(here);
            self.level_at = now;
            self.level_due = None;
            out.push(Effect::Broadcast(self.level_line()));
        } else {
            self.level_due = Some(self.level_at + LEVEL_EVERY);
        }
    }
}

#[cfg(test)]
mod tests;