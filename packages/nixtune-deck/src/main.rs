//! nixtune-deck: the one process on the player that moves the level and
//! changes what is audible.
//!
//! Pages connect to it (through websocat, as they did to the shell helper
//! it replaces) and say what they want: a level, a cut, a hold, Kissaten
//! mode's settings. The deck decides when each happens. core.rs is the
//! whole of that decision and says why; this file only wires it to the
//! sockets, the card and the clock.
//!
//!   nixtune-deck --listen 127.0.0.1:8601 --mpd 127.0.0.1:6600
//!                --state-dir /var/lib/nixtune-deck
//!                --fade-out-ms 320 --fade-in-ms 900 [--crossfade-off 6]
//!                ( --amixer PATH --card ID --control NAME | --software )

mod core;
mod curve;
mod mixer;
mod mpd;
mod proto;
mod scale;
mod store;

use crate::core::{Config, ConnId, Core, Effect, Event};
use crate::mixer::{Card, CardLevel, Level};
use crate::proto::Framer;
use crate::scale::Scale;
use crate::store::Store;
use std::collections::HashMap;
use std::io::{BufRead, BufReader, Read, Write};
use std::net::{Shutdown, TcpListener, TcpStream};
use std::path::PathBuf;
use std::process::ExitCode;
use std::sync::mpsc::{self, RecvTimeoutError, Sender, SyncSender, TrySendError};
use std::thread;
use std::time::{Duration, Instant};

/// The longest line a page may send.
const LINE_MOST: u64 = 64 * 1024;
/// Lines waiting to go to one page. A page that lets this many pile up
/// has stopped reading, and its connection is closed.
const OUTBOX: usize = 256;

enum Input {
    Deck(Event),
    Attach(ConnId, SyncSender<String>),
}

struct Args {
    listen: String,
    mpd: String,
    state_dir: PathBuf,
    fade_out: u64,
    fade_in: u64,
    crossfade_off: Option<u32>,
    output: Output,
}

enum Output {
    Card {
        amixer: PathBuf,
        card: String,
        control: String,
    },
    Software,
}

fn args() -> Result<Args, String> {
    let mut a: HashMap<String, String> = HashMap::new();
    let mut software = false;
    let mut it = std::env::args().skip(1);
    while let Some(k) = it.next() {
        match k.as_str() {
            "--software" => software = true,
            "--listen" | "--mpd" | "--state-dir" | "--fade-out-ms" | "--fade-in-ms"
            | "--crossfade-off" | "--amixer" | "--card" | "--control" => {
                let v = it.next().ok_or(format!("{k} needs a value"))?;
                a.insert(k.trim_start_matches("--").to_string(), v);
            }
            _ => return Err(format!("unknown argument {k}")),
        }
    }
    let need = |k: &str| a.get(k).cloned().ok_or(format!("--{k} is required"));
    let ms = |k: &str| -> Result<u64, String> {
        need(k)?
            .parse::<u64>()
            .ok()
            .filter(|n| (60..=12_000).contains(n))
            .ok_or(format!("--{k} takes 60 to 12000"))
    };
    let output = if software {
        Output::Software
    } else {
        Output::Card {
            amixer: PathBuf::from(need("amixer")?),
            card: need("card")?,
            control: need("control")?,
        }
    };
    Ok(Args {
        listen: need("listen")?,
        mpd: need("mpd")?,
        state_dir: PathBuf::from(need("state-dir")?),
        fade_out: ms("fade-out-ms")?,
        fade_in: ms("fade-in-ms")?,
        crossfade_off: match a.get("crossfade-off") {
            Some(v) => Some(
                v.parse()
                    .map_err(|_| "--crossfade-off takes a number of seconds")?,
            ),
            None => None,
        },
        output,
    })
}

fn main() -> ExitCode {
    let args = match args() {
        Ok(a) => a,
        Err(e) => {
            eprintln!("nixtune-deck: {e}");
            return ExitCode::from(2);
        }
    };
    let store = Store::new(&args.state_dir);
    let (settings, stored_target) = store.load();

    let (scale, now_units, mut level) = match &args.output {
        Output::Card {
            amixer,
            card,
            control,
        } => {
            let found = Card::find(amixer.clone(), card, control)
                .and_then(|c| c.calibrate().map(|cal| (c, cal)));
            match found {
                Ok((c, (scale, units))) => (scale, units, Level::Card(CardLevel::new(c, scale))),
                Err(e) => {
                    eprintln!("nixtune-deck: the card's level control: {e}");
                    return ExitCode::FAILURE;
                }
            }
        }
        Output::Software => {
            let units = software_level(&args.mpd)
                .or(stored_target.map(i64::from))
                .unwrap_or(50);
            (
                Scale::PERCENT,
                units,
                Level::Software(mpd::SoftwareLevel::spawn(args.mpd.clone())),
            )
        }
    };
    if scale.decibel() {
        eprintln!(
            "nixtune-deck: the level moves in the card's own steps, {} to {}, {} dB each",
            scale.lo,
            scale.hi,
            scale.step_cdb as f64 / 100.0
        );
    } else {
        eprintln!("nixtune-deck: the level moves in whole percent");
    }

    let listener = match TcpListener::bind(&args.listen) {
        Ok(l) => l,
        Err(e) => {
            eprintln!("nixtune-deck: cannot listen on {}: {e}", args.listen);
            return ExitCode::FAILURE;
        }
    };

    let config = Config {
        scale,
        fade_out: args.fade_out,
        fade_in: args.fade_in,
        crossfade_off: args.crossfade_off,
    };
    let clock = Instant::now();
    let ms = move || clock.elapsed().as_millis() as u64;
    let mut core = Core::new(config, settings, stored_target, now_units, ms());

    let (tx, rx) = mpsc::channel::<Input>();
    let (deck_tx, deck_rx) = mpsc::channel::<Event>();
    let (jobs_tx, jobs_rx) = mpsc::channel();
    mpd::spawn_worker(args.mpd.clone(), jobs_rx, deck_tx.clone());
    mpd::spawn_watcher(args.mpd.clone(), deck_tx);
    forward(deck_rx, tx.clone());
    accept(listener, tx);

    let mut writers: HashMap<ConnId, SyncSender<String>> = HashMap::new();
    loop {
        let now = ms();
        let input = match core.next_wake() {
            Some(t) if t > now => rx.recv_timeout(Duration::from_millis(t - now)),
            Some(_) => Err(RecvTimeoutError::Timeout),
            None => rx.recv().map_err(|_| RecvTimeoutError::Disconnected),
        };
        let event = match input {
            Ok(Input::Attach(id, w)) => {
                writers.insert(id, w);
                continue;
            }
            Ok(Input::Deck(e)) => Some(e),
            Err(RecvTimeoutError::Timeout) => None,
            Err(RecvTimeoutError::Disconnected) => return ExitCode::FAILURE,
        };
        if let Some(Event::Closed(id)) = &event {
            writers.remove(id);
        }
        let before = core.phase_name();
        let effects = core.step(ms(), event);
        // Every change of phase goes to the journal, so a transition can
        // be watched as it happens: journalctl -u nixtune-deck -f.
        if core.phase_name() != before {
            eprintln!("nixtune-deck: {before} -> {}", core.phase_name());
        }
        for effect in effects {
            match effect {
                Effect::Gain(u) => level.set(u),
                Effect::Mpd(job, work) => {
                    if let core::Work::Cut(lines) = &work {
                        eprintln!("nixtune-deck: cut {}", lines.join("; "));
                    }
                    if jobs_tx.send((job, work)).is_err() {
                        return ExitCode::FAILURE;
                    }
                }
                Effect::Send(id, line) => {
                    if line.starts_with("err") {
                        eprintln!("nixtune-deck: to page {id}: {line}");
                    }
                    deliver(&mut writers, id, line);
                }
                Effect::Broadcast(line) => {
                    let ids: Vec<ConnId> = writers.keys().copied().collect();
                    for id in ids {
                        deliver(&mut writers, id, line.clone());
                    }
                }
                Effect::Save(s, t) => {
                    if let Err(e) = store.save(s, t) {
                        eprintln!("nixtune-deck: cannot keep the settings: {e}");
                    }
                }
            }
        }
    }
}

/// The level MPD reports, for a host whose level is MPD's software mixer.
/// MPD may still be starting; it is given ten seconds.
fn software_level(addr: &str) -> Option<i64> {
    for _ in 0..20 {
        if let Ok(mut c) = mpd::Conn::open(addr, Some(Duration::from_secs(2))) {
            if let Ok(Ok(s)) = c.status() {
                return s.volume.filter(|v| *v >= 0).map(i64::from);
            }
        }
        thread::sleep(Duration::from_millis(500));
    }
    None
}

fn deliver(writers: &mut HashMap<ConnId, SyncSender<String>>, id: ConnId, line: String) {
    if let Some(w) = writers.get(&id) {
        match w.try_send(line) {
            Ok(()) => {}
            // Dropping the sender ends the page's writer, which closes the
            // connection; its reader then reports it closed.
            Err(TrySendError::Full(_)) | Err(TrySendError::Disconnected(_)) => {
                writers.remove(&id);
            }
        }
    }
}

fn forward(from: mpsc::Receiver<Event>, to: Sender<Input>) {
    thread::Builder::new()
        .name("mpd-events".into())
        .spawn(move || {
            for e in from {
                if to.send(Input::Deck(e)).is_err() {
                    return;
                }
            }
        })
        .expect("the event thread starts");
}

fn accept(listener: TcpListener, to: Sender<Input>) {
    thread::Builder::new()
        .name("pages".into())
        .spawn(move || {
            let mut next: ConnId = 1;
            for stream in listener.incoming() {
                let Ok(stream) = stream else { continue };
                let id = next;
                next += 1;
                if page(stream, id, to.clone()).is_err() {
                    eprintln!("nixtune-deck: a page could not be served");
                }
            }
        })
        .expect("the listening thread starts");
}

/// One page: a thread that writes what the deck says to it, and one that
/// reads what it asks.
fn page(stream: TcpStream, id: ConnId, to: Sender<Input>) -> std::io::Result<()> {
    stream.set_nodelay(true)?;
    let reading = stream.try_clone()?;
    let mut writing = stream;
    let (out_tx, out_rx) = mpsc::sync_channel::<String>(OUTBOX);
    if to.send(Input::Attach(id, out_tx)).is_err()
        || to.send(Input::Deck(Event::Opened(id))).is_err()
    {
        return Ok(());
    }
    thread::spawn(move || {
        for line in out_rx {
            if writing
                .write_all(line.as_bytes())
                .and_then(|_| writing.write_all(b"\n"))
                .is_err()
            {
                break;
            }
        }
        let _ = writing.shutdown(Shutdown::Both);
    });
    thread::spawn(move || {
        let mut reader = BufReader::new(reading);
        let mut framer = Framer::default();
        loop {
            let mut line = String::new();
            match reader.by_ref().take(LINE_MOST).read_line(&mut line) {
                Ok(0) => break,
                Ok(_) if !line.ends_with('\n') && line.len() as u64 >= LINE_MOST => break,
                Ok(_) => {}
                Err(_) => break,
            }
            let event = match framer.line(&line) {
                None => continue,
                Some(Ok(request)) => Event::Asked(id, request),
                Some(Err(why)) => Event::Refused(id, why),
            };
            if to.send(Input::Deck(event)).is_err() {
                return;
            }
        }
        let _ = to.send(Input::Deck(Event::Closed(id)));
    });
    Ok(())
}