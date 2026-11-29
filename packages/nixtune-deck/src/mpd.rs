//! The deck's two connections to MPD, each on its own thread.
//!
//! THE WORKER runs what the deck asks for, one job at a time, on a
//! connection nothing else uses. That is the difference that matters: a
//! page's own connection may have a large listing in front of a skip,
//! and MPD answers each connection in order; the deck's has nothing in
//! front of anything.
//!
//! THE WATCHER sits in `idle player mixer options` and reads `status`
//! after every change, so the deck knows whether MPD is playing, where
//! the level is when somebody else moves it, and what the crossfade is.

use crate::core::{Event, JobId, PlayState, Status, Work};
use std::io::{self, BufRead, BufReader, Write};
use std::net::{SocketAddr, TcpStream, ToSocketAddrs};
use std::sync::mpsc::{Receiver, Sender};
use std::thread;
use std::time::Duration;

/// How long the worker waits for an answer before giving the connection up.
const ANSWER_TIMEOUT: Duration = Duration::from_secs(9);
const CONNECT_TIMEOUT: Duration = Duration::from_secs(2);
const RETRY: Duration = Duration::from_millis(500);

pub struct Conn {
    reader: BufReader<TcpStream>,
    writer: TcpStream,
}

impl Conn {
    pub fn open(addr: &str, timeout: Option<Duration>) -> io::Result<Conn> {
        let target: SocketAddr = addr
            .to_socket_addrs()?
            .next()
            .ok_or_else(|| io::Error::new(io::ErrorKind::NotFound, "no address"))?;
        let stream = TcpStream::connect_timeout(&target, CONNECT_TIMEOUT)?;
        stream.set_nodelay(true)?;
        stream.set_read_timeout(timeout)?;
        stream.set_write_timeout(Some(CONNECT_TIMEOUT))?;
        let mut conn = Conn {
            reader: BufReader::new(stream.try_clone()?),
            writer: stream,
        };
        let greeting = conn.line()?;
        if !greeting.starts_with("OK MPD ") {
            return Err(io::Error::new(io::ErrorKind::InvalidData, greeting));
        }
        Ok(conn)
    }

    fn line(&mut self) -> io::Result<String> {
        let mut s = String::new();
        if self.reader.read_line(&mut s)? == 0 {
            return Err(io::Error::new(
                io::ErrorKind::UnexpectedEof,
                "MPD closed the connection",
            ));
        }
        Ok(s.trim_end_matches(['\r', '\n']).to_string())
    }

    /// Send text and read the reply up to its OK. An ACK is MPD refusing
    /// the command, which is an answer, not a broken connection.
    pub fn ask(&mut self, text: &str) -> io::Result<Result<Vec<String>, String>> {
        self.writer.write_all(text.as_bytes())?;
        let mut lines = Vec::new();
        loop {
            let l = self.line()?;
            if l == "OK" {
                return Ok(Ok(lines));
            }
            if l.starts_with("ACK ") {
                return Ok(Err(l));
            }
            lines.push(l);
        }
    }

    pub fn status(&mut self) -> io::Result<Result<Status, String>> {
        Ok(self.ask("status\n")?.map(|lines| parse_status(&lines)))
    }
}

/// The lines of a cut as one command list: MPD applies it in order as a
/// unit and answers once, with OK or the first ACK.
pub fn command_list(lines: &[String]) -> String {
    let mut text = String::from("command_list_begin\n");
    for l in lines {
        text.push_str(l);
        text.push('\n');
    }
    text.push_str("command_list_end\n");
    text
}

pub fn parse_status(lines: &[String]) -> Status {
    let mut s = Status {
        state: PlayState::Stop,
        songid: None,
        elapsed: None,
        volume: None,
        xfade: None,
    };
    for l in lines {
        let Some((key, value)) = l.split_once(": ") else {
            continue;
        };
        match key {
            "state" => {
                s.state = match value {
                    "play" => PlayState::Play,
                    "pause" => PlayState::Pause,
                    _ => PlayState::Stop,
                }
            }
            "songid" => s.songid = value.parse().ok(),
            "elapsed" => s.elapsed = value.parse().ok(),
            "volume" => s.volume = value.parse().ok(),
            "xfade" => s.xfade = value.parse().ok(),
            _ => {}
        }
    }
    s
}

/// The worker: one job at a time, answered on the deck's channel.
pub fn spawn_worker(addr: String, jobs: Receiver<(JobId, Work)>, deck: Sender<Event>) {
    thread::Builder::new()
        .name("mpd-worker".into())
        .spawn(move || {
            let mut conn: Option<Conn> = None;
            for (job, work) in jobs {
                let text = match &work {
                    Work::Cut(lines) => command_list(lines),
                    Work::Crossfade(n) => format!("crossfade {n}\n"),
                    Work::Status => "status\n".to_string(),
                };
                let answer = run(&addr, &mut conn, &text);
                let event = match work {
                    Work::Status => Event::Polled(job, answer.map(|lines| parse_status(&lines))),
                    _ => Event::Done(job, answer.map(|_| ())),
                };
                if deck.send(event).is_err() {
                    return;
                }
            }
        })
        .expect("the MPD worker thread starts");
}

/// One request, on the connection if there is one and a new one if not.
/// A connection that fails is dropped, and the request is tried once
/// more on a fresh one: MPD closes connections that sit idle past its
/// connection_timeout, and the deck's sits idle most of the time.
fn run(addr: &str, conn: &mut Option<Conn>, text: &str) -> Result<Vec<String>, String> {
    let mut last = String::new();
    for _ in 0..2 {
        if conn.is_none() {
            match Conn::open(addr, Some(ANSWER_TIMEOUT)) {
                Ok(c) => *conn = Some(c),
                Err(e) => {
                    last = format!("MPD is not reachable: {e}");
                    continue;
                }
            }
        }
        if let Some(c) = conn.as_mut() {
            match c.ask(text) {
                Ok(answer) => return answer,
                Err(e) => {
                    *conn = None;
                    last = format!("MPD connection failed: {e}");
                }
            }
        }
    }
    Err(last)
}

/// The watcher: reports MPD's status at the start and after every change
/// of the player, the mixer or the options, and says when the link comes
/// and goes.
pub fn spawn_watcher(addr: String, deck: Sender<Event>) {
    thread::Builder::new()
        .name("mpd-watcher".into())
        .spawn(move || loop {
            let ended = watch(&addr, &deck);
            if deck.send(Event::Link(false)).is_err() {
                return;
            }
            if let Err(e) = ended {
                eprintln!("nixtune-deck: MPD watcher: {e}");
            }
            thread::sleep(RETRY);
        })
        .expect("the MPD watcher thread starts");
}

fn watch(addr: &str, deck: &Sender<Event>) -> io::Result<()> {
    // No read timeout: an idle connection is exempt from MPD's own
    // connection_timeout and may legitimately wait for hours.
    let mut conn = Conn::open(addr, None)?;
    let first = conn.status()?.map_err(io::Error::other)?;
    let gone = || io::Error::other("the deck has stopped");
    deck.send(Event::Link(true)).map_err(|_| gone())?;
    deck.send(Event::Report {
        status: first,
        mixer: true,
    })
    .map_err(|_| gone())?;
    loop {
        let changed = conn
            .ask("idle player mixer options\n")?
            .map_err(io::Error::other)?;
        let mixer = changed.iter().any(|l| l == "changed: mixer");
        let status = conn.status()?.map_err(io::Error::other)?;
        deck.send(Event::Report { status, mixer })
            .map_err(|_| gone())?;
    }
}

/// The level, on a host with no control on its card: MPD's software
/// mixer, through `setvol` on a third connection. Only the newest level
/// is kept, so a slow MPD is given the latest position and never a
/// backlog of old ones.
pub struct SoftwareLevel {
    slot: std::sync::Arc<(std::sync::Mutex<Option<i64>>, std::sync::Condvar)>,
}

impl SoftwareLevel {
    pub fn spawn(addr: String) -> SoftwareLevel {
        let slot = std::sync::Arc::new((
            std::sync::Mutex::new(None::<i64>),
            std::sync::Condvar::new(),
        ));
        let theirs = slot.clone();
        thread::Builder::new()
            .name("mpd-setvol".into())
            .spawn(move || {
                let mut conn: Option<Conn> = None;
                loop {
                    let level = {
                        let (lock, ready) = &*theirs;
                        let mut held = lock.lock().unwrap_or_else(|p| p.into_inner());
                        while held.is_none() {
                            held = ready.wait(held).unwrap_or_else(|p| p.into_inner());
                        }
                        held.take().unwrap_or(0)
                    };
                    if let Err(e) = run(&addr, &mut conn, &format!("setvol {level}\n")) {
                        eprintln!("nixtune-deck: setvol {level}: {e}");
                    }
                }
            })
            .expect("the setvol thread starts");
        SoftwareLevel { slot }
    }

    pub fn set(&self, level: i64) {
        let (lock, ready) = &*self.slot;
        *lock.lock().unwrap_or_else(|p| p.into_inner()) = Some(level);
        ready.notify_one();
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn status_is_read() {
        let lines: Vec<String> = [
            "volume: 57",
            "repeat: 0",
            "xfade: 3",
            "state: play",
            "song: 4",
            "songid: 812",
            "elapsed: 12.345",
            "audio: 96000:24:2",
        ]
        .iter()
        .map(|s| s.to_string())
        .collect();
        assert_eq!(
            parse_status(&lines),
            Status {
                state: PlayState::Play,
                songid: Some(812),
                elapsed: Some(12.345),
                volume: Some(57),
                xfade: Some(3),
            }
        );
    }

    #[test]
    fn a_stopped_player_has_no_song() {
        let lines = vec!["volume: -1".to_string(), "state: stop".to_string()];
        let s = parse_status(&lines);
        assert_eq!(s.state, PlayState::Stop);
        assert_eq!(s.volume, Some(-1));
        assert_eq!(s.songid, None);
    }

    #[test]
    fn a_cut_is_one_command_list() {
        let lines = vec![
            "clear".to_string(),
            "add \"a.flac\"".to_string(),
            "play".to_string(),
        ];
        assert_eq!(
            command_list(&lines),
            "command_list_begin\nclear\nadd \"a.flac\"\nplay\ncommand_list_end\n"
        );
    }

    /// A pretend MPD on loopback: greets, answers each line, and closes
    /// the connection after `close_after` requests.
    fn fake_mpd(close_after: usize) -> String {
        let listener = std::net::TcpListener::bind("127.0.0.1:0").unwrap();
        let addr = listener.local_addr().unwrap().to_string();
        thread::spawn(move || {
            for stream in listener.incoming() {
                let mut stream = stream.unwrap();
                stream.write_all(b"OK MPD 0.24.0\n").unwrap();
                let mut reader = BufReader::new(stream.try_clone().unwrap());
                let mut served = 0;
                let mut in_list = false;
                let mut bad = false;
                loop {
                    let mut l = String::new();
                    if reader.read_line(&mut l).unwrap_or(0) == 0 {
                        break;
                    }
                    let l = l.trim_end();
                    if l == "command_list_begin" {
                        in_list = true;
                        continue;
                    }
                    if in_list && l != "command_list_end" {
                        bad |= l.starts_with("nope");
                        continue;
                    }
                    in_list = false;
                    let refused = std::mem::take(&mut bad) || l.starts_with("nope");
                    let reply = if l == "status" {
                        "state: play\nsongid: 3\nelapsed: 1.5\nOK\n".to_string()
                    } else if refused {
                        "ACK [5@0] {nope} unknown command\n".to_string()
                    } else {
                        "OK\n".to_string()
                    };
                    stream.write_all(reply.as_bytes()).unwrap();
                    served += 1;
                    if served == close_after {
                        break;
                    }
                }
            }
        });
        addr
    }

    #[test]
    fn the_worker_answers_and_survives_a_dropped_connection() {
        let addr = fake_mpd(1);
        let (jobs_tx, jobs_rx) = std::sync::mpsc::channel();
        let (deck_tx, deck_rx) = std::sync::mpsc::channel();
        spawn_worker(addr, jobs_rx, deck_tx);
        jobs_tx.send((1, Work::Cut(vec!["next".into()]))).unwrap();
        jobs_tx.send((2, Work::Status)).unwrap();
        jobs_tx.send((3, Work::Cut(vec!["nope".into()]))).unwrap();
        let wait = Duration::from_secs(5);
        assert_eq!(deck_rx.recv_timeout(wait).unwrap(), Event::Done(1, Ok(())));
        match deck_rx.recv_timeout(wait).unwrap() {
            Event::Polled(2, Ok(s)) => assert_eq!(s.songid, Some(3)),
            other => panic!("{other:?}"),
        }
        match deck_rx.recv_timeout(wait).unwrap() {
            Event::Done(3, Err(e)) => assert!(e.starts_with("ACK")),
            other => panic!("{other:?}"),
        }
    }
}