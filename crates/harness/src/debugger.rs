//! One yaAGC process, driven through its debugger on stdin and stdout.
//!
//! yaAGC reads stdin on a background thread that hands the main thread one line at a time, so
//! commands can be sent before earlier ones have answered. Each answer ends with the `(agc) `
//! prompt; [`Debugger::commands`] sends a batch in one write and splits the answers at the prompts.

use std::{
    io::{Read, Write},
    os::fd::AsRawFd,
    path::Path,
    process::{Child, ChildStdin, ChildStdout, Command, Stdio},
    time::{Duration, Instant},
};

use anyhow::{Context, bail};

pub(crate) const PROMPT: &str = "(agc) ";

/// The most a batch can send in one write that can't wait on yaAGC: well under the 16 KB a pipe
/// holds before it grows.
const SMALL_BATCH: usize = 4096;

pub struct Debugger {
    child: Child,
    /// `None` once `quit` has closed it.
    stdin: Option<ChildStdin>,
    stdout: ChildStdout,
    pending: Vec<u8>,
    deadline: Instant,
    transcript: String,
}

impl Debugger {
    /// Starts yaAGC on `rope` with the harness patches' options: `--fast`, no sockets (`--port=0`),
    /// and `--io-log` if given. Every command must answer before `wall_limit` has passed since
    /// the start; after that the process is killed. This only guards against a hung yaAGC: runs
    /// are limited in AGC time with `until-cycle`.
    pub fn start(yaagc: &Path, rope: &Path, io_log: Option<&Path>, wall_limit: Duration) -> anyhow::Result<Self> {
        let dir = rope.parent().expect("rope has a parent directory");
        let mut command = Command::new(yaagc);
        command.current_dir(dir).arg("--fast").arg("--quiet").arg("--port=0");
        if let Some(io_log) = io_log {
            command.arg(format!("--io-log={}", io_log.display()));
        }
        let mut child = command
            .arg(rope)
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn()
            .with_context(|| format!("starting {}", yaagc.display()))?;

        let stdin = child.stdin.take().expect("stdin is piped");
        let stdout = child.stdout.take().expect("stdout is piped");

        let mut debugger = Self {
            child,
            stdin: Some(stdin),
            stdout,
            pending: Vec::new(),
            deadline: Instant::now() + wall_limit,
            transcript: String::new(),
        };
        debugger.read_answer()?;
        Ok(debugger)
    }

    /// Sends one command and returns what yaAGC printed before its next prompt.
    pub fn command(&mut self, command: &str) -> anyhow::Result<String> {
        let mut answers = self.commands(&[command])?;
        Ok(answers.pop().expect("one answer a command"))
    }

    /// Sends commands in one write and returns each one's answer: what yaAGC printed before the
    /// prompt that ended it. yaAGC runs them in turn, as if each had waited for its prompt, but
    /// the harness and yaAGC wait for each other once, not once a command.
    pub fn commands<S: AsRef<str>>(&mut self, commands: &[S]) -> anyhow::Result<Vec<String>> {
        // One write: a line written in two pieces can arrive as two commands (docs/architecture.md 11.4).
        let mut lines = String::new();
        for command in commands {
            lines.push_str(command.as_ref());
            lines.push('\n');
        }
        let answers = |debugger: &mut Self| -> anyhow::Result<Vec<String>> {
            commands
                .iter()
                .map(|command| {
                    let command = command.as_ref();
                    debugger.transcript.push_str(command);
                    debugger.transcript.push('\n');
                    debugger
                        .read_answer()
                        .with_context(|| format!("waiting for yaAGC to answer `{command}`"))
                })
                .collect()
        };
        let mut stdin = self.stdin.take().expect("only `quit` closes stdin");
        // yaAGC has read every line of the last batch, so a small batch fits in the pipe and the
        // write can't wait. A large one (a pad load, a run's keys) is written beside the reads:
        // its answers could fill the other pipe before yaAGC reads its last line.
        let result = if lines.len() <= SMALL_BATCH {
            let written = stdin.write_all(lines.as_bytes()).and_then(|()| stdin.flush());
            written.context("writing to yaAGC").and_then(|()| answers(self))
        } else {
            std::thread::scope(|scope| {
                let writer = scope.spawn(|| stdin.write_all(lines.as_bytes()).and_then(|()| stdin.flush()));
                let answers = answers(self);
                // An answer that never came has killed yaAGC, so the write has ended too.
                let written = writer.join().expect("the writer doesn't panic");
                written.context("writing to yaAGC").and(answers)
            })
        };
        self.stdin = Some(stdin);
        result
    }

    fn read_answer(&mut self) -> anyhow::Result<String> {
        // Where the prompt can start in what hasn't been searched: an answer can be a run's whole
        // I/O log, in many chunks, and each is searched once.
        let mut from = 0;
        loop {
            let found = self.pending[from..]
                .windows(PROMPT.len())
                .position(|w| w == PROMPT.as_bytes());
            if let Some(end) = found.map(|at| from + at) {
                let answer = String::from_utf8_lossy(&self.pending[..end]).into_owned();
                let rest = self.pending.split_off(end + PROMPT.len());
                self.transcript.push_str(&String::from_utf8_lossy(&self.pending));
                self.pending = rest;
                return Ok(answer);
            }
            from = self.pending.len().saturating_sub(PROMPT.len() - 1);
            match self.read_some()? {
                Output::Some => {}
                Output::Closed => {
                    self.flush_pending();
                    bail!("yaAGC exited. Transcript:\n{}", self.transcript);
                }
                Output::Late => {
                    _ = self.child.kill();
                    self.flush_pending();
                    bail!("yaAGC stopped answering (wall-clock limit). Transcript:\n{}", self.transcript);
                }
            }
        }
    }

    /// Reads what yaAGC has printed into `pending`, waiting for it until the deadline. The read is
    /// on this thread, not a reader thread's: a world exchanges a batch every frame, tens of
    /// thousands a run, and each hop between threads is a wakeup the scheduler of a loaded Mac
    /// can take a long time over.
    fn read_some(&mut self) -> anyhow::Result<Output> {
        loop {
            let left = self.deadline.saturating_duration_since(Instant::now());
            if left.is_zero() {
                return Ok(Output::Late);
            }
            let mut poll = libc::pollfd {
                fd: self.stdout.as_raw_fd(),
                events: libc::POLLIN,
                revents: 0,
            };
            let timeout = libc::c_int::try_from(left.as_millis().max(1)).unwrap_or(libc::c_int::MAX);
            // SAFETY: one valid pollfd, which lives across the call.
            match unsafe { libc::poll(&raw mut poll, 1, timeout) } {
                0 => continue,
                1.. => break,
                _ => match std::io::Error::last_os_error() {
                    e if e.kind() == std::io::ErrorKind::Interrupted => continue,
                    e => return Err(e).context("waiting for yaAGC's output"),
                },
            }
        }
        let mut buffer = [0; 4096];
        match self.stdout.read(&mut buffer) {
            Ok(0) => Ok(Output::Closed),
            Ok(n) => {
                self.pending.extend_from_slice(&buffer[..n]);
                Ok(Output::Some)
            }
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => Ok(Output::Some),
            Err(_) => Ok(Output::Closed),
        }
    }

    fn flush_pending(&mut self) {
        self.transcript.push_str(&String::from_utf8_lossy(&self.pending));
        self.pending.clear();
    }

    /// Gives every command from now on `wall_limit` to answer, counted from now.
    pub fn restart_clock(&mut self, wall_limit: Duration) {
        self.deadline = Instant::now() + wall_limit;
    }

    /// Everything sent and received since the start or the last call.
    pub fn take_transcript(&mut self) -> String {
        std::mem::take(&mut self.transcript)
    }

    /// Everything sent and received so far.
    #[must_use]
    pub fn transcript(&self) -> &str {
        &self.transcript
    }

    /// Quits yaAGC and waits for it to exit, as long as the wall-clock limit allows.
    pub fn quit(mut self) -> anyhow::Result<String> {
        self.transcript.push_str("quit\n");
        let mut stdin = self.stdin.take().expect("only `quit` closes stdin");
        stdin.write_all(b"quit\n")?;
        // Closing stdin lets yaAGC's reader thread out of `fgets`. glibc's `exit` locks every
        // stream to flush it, so a reader blocked in `fgets(stdin)` would hang the exit for good.
        drop(stdin);
        let exited = loop {
            match self.read_some()? {
                Output::Some => {}
                // Stdout closes as yaAGC exits, so this wait is at most a moment.
                Output::Closed => {
                    break loop {
                        match self.child.try_wait()? {
                            Some(_) => break true,
                            None if Instant::now() >= self.deadline => break false,
                            None => std::thread::sleep(Duration::from_millis(1)),
                        }
                    };
                }
                Output::Late => break false,
            }
        };
        self.flush_pending();
        if !exited {
            _ = self.child.kill();
            bail!(
                "yaAGC did not exit after `quit` (wall-clock limit). Transcript:\n{}",
                self.transcript
            );
        }
        Ok(std::mem::take(&mut self.transcript))
    }
}

/// What [`Debugger::read_some`] found.
enum Output {
    /// Output, now in `pending`.
    Some,
    /// yaAGC closed its stdout: it exited.
    Closed,
    /// Nothing before the deadline.
    Late,
}

impl Drop for Debugger {
    fn drop(&mut self) {
        if let Ok(None) = self.child.try_wait() {
            _ = self.child.kill();
            _ = self.child.wait();
        }
    }
}
