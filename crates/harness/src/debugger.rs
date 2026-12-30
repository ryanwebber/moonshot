//! One yaAGC process, driven through its debugger on stdin and stdout.
//!
//! yaAGC reads stdin on a background thread that hands the main thread one line at a time, so
//! commands can be sent before earlier ones have answered. Each answer ends with the `(agc) `
//! prompt; [`Debugger::commands`] sends a batch in one write and splits the answers at the prompts.

use std::{
    io::{Read, Write},
    net::TcpListener,
    path::Path,
    process::{Child, ChildStdin, Command, Stdio},
    sync::{
        Mutex,
        mpsc::{self, Receiver, RecvTimeoutError},
    },
    time::{Duration, Instant},
};

use anyhow::{Context, bail};

const PROMPT: &str = "(agc) ";

/// yaAGC listens on its `--port` and the nine ports after it.
const PORTS_PER_YAAGC: u16 = 10;

pub struct Debugger {
    child: Child,
    /// `None` once `quit` has closed it.
    stdin: Option<ChildStdin>,
    output: Receiver<Vec<u8>>,
    pending: Vec<u8>,
    deadline: Instant,
    transcript: String,
}

impl Debugger {
    /// Starts yaAGC on `rope` with the harness patches' options: `--fast`, its own port block,
    /// and `--io-log` if given. Every command must answer before `wall_limit` has passed since
    /// the start; after that the process is killed. This only guards against a hung yaAGC: runs
    /// are limited in AGC time with `until-cycle`.
    pub fn start(yaagc: &Path, rope: &Path, io_log: Option<&Path>, wall_limit: Duration) -> anyhow::Result<Self> {
        let dir = rope.parent().expect("rope has a parent directory");
        let mut command = Command::new(yaagc);
        command
            .current_dir(dir)
            .arg("--fast")
            .arg("--quiet")
            .arg(format!("--port={}", allocate_ports()?));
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
        let mut stdout = child.stdout.take().expect("stdout is piped");
        let (chunks, output) = mpsc::channel();
        std::thread::spawn(move || {
            let mut buffer = [0; 4096];
            while let Ok(n @ 1..) = stdout.read(&mut buffer) {
                if chunks.send(buffer[..n].to_vec()).is_err() {
                    break;
                }
            }
        });

        let mut debugger = Self {
            child,
            stdin: Some(stdin),
            output,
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
        let stdin = self.stdin.as_mut().expect("only `quit` closes stdin");
        stdin.write_all(lines.as_bytes()).context("writing to yaAGC")?;
        stdin.flush()?;
        commands
            .iter()
            .map(|command| {
                let command = command.as_ref();
                self.transcript.push_str(command);
                self.transcript.push('\n');
                self.read_answer()
                    .with_context(|| format!("waiting for yaAGC to answer `{command}`"))
            })
            .collect()
    }

    fn read_answer(&mut self) -> anyhow::Result<String> {
        loop {
            if let Some(end) = self.pending.windows(PROMPT.len()).position(|w| w == PROMPT.as_bytes()) {
                let answer = String::from_utf8_lossy(&self.pending[..end]).into_owned();
                let rest = self.pending.split_off(end + PROMPT.len());
                self.transcript.push_str(&String::from_utf8_lossy(&self.pending));
                self.pending = rest;
                return Ok(answer);
            }
            match self
                .output
                .recv_timeout(self.deadline.saturating_duration_since(Instant::now()))
            {
                Ok(chunk) => self.pending.extend(chunk),
                Err(RecvTimeoutError::Disconnected) => {
                    self.flush_pending();
                    bail!("yaAGC exited. Transcript:\n{}", self.transcript);
                }
                Err(RecvTimeoutError::Timeout) => {
                    _ = self.child.kill();
                    self.flush_pending();
                    bail!("yaAGC stopped answering (wall-clock limit). Transcript:\n{}", self.transcript);
                }
            }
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
            match self
                .output
                .recv_timeout(self.deadline.saturating_duration_since(Instant::now()))
            {
                Ok(chunk) => self.pending.extend(chunk),
                // Stdout closes as yaAGC exits, so this wait is at most a moment.
                Err(RecvTimeoutError::Disconnected) => {
                    break loop {
                        match self.child.try_wait()? {
                            Some(_) => break true,
                            None if Instant::now() >= self.deadline => break false,
                            None => std::thread::sleep(Duration::from_millis(1)),
                        }
                    };
                }
                Err(RecvTimeoutError::Timeout) => break false,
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

impl Drop for Debugger {
    fn drop(&mut self) {
        if let Ok(None) = self.child.try_wait() {
            _ = self.child.kill();
            _ = self.child.wait();
        }
    }
}

/// Picks the first port of a block of ten that nothing else in this process has been given and
/// that can be bound right now, so parallel tests never share a yaAGC server.
pub fn allocate_ports() -> anyhow::Result<u16> {
    // Start each process in its own range, so two test binaries running at once rarely collide.
    static NEXT: Mutex<Option<u16>> = Mutex::new(None);
    let mut next = NEXT.lock().unwrap();
    let first = next.get_or_insert_with(|| 20000 + (std::process::id() % 2000) as u16 * PORTS_PER_YAAGC);
    for _ in 0..1000 {
        let base = *first;
        *first = if base >= 60000 { 20000 } else { base + PORTS_PER_YAAGC };
        // Only a port in use rules a block out. Where binding isn't allowed at all (a sandbox),
        // yaAGC can't bind either, so no test can reach another's server.
        let in_use = |port| TcpListener::bind(("0.0.0.0", port)).is_err_and(|e| e.kind() == std::io::ErrorKind::AddrInUse);
        if !(base..base + PORTS_PER_YAAGC).any(in_use) {
            return Ok(base);
        }
    }
    bail!("found no free block of {PORTS_PER_YAAGC} ports for yaAGC")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn port_blocks_are_distinct() {
        let a = allocate_ports().unwrap();
        let b = allocate_ports().unwrap();
        assert!(a.abs_diff(b) >= PORTS_PER_YAAGC, "{a} and {b} overlap");
    }
}
