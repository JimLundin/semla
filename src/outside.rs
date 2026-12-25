//! The real world: the terminal, files and the network.

use std::io::{ErrorKind, Read, Write};
use std::time::Duration;
use std::{fs, io};

use rostfri::world::{Request, World};

/// The most that is read of the body of a request.
const LARGEST_BODY: u64 = 10_000_000;

pub struct Outside {
    agent: ureq::Agent,
    /// The servers that have been started, with their ports.
    servers: Vec<(u16, tiny_http::Server)>,
    /// The requests that the program hasn't answered yet.
    waiting: Vec<(Request, tiny_http::Request)>,
}

impl Outside {
    pub fn new() -> Outside {
        let config = ureq::Agent::config_builder().timeout_global(Some(Duration::from_secs(30))).build();
        Outside { agent: config.into(), servers: Vec::new(), waiting: Vec::new() }
    }

    /// Only this computer can reach the server.
    fn server(&mut self, port: u16) -> Result<&tiny_http::Server, String> {
        let place = match self.servers.iter().position(|(known, _)| *known == port) {
            Some(place) => place,
            None => {
                let server = tiny_http::Server::http(("127.0.0.1", port))
                    .map_err(|error| format!("no server can start on port {port}: {error}"))?;
                self.servers.push((port, server));
                self.servers.len() - 1
            }
        };
        Ok(&self.servers[place].1)
    }
}

fn reason(error: io::Error) -> String {
    match error.kind() {
        ErrorKind::NotFound => "no such file".to_string(),
        ErrorKind::InvalidData => "this is not a text".to_string(),
        _ => error.to_string(),
    }
}

impl World for Outside {
    fn print(&mut self, text: &str) {
        // Whoever reads the output may have stopped, as `head` does. Then there is nothing left to do.
        if writeln!(io::stdout(), "{text}").is_err() {
            std::process::exit(1);
        }
    }

    fn read_line(&mut self) -> Result<String, String> {
        let mut line = String::new();
        match io::stdin().read_line(&mut line) {
            Ok(0) => Err("end".to_string()),
            Ok(_) => {
                let line = line.strip_suffix('\n').unwrap_or(&line);
                Ok(line.strip_suffix('\r').unwrap_or(line).to_string())
            }
            Err(error) => Err(reason(error)),
        }
    }

    fn read_file(&mut self, name: &str) -> Result<String, String> {
        fs::read_to_string(name).map_err(reason)
    }

    fn write_file(&mut self, name: &str, text: &str) -> Result<(), String> {
        fs::write(name, text).map_err(reason)
    }

    fn get(&mut self, address: &str) -> Result<String, String> {
        let answer = self.agent.get(address).call();
        answer.and_then(|mut answer| answer.body_mut().read_to_string()).map_err(|error| error.to_string())
    }

    fn next_request(&mut self, port: u16) -> Result<Option<Request>, String> {
        loop {
            let mut incoming = self.server(port)?.recv().map_err(|error| error.to_string())?;
            let mut body = Vec::new();
            if incoming.as_reader().take(LARGEST_BODY + 1).read_to_end(&mut body).is_err() {
                continue;
            }
            let refused = match String::from_utf8(body) {
                Ok(body) if body.len() as u64 <= LARGEST_BODY => {
                    let verb = incoming.method().to_string();
                    let request = Request { verb, path: incoming.url().to_string(), body };
                    self.waiting.push((request.clone(), incoming));
                    return Ok(Some(request));
                }
                Ok(_) => (413, "This is too long."),
                Err(_) => (400, "This is not a text."),
            };
            let answer = tiny_http::Response::from_string(refused.1).with_status_code(refused.0);
            // The other side may be gone, which is no concern of the program.
            let _ = incoming.respond(answer);
        }
    }

    fn answer(&mut self, request: &Request, status: u16, body: &str) {
        // A program only has the text of a request. Two that are the same get their answers in order.
        if let Some(place) = self.waiting.iter().position(|(known, _)| known == request) {
            let (_, incoming) = self.waiting.remove(place);
            let _ = incoming.respond(tiny_http::Response::from_string(body).with_status_code(status));
        }
    }
}
