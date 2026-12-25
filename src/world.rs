//! Everything outside a program. Tests use a made-up one.

/// A request that has reached a server.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Request {
    pub verb: String,
    pub path: String,
    pub body: String,
}

/// What a program can reach with `!`. An `Err` holds the reason that the program gets.
pub trait World {
    fn print(&mut self, text: &str);
    fn read_line(&mut self) -> Result<String, String>;
    fn read_file(&mut self, name: &str) -> Result<String, String>;
    fn write_file(&mut self, name: &str, text: &str) -> Result<(), String>;
    fn get(&mut self, address: &str) -> Result<String, String>;
    /// Waits for the next request. Nothing means that the program ends here, and an `Err` that the
    /// server can't work at all, which a program can't do anything about.
    fn next_request(&mut self, port: u16) -> Result<Option<Request>, String>;
    fn answer(&mut self, request: &Request, status: u16, body: &str);
}
