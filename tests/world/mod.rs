//! A made-up world, the same one that the trial runs used.

use std::collections::HashMap;
use std::collections::VecDeque;

use rostfri::world::{Request, World};

const FILES: [(&str, &str); 13] = [
    (
        "bread.md",
        "# Bread & butter\n## Dough\n- flour\n- *water* and `yeast`\nBake it, see [the soup](soup) or [web](http://x.se)\n\nA **bold** [broken",
    ),
    ("soup.md", "# Soup\nEat with [bread](bread)\n- salt"),
    ("cake.md", "Cake\nno title"),
    ("shopping.md", "# Shopping\n- [milk](milk)\n- <eggs>"),
    ("ann.txt", "2 tea\n1 large coffee\n"),
    ("bo.txt", "3 coffee"),
    ("cia.txt", "two tea"),
    ("january.txt", "3 jan,food,12,EUR\n4 jan,travel,100,SEK\n\n9 jan,food,7,USD"),
    ("february.txt", "1 feb,food,12"),
    ("march.txt", "1 mar,food,x,EUR"),
    ("april.txt", "1 apr,food,5,XXX"),
    ("empty.txt", ""),
    ("numbers.txt", "1\n2\n3"),
];

const LINES: [&str; 17] = [
    "look",
    "take key",
    "go up",
    "take lamp",
    "bag",
    "go east",
    "unlock",
    "go west",
    "go north",
    "look",
    "take key",
    "fly",
    "",
    "go south",
    "go east",
    "unlock",
    "look",
];

const REQUESTS: [(&str, &str, &str); 15] = [
    ("GET", "/notes", ""),
    ("POST", "/notes", "milk"),
    ("POST", "/notes", "eggs"),
    ("POST", "/notes", ""),
    ("GET", "/notes", ""),
    ("GET", "/notes/1", ""),
    ("PUT", "/notes/2", "ham"),
    ("PUT", "/notes/2", ""),
    ("DELETE", "/notes/1", ""),
    ("GET", "/notes/1", ""),
    ("GET", "/notes/abc", ""),
    ("PATCH", "/notes/2", ""),
    ("DELETE", "/notes", ""),
    ("GET", "/x", ""),
    ("GET", "/notes", ""),
];

const PAGES: [(&str, &str); 5] =
    [("rates/EUR", "11"), ("rates/SEK", "1"), ("rates/USD", "10"), ("a.com", "page a"), ("rates/XXX", "?")];

pub struct MadeUp {
    pub output: String,
    files: HashMap<String, String>,
    lines: VecDeque<&'static str>,
    requests: VecDeque<(&'static str, &'static str, &'static str)>,
}

impl MadeUp {
    pub fn new() -> MadeUp {
        MadeUp {
            output: String::new(),
            files: FILES.iter().map(|(name, text)| (name.to_string(), text.to_string())).collect(),
            lines: LINES.into(),
            requests: REQUESTS.into(),
        }
    }
}

impl World for MadeUp {
    fn print(&mut self, text: &str) {
        self.output.push_str(text);
        self.output.push('\n');
    }

    fn read_line(&mut self) -> Result<String, String> {
        self.lines.pop_front().map(str::to_string).ok_or("end".to_string())
    }

    fn read_file(&mut self, name: &str) -> Result<String, String> {
        self.files.get(name).cloned().ok_or("no such file".to_string())
    }

    fn write_file(&mut self, name: &str, text: &str) -> Result<(), String> {
        self.files.insert(name.to_string(), text.to_string());
        self.print(&format!("<{name}: {text}>"));
        Ok(())
    }

    fn get(&mut self, address: &str) -> Result<String, String> {
        let page = PAGES.iter().find(|(known, _)| *known == address);
        page.map(|(_, text)| text.to_string()).ok_or("no answer".to_string())
    }

    fn next_request(&mut self, _port: u16) -> Result<Option<Request>, String> {
        let next = self.requests.pop_front();
        Ok(next.map(|(verb, path, body)| Request { verb: verb.into(), path: path.into(), body: body.into() }))
    }

    fn answer(&mut self, request: &Request, status: u16, body: &str) {
        self.print(&format!("{} {} {status} {body}", request.verb, request.path));
    }
}
