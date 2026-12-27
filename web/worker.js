// Runs Rostfri beside the page, so that a program that never ends can't stop the page. The name of the worker says
// which build it uses: `native` or `cps`.

// How many calls can wait for each other before a program is stopped. See `wait` in web.ml.
const mostCalls = { native: 30000, cps: 200000 };

let waiting = [];
let rostfri = null;

const act = ({ id, what, given }) => postMessage({ id, what: "answer", text: rostfri[what](...given) ?? null });

// What a program prints goes to the page in groups, since a message for each line would be slow.
let printed = [];
let sent = 0;

function send() {
  if (printed.length > 0) postMessage({ what: "print", text: printed.join("\n") + "\n" });
  printed = [];
  sent = performance.now();
}

function tell(what, text) {
  if (what === "print") {
    printed.push(text);
    if (performance.now() - sent > 50) send();
  } else {
    send();
    postMessage({ what, text });
  }
}

// web.ml calls this when it is there.
self.started = (functions) => {
  rostfri = functions;
  rostfri.listen(mostCalls[self.name], tell);
  postMessage({ what: "ready", text: self.name });
  waiting.forEach(act);
  waiting = [];
};

self.onmessage = ({ data }) => (rostfri ? act(data) : waiting.push(data));
self.onunhandledrejection = ({ reason }) => postMessage({ what: "broken", text: String(reason) });

importScripts(`${self.name}.js`);
