"use strict";
{
const $ = (id) => document.getElementById(id);

// --- the examples. A text of null comes from examples.json, and the first file is the one that runs.

const examples = {
  kiosk: { title: "Kiosk", about: "What is on the shelf, what it costs, and what was ordered.", files: { "kiosk.semla": null } },
  words: { title: "Counting words", about: "`group` puts equal words together, and `change` counts them.", files: { "words.semla": null } },
  channels: { title: "Values, failures and effects", about: "One computation with arms for a value, a failure with `?` and an effect with `!`.", files: { "channels.semla": null } },
  cafe: {
    title: "Café",
    about: "Reads orders from the three text files. Change them, and run it again.",
    files: { "cafe.semla": null, "priced.semla": null, "ann.txt": "2 tea\n1 large coffee", "bo.txt": "3 coffee", "cia.txt": "two tea" },
  },
  calc: { title: "Calculator", about: "Turns text into tokens, then works out the value.", files: { "calc.semla": null } },
  adventure: {
    title: "Adventure",
    about: "Asks what you do, line by line. Try: look, go north, take key, go south, go east, unlock.",
    files: { "adventure.semla": null },
  },
  crosses: { title: "Noughts and crosses", about: "Finds the best move with a solver that works for any game.", files: { "crosses.semla": null, "solve.semla": null } },
  mixed: { title: "Labels and open keys", about: "`Cafe` has a name, and next to it a count for each thing it sells.", files: { "mixed.semla": null } },
  kingdom: { title: "Kingdom", about: "A turn of a game. Players have cities, and cities have stores and work.", files: { "kingdom.semla": null } },
  own: {
    title: "Your own",
    about: "An empty start. It stays in this browser.",
    files: { "main.semla": 'from terminal import Print!\n\nexport main = () -> [\n    Print!("Hello!")\n]\n' },
  },
};

const isCode = (name) => name.endsWith(".semla");

// --- what is kept: every program that was changed, in this browser and when the page gets a new version

const place = "semla-playground";
let state = { example: "kiosk", open: "kiosk.semla", files: {} };
let texts = {};

const fresh = (example) => Object.fromEntries(Object.entries(examples[example].files).map(([name, text]) => [name, text ?? texts[name]]));
const files = () => (state.files[state.example] ??= fresh(state.example));
const mainFile = () => Object.keys(files()).find(isCode);

// An example that nobody changed is left out, so that it follows the language.
function changes() {
  const isChanged = ([example, files]) => JSON.stringify(files) !== JSON.stringify(fresh(example));
  return { ...state, files: Object.fromEntries(Object.entries(state.files).filter(isChanged)) };
}

function keep() {
  try {
    localStorage.setItem(place, JSON.stringify(changes()));
  } catch {}
}

function bring(given) {
  let kept = given;
  try {
    kept ??= JSON.parse(localStorage.getItem(place));
  } catch {}
  if (kept && examples[kept.example] && kept.files) state = kept;
  if (!(state.open in files())) state.open = mainFile();
}

// --- colored text. Semla sends it as for a terminal.

const kinds = { 31: "text", 32: "comment-or-number", 33: "function", 35: "keyword", 36: "type", 2: "shown", "1;31": "wrong" };

// The text by itself, and which pieces have a color.
function pieces(sent) {
  let text = "";
  const colored = [];
  let kind;
  for (const [, code, part] of ("\x1b[0m" + sent).matchAll(/\x1b\[([\d;]*)m([^\x1b]*)/g)) {
    kind = kinds[code];
    if (part && kind) colored.push({ start: text.length, stop: text.length + part.length, kind });
    text += part;
  }
  return { text, colored };
}

function paint(element, { text, colored }) {
  const all = [];
  let at = 0;
  for (const { start, stop, kind } of colored) {
    const span = document.createElement("span");
    span.className = kind;
    span.textContent = text.slice(start, stop);
    all.push(text.slice(at, start), span);
    at = stop;
  }
  element.replaceChildren(...all, text.slice(at));
}

function painted(sent) {
  const pre = document.createElement("pre");
  paint(pre, pieces(sent));
  return pre;
}

// --- the builds of Semla, each in a worker

// A type for a stack that can be put aside, which only a browser with native effects knows.
const hasNative = WebAssembly.validate(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0, 1, 6, 2, 96, 0, 0, 93, 0]));
let build = hasNative ? "native" : "cps";

function start(hear) {
  const worker = new Worker("worker.js", { name: build });
  worker.onmessage = ({ data }) => hear(data, worker);
  worker.onerror = ({ message }) => hear({ what: "broken", text: message || "the worker can't start" }, worker);
  return worker;
}

const given = () => Object.entries(files()).flat();

function broken(text) {
  if (build === "native") use("cps");
  else setStatus(`Semla can't run in this browser. It needs Chrome 119, Firefox 122 or Safari 18.2, or later. (${text})`, true);
}

function use(name) {
  build = name;
  $("build").value = name;
  $("engine").textContent = name === "native" ? "Runs in wasm, with native effects" : "Runs in wasm, with the fallback for effects";
  $("pick").hidden = !hasNative;
  $("how").hidden = hasNative;
  startRunner();
  startChecker();
  check();
}

// --- running

let runner, isRunning, began;
let waitedFrom, waited; // the time that a program waits for a line isn't its own

function setStatus(text, isWrong = false) {
  $("status").textContent = text;
  $("status").className = isWrong ? "wrong" : "";
}

function startRunner() {
  runner?.terminate();
  runner = start(heard);
  setRunning(false);
}

function setRunning(is) {
  isRunning = is;
  $("run").textContent = is ? "Stop" : "Run";
  $("ask").hidden = true;
}

function add(...nodes) {
  const box = $("output");
  const isAtEnd = box.scrollHeight - box.scrollTop - box.clientHeight < 60;
  $("printed").append(...nodes);
  if (isAtEnd) box.scrollTop = box.scrollHeight;
}

function said(text, kind) {
  const span = document.createElement("span");
  span.className = kind;
  span.textContent = text;
  return span;
}

function heard({ what, text }) {
  if (what === "ready") {
    if (!isRunning && $("status").textContent.startsWith("Loading")) setStatus("Ready.");
  } else if (what === "broken") broken(text);
  else if (what === "print") add(text);
  else if (what === "wrong") {
    const pre = document.createElement("span");
    paint(pre, pieces(text));
    add(pre);
  } else if (what === "write") {
    const at = text.indexOf("\n");
    const name = text.slice(0, at);
    files()[name] = text.slice(at + 1);
    keep();
    if (name === state.open) showFile();
    showFiles();
    add(said(`wrote ${name}\n`, "shown"));
  } else if (what === "line") {
    waitedFrom = performance.now();
    $("ask").hidden = false;
    $("line").value = "";
    $("line").focus({ preventScroll: true });
    $("ask").scrollIntoView({ block: "nearest" });
  } else if (what === "end") {
    const time = Math.round(performance.now() - began - waited);
    setRunning(false);
    setStatus(text === "good" ? `Done in ${time} ms.` : `Stopped after ${time} ms.`, text !== "good");
  }
}

function run() {
  if (isRunning) {
    startRunner();
    setStatus("You stopped the program.");
    return;
  }
  $("printed").replaceChildren();
  view("output");
  setRunning(true);
  setStatus("Running");
  began = performance.now();
  waited = 0;
  runner.postMessage({ what: "run", given: [given(), mainFile()] });
  if (matchMedia("(max-width: 720px)").matches) $("result").scrollIntoView();
}

function answer(line) {
  $("ask").hidden = true;
  waited += performance.now() - waitedFrom;
  add(said(line === null ? "no more lines\n" : `${line}\n`, "shown"));
  runner.postMessage({ what: "line", given: [line] });
}

// --- colors, mistakes and types, while someone writes

let checker, asked, isStale, guard;
let id = 0;
const found = { mistakes: [], types: null };
const answers = new Map();

function startChecker() {
  checker?.terminate();
  answers.clear();
  asked = isStale = false;
  checker = start(({ what, text, id }) => {
    if (what === "broken") broken(text);
    else if (what === "mistake") found.mistakes.push(text);
    else if (what === "types") found.types = text;
    else if (what === "answer") {
      answers.get(id)?.(text);
      answers.delete(id);
    }
  });
}

const ask = (what, ...given) =>
  new Promise((done) => {
    answers.set(++id, done);
    checker.postMessage({ id, what, given });
  });

// One at a time, and then once more if something has changed.
async function check() {
  if (asked) {
    isStale = true;
    return;
  }
  asked = true;
  isStale = false;
  clearTimeout(guard);
  const mine = checker;
  guard = setTimeout(() => mine === checker && asked && (startChecker(), setStatus("Checking takes too long.", true)), 20000);
  const { open } = state;
  const text = files()[open];
  const colors = isCode(open) ? await ask("color", text) : text;
  if (state.open === open && files()[open] === text) showCode(pieces(colors));
  found.mistakes = [];
  found.types = null;
  const looked = isCode(open) ? open : mainFile();
  await ask("check", given(), looked);
  asked = false;
  clearTimeout(guard);
  if (isStale) check();
  else showFound(looked);
}

let mistakes = [];

function showFound(looked) {
  mistakes = found.mistakes.map((sent) => {
    const [, line, column, file, shown] = /^(\d+):(\d+):([^\n]*)\n([^]*)$/.exec(sent);
    return { line: +line, column: +column, file, shown };
  });
  $("tab-mistakes").textContent = mistakes.length ? `Mistakes (${mistakes.length})` : "Mistakes";
  $("tab-mistakes").classList.toggle("bad", mistakes.length > 0);
  $("mistakes").replaceChildren(
    ...mistakes.map(({ line, column, file, shown }) => {
      const article = document.createElement("article");
      article.append(painted(shown));
      if (file in files()) {
        const go = document.createElement("button");
        go.textContent = `Go to line ${line}`;
        go.onclick = () => goTo(file, line, column);
        article.append(go);
      }
      return article;
    }),
  );
  if (!mistakes.length) $("mistakes").textContent = `No mistakes in ${looked}.`;
  if (found.types === null) $("types").textContent = "The types show when the names in the program can be found. See the mistakes.";
  else {
    const { scrollTop } = $("types");
    $("types").replaceChildren(painted(found.types));
    $("types").scrollTop = scrollTop;
  }
  showLines();
}

// --- the editor

const code = $("code");
let shown = { text: "", colored: [] };

function showCode(next) {
  shown = next;
  paint($("colors"), shown);
  // The last line has no height of its own when it is empty.
  $("colors").append("\n");
  showLines();
}

function showLines() {
  const wrong = new Set(mistakes.filter(({ file }) => file === state.open).map(({ line }) => line));
  const all = shown.text.split("\n").map((_, at) => {
    if (!wrong.has(at + 1)) return `${at + 1}\n`;
    const b = document.createElement("b");
    b.textContent = at + 1;
    return [b, "\n"];
  });
  $("lines").replaceChildren(...all.flat());
}

// The colors stay where they were around a change, until the new ones are there.
function changed() {
  const before = shown.text;
  const text = code.value;
  const most = Math.min(before.length, text.length);
  let from = 0;
  while (from < most && before[from] === text[from]) from++;
  let same = 0;
  while (same < most - from && before[before.length - 1 - same] === text[text.length - 1 - same]) same++;
  const moved = text.length - before.length;
  const move = (at) => (at <= from ? at : at >= before.length - same ? at + moved : from);
  const colored = shown.colored.map(({ start, stop, kind }) => ({ start: move(start), stop: move(stop), kind }));
  files()[state.open] = text;
  keep();
  showCode({ text, colored: colored.filter(({ start, stop }) => start < stop) });
  check();
}

// Through the browser, so that undo still works.
function type(text) {
  if (!document.execCommand("insertText", false, text)) {
    code.setRangeText(text, code.selectionStart, code.selectionEnd, "end");
    changed();
  }
}

function pressed(event) {
  if (event.key === "Enter" && (event.ctrlKey || event.metaKey)) {
    event.preventDefault();
    run();
  } else if (event.key === "Enter" && !event.shiftKey && !event.isComposing) {
    const line = code.value.slice(0, code.selectionStart).split("\n").pop();
    const margin = /^ */.exec(line)[0];
    const goesIn = /(=|->|\b(then|else)|[([{])$/.test(line.trimEnd());
    event.preventDefault();
    type("\n" + margin + (goesIn ? "    " : ""));
  } else if (event.key === "Tab" && !event.shiftKey && !event.ctrlKey && !event.altKey && !event.metaKey && !letsTabOut) {
    event.preventDefault();
    type("    ");
  }
  // After Escape, Tab goes to the next button, for those who use no mouse.
  letsTabOut = event.key === "Escape";
}
let letsTabOut = false;

function goTo(file, line, column) {
  openFile(file);
  const lines = code.value.split("\n");
  const at = lines.slice(0, line - 1).join("\n").length + (line > 1 ? 1 : 0) + [...lines[line - 1]].slice(0, column - 1).join("").length;
  code.focus({ preventScroll: true });
  code.setSelectionRange(at, at);
  const height = parseFloat(getComputedStyle(code).lineHeight);
  $("editor").scrollTo({ top: Math.max(0, (line - 4) * height), left: 0 });
  $("editor").scrollIntoView({ block: "nearest" });
}

// --- files

function showFile() {
  const text = files()[state.open];
  code.value = text;
  $("format").disabled = !isCode(state.open);
  showCode({ text, colored: [] });
}

function openFile(name) {
  if (name === state.open) return;
  state.open = name;
  keep();
  showFile();
  showFiles();
  $("editor").scrollTo(0, 0);
  check();
}

function showFiles() {
  const names = Object.keys(files());
  const tab = (name) => {
    const button = document.createElement("button");
    button.textContent = name;
    button.setAttribute("aria-selected", name === state.open);
    button.setAttribute("role", "tab");
    button.onclick = () => openFile(name);
    return button;
  };
  const more = document.createElement("button");
  more.textContent = "New file";
  more.onclick = () => nameFile(more);
  const all = [...names.map(tab), more];
  if (state.open !== mainFile()) {
    const remove = document.createElement("button");
    remove.textContent = `Remove ${state.open}`;
    remove.onclick = () => {
      delete files()[state.open];
      openFile(mainFile());
    };
    all.push(remove);
  }
  $("files").replaceChildren(...all);
}

function nameFile(button) {
  const input = document.createElement("input");
  input.id = "line-name";
  input.placeholder = "name.semla";
  input.setAttribute("aria-label", "Name of the new file");
  input.autocapitalize = "off";
  let isDone = false;
  const done = (takes) => {
    if (isDone) return;
    isDone = true;
    const name = input.value.trim();
    if (takes && name && !(name in files())) {
      files()[name] = "";
      openFile(name);
      code.focus();
    } else showFiles();
  };
  input.onkeydown = ({ key }) => (key === "Enter" ? done(true) : key === "Escape" && done(false));
  input.onblur = () => done(true);
  button.replaceWith(input);
  input.focus();
}

function showExample() {
  if (!(state.open in files())) state.open = mainFile();
  $("example").value = state.example;
  $("about").textContent = examples[state.example].about.replaceAll("`", "");
  showFile();
  showFiles();
  keep();
}

function pick(example) {
  state.example = example;
  state.open = "";
  startRunner();
  $("printed").replaceChildren();
  setStatus("Ready.");
  showExample();
  $("editor").scrollTo(0, 0);
  check();
}

function view(name) {
  for (const one of ["output", "types", "mistakes"]) {
    $(one).hidden = one !== name;
    $(`tab-${one}`).setAttribute("aria-selected", one === name);
  }
}

async function format() {
  const { open } = state;
  const text = files()[open];
  const next = await ask("format", text);
  if (state.open !== open || code.value !== text) return;
  if (next === null) view("mistakes");
  else if (next !== text) {
    code.focus({ preventScroll: true });
    code.select();
    type(next);
    code.setSelectionRange(0, 0);
  }
}

// --- the start

for (const [name, { title }] of Object.entries(examples)) $("example").append(new Option(title, name));
$("example").onchange = () => pick($("example").value);
$("run").onclick = run;
$("format").onclick = format;
$("again").onclick = () => {
  delete state.files[state.example];
  pick(state.example);
};
$("build").onchange = () => {
  use($("build").value);
  setStatus("Ready.");
};
$("ask").onsubmit = (event) => {
  event.preventDefault();
  answer($("line").value);
};
$("no-more").onclick = () => answer(null);
$("copy").onclick = async () => {
  try {
    await navigator.clipboard.writeText($("flag").textContent);
    $("copy").textContent = "Copied";
  } catch {
    getSelection().selectAllChildren($("flag"));
  }
};
for (const name of ["output", "types", "mistakes"]) $(`tab-${name}`).onclick = () => view(name);
code.oninput = changed;
code.onkeydown = pressed;
view("output");

async function begin(kept) {
  try {
    texts = await (await fetch("examples.json")).json();
  } catch {
    return setStatus("The examples can't be loaded. Load the page again.", true);
  }
  bring(kept);
  showExample();
  use(build);
}

const hot = window.claude?.hot;
hot?.snapshot(changes);
if (hot?.ready) hot.ready((kept) => begin(kept?.files ? kept : null));
else begin(hot?.data?.files ? hot.data : null);
}
