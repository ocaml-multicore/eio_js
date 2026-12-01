// Runs a test program in headless Chrome (or Chromium).
//
//   node run.js program.js
//
// The current directory is served over HTTP, with a page that loads
// [program.js] synchronously from its <head>. The console output of the
// page is printed: console.log to stdout, console.error (and uncaught
// exceptions) to stderr. The test ends when the page logs the line "done"
// (not printed); it fails after a timeout.
//
// Besides the files of the current directory, the server provides:
// - /slow?id=ID: never answers; the server records when the client gives
//   up on the request;
// - /aborted?id=ID: "true" once a request /slow?id=ID was aborted by the
//   client, "false" otherwise.
//
// The browser is $CHROME if set, otherwise the first of google-chrome-stable,
// google-chrome, chromium, chromium-browser found in the PATH.
//
// There is no dependency besides node (>= 22, for WebSocket): the browser is
// driven with the Chrome DevTools Protocol.

"use strict";

const fs = require("node:fs");
const http = require("node:http");
const os = require("node:os");
const path = require("node:path");
const { spawn, execFileSync } = require("node:child_process");

const TIMEOUT_MS = 60000;
const program = process.argv[2];
if (!program) {
  console.error("usage: node run.js program.js");
  process.exit(2);
}

function fail(msg) {
  process.stderr.write(`run.js: ${msg}\n`);
  cleanup();
  process.exit(1);
}

/* HTTP server */

const types = {
  ".html": "text/html",
  ".js": "text/javascript",
  ".wasm": "application/wasm",
  ".map": "application/json",
  ".txt": "text/plain",
};

const aborted = new Set();

const page = `<!doctype html>
<html>
<head>
<meta charset="utf-8">
<title>test</title>
<script src="/${program}"></script>
</head>
<body>
<p>Test page</p>
</body>
</html>
`;

const server = http.createServer((req, res) => {
  const url = new URL(req.url, "http://localhost");
  if (url.pathname === "/") {
    res.writeHead(200, { "Content-Type": "text/html" });
    res.end(page);
  } else if (url.pathname === "/slow") {
    const id = url.searchParams.get("id");
    // Never answer; record the client giving up.
    res.on("close", () => {
      if (!res.writableEnded) aborted.add(id);
    });
  } else if (url.pathname === "/aborted") {
    res.writeHead(200, {
      "Content-Type": "text/plain",
      "Cache-Control": "no-store",
    });
    res.end(String(aborted.has(url.searchParams.get("id"))));
  } else {
    const file = path.join(process.cwd(), path.normalize(url.pathname));
    if (!file.startsWith(process.cwd() + path.sep)) {
      res.writeHead(403);
      res.end();
      return;
    }
    fs.readFile(file, (err, data) => {
      if (err) {
        res.writeHead(404);
        res.end();
      } else {
        res.writeHead(200, {
          "Content-Type":
            types[path.extname(file)] || "application/octet-stream",
        });
        res.end(data);
      }
    });
  }
});

/* Browser */

function findBrowser() {
  if (process.env.CHROME) return process.env.CHROME;
  for (const name of [
    "google-chrome-stable",
    "google-chrome",
    "chromium",
    "chromium-browser",
  ]) {
    try {
      return execFileSync("which", [name], { encoding: "utf8" }).trim();
    } catch (_) {}
  }
  fail("no browser found (set $CHROME)");
}

let browser;
let userDataDir;

function cleanup() {
  if (browser) {
    browser.removeAllListeners("exit");
    browser.kill("SIGKILL");
    browser = null;
  }
  if (userDataDir)
    fs.rmSync(userDataDir, { recursive: true, force: true, maxRetries: 3 });
}

async function waitForFile(file) {
  for (let i = 0; i < 200; i++) {
    try {
      const s = fs.readFileSync(file, "utf8");
      if (s.includes("\n")) return s;
    } catch (_) {}
    await new Promise((r) => setTimeout(r, 50));
  }
  fail("the browser did not start");
}

async function main() {
  await new Promise((r) => server.listen(0, "127.0.0.1", r));
  const port = server.address().port;

  userDataDir = fs.mkdtempSync(path.join(os.tmpdir(), "eio-js-browser-"));
  browser = spawn(
    findBrowser(),
    [
      "--headless=new",
      "--no-sandbox",
      "--disable-gpu",
      "--no-first-run",
      "--no-default-browser-check",
      "--remote-debugging-port=0",
      `--user-data-dir=${userDataDir}`,
      "about:blank",
    ],
    { stdio: "ignore" },
  );
  browser.on("exit", (code) => {
    browser = null;
    fail(`the browser exited (code ${code})`);
  });

  const devToolsPort = (
    await waitForFile(path.join(userDataDir, "DevToolsActivePort"))
  ).split("\n")[0];
  const targets = await (
    await fetch(`http://127.0.0.1:${devToolsPort}/json/list`)
  ).json();
  const target = targets.find((t) => t.type === "page");
  if (!target) fail("no page in the browser");

  const ws = new WebSocket(target.webSocketDebuggerUrl);
  await new Promise((resolve, reject) => {
    ws.onopen = resolve;
    ws.onerror = () => reject(new Error("cannot connect to the browser"));
  });
  let nextId = 0;
  const send = (method, params = {}) =>
    ws.send(JSON.stringify({ id: ++nextId, method, params }));

  const timer = setTimeout(() => fail("timeout"), TIMEOUT_MS);

  ws.onmessage = (msg) => {
    const { method, params } = JSON.parse(msg.data);
    if (method === "Runtime.consoleAPICalled") {
      const text = params.args
        .map((a) => (a.value !== undefined ? String(a.value) : a.description))
        .join(" ")
        // The Wasm runtime includes the newline
        .replace(/\n$/, "");
      if (params.type === "error" || params.type === "warning") {
        process.stderr.write(text + "\n");
      } else if (text === "done") {
        clearTimeout(timer);
        cleanup();
        // Let the output be flushed
        process.exitCode = 0;
        server.close();
        ws.onmessage = null;
        ws.close();
      } else {
        process.stdout.write(text + "\n");
      }
    } else if (method === "Runtime.exceptionThrown") {
      const d = params.exceptionDetails;
      process.stderr.write(
        `Uncaught: ${d.exception ? d.exception.description : d.text}\n`,
      );
    }
  };

  send("Runtime.enable");
  send("Page.navigate", { url: `http://127.0.0.1:${port}/` });
}

main().catch((e) => fail(String(e)));
