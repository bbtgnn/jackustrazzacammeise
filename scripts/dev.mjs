#!/usr/bin/env node
/**
 * Local Elm dx: sync public → dist, serve the app, run elm-watch hot.
 * elm-watch's own HTTP port is only the WebSocket UI — not the game.
 * App URL is printed after the first "Compilation finished" line.
 */
import { spawn, spawnSync } from "node:child_process";
import http from "node:http";
import fs from "node:fs";
import path from "node:path";
import { fileURLToPath } from "node:url";

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const dist = path.join(root, "dist");
const APP_PORT = Number(process.env.APP_PORT || 4173);
const APP_URL = `http://127.0.0.1:${APP_PORT}/`;

function syncPublic() {
  const r = spawnSync("npm", ["run", "sync:public"], {
    cwd: root,
    stdio: "inherit",
    env: process.env,
    shell: process.platform === "win32",
  });
  if (r.status !== 0) process.exit(r.status ?? 1);
}

const MIME = {
  ".html": "text/html; charset=utf-8",
  ".js": "text/javascript; charset=utf-8",
  ".css": "text/css; charset=utf-8",
  ".json": "application/json",
  ".svg": "image/svg+xml",
  ".png": "image/png",
  ".jpg": "image/jpeg",
  ".jpeg": "image/jpeg",
  ".webp": "image/webp",
  ".ico": "image/x-icon",
  ".woff": "font/woff",
  ".woff2": "font/woff2",
};

function contentType(filePath) {
  return MIME[path.extname(filePath).toLowerCase()] || "application/octet-stream";
}

function safeJoin(base, reqPath) {
  const decoded = decodeURIComponent((reqPath || "/").split("?")[0]);
  const cleaned = decoded.replace(/\\/g, "/");
  const rel = cleaned === "/" ? "index.html" : cleaned.replace(/^\//, "");
  const full = path.normalize(path.join(base, rel));
  if (!full.startsWith(base)) return null;
  return full;
}

function startAppServer() {
  const server = http.createServer((req, res) => {
    let filePath = safeJoin(dist, req.url || "/");
    if (!filePath) {
      res.writeHead(400);
      res.end("bad path");
      return;
    }
    fs.stat(filePath, (err, st) => {
      if (!err && st.isDirectory()) {
        filePath = path.join(filePath, "index.html");
      }
      fs.readFile(filePath, (readErr, data) => {
        if (readErr) {
          res.writeHead(404);
          res.end("not found");
          return;
        }
        res.writeHead(200, { "Content-Type": contentType(filePath) });
        res.end(data);
      });
    });
  });

  server.listen(APP_PORT, "127.0.0.1");
  return server;
}

function printAppUrl() {
  console.log("");
  console.log("  App URL:  " + APP_URL);
  console.log("  (elm-watch WebSocket is separate — ignore its / page)");
  console.log("");
}

syncPublic();
const appServer = startAppServer();

const watch = spawn("npx", ["elm-watch", "hot"], {
  cwd: root,
  stdio: ["inherit", "pipe", "pipe"],
  env: process.env,
  shell: process.platform === "win32",
});

let printedAppUrl = false;
let stdoutBuf = "";
let stderrBuf = "";

function onWatchChunk(chunk, stream) {
  const text = chunk.toString("utf8");
  stream.write(chunk);
  if (printedAppUrl) return;

  if (stream === process.stdout) {
    stdoutBuf += text;
    if (stdoutBuf.length > 8000) stdoutBuf = stdoutBuf.slice(-4000);
  } else {
    stderrBuf += text;
    if (stderrBuf.length > 8000) stderrBuf = stderrBuf.slice(-4000);
  }

  const combined = stdoutBuf + "\n" + stderrBuf;
  if (/Compilation finished/i.test(combined)) {
    printedAppUrl = true;
    printAppUrl();
  }
}

watch.stdout.on("data", (c) => onWatchChunk(c, process.stdout));
watch.stderr.on("data", (c) => onWatchChunk(c, process.stderr));

function shutdown(code) {
  try {
    appServer.close();
  } catch (_) {}
  if (watch.exitCode === null && !watch.killed) {
    watch.kill("SIGTERM");
  }
  process.exit(code);
}

watch.on("exit", (code) => shutdown(code ?? 0));
process.on("SIGINT", () => shutdown(0));
process.on("SIGTERM", () => shutdown(0));
