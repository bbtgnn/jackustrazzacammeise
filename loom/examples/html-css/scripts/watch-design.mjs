#!/usr/bin/env node
/**
 * Re-run `loom gen` when the example or preset design.json changes.
 * elm-watch picks up new Ui.Theme.*.elm and hot-reloads loom.css.
 */
import { spawn } from "node:child_process";
import path from "node:path";
import { fileURLToPath } from "node:url";
import chokidar from "chokidar";

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), "..");
const loomRoot = path.resolve(root, "../..");

const watchPaths = [
  path.join(root, "design.json"),
  path.join(loomRoot, "packages/preset-default/design.json"),
];

let running = false;
let queued = false;

function gen() {
  if (running) {
    queued = true;
    return;
  }
  running = true;
  console.log("[watch-design] loom gen…");
  const child = spawn(
    "pnpm",
    ["--filter", "@loom/cli", "run", "build"],
    { cwd: loomRoot, stdio: "inherit", shell: process.platform === "win32" },
  );
  child.on("close", (buildCode) => {
    if (buildCode !== 0) {
      running = false;
      console.error("[watch-design] cli build failed");
      if (queued) {
        queued = false;
        gen();
      }
      return;
    }
    const genChild = spawn(
      process.execPath,
      [path.join(loomRoot, "packages/cli/dist/cli.js"), "gen", "design.json", "--out", "."],
      { cwd: root, stdio: "inherit" },
    );
    genChild.on("close", (genCode) => {
      if (genCode !== 0) {
        running = false;
        console.error("[watch-design] gen failed");
        if (queued) {
          queued = false;
          gen();
        }
        return;
      }
      const copy = spawn("cp", ["loom.css", "public/loom.css"], {
        cwd: root,
        stdio: "inherit",
      });
      copy.on("close", (copyCode) => {
        running = false;
        if (copyCode === 0) {
          console.log("[watch-design] regenerated loom.css + Ui.Theme.*");
        } else {
          console.error("[watch-design] failed to copy loom.css into public/");
        }
        if (queued) {
          queued = false;
          gen();
        }
      });
    });
  });
}

chokidar
  .watch(watchPaths, { ignoreInitial: true, awaitWriteFinish: { stabilityThreshold: 150 } })
  .on("all", (event, filePath) => {
    console.log(`[watch-design] ${event} ${path.relative(loomRoot, filePath)}`);
    gen();
  });

console.log("[watch-design] watching:");
for (const p of watchPaths) {
  console.log(`  ${path.relative(loomRoot, p)}`);
}
