#!/usr/bin/env node
import { Command } from "commander";
import { check, gen } from "./compile.js";

const DEFAULT_DESIGN = "design.json";

const program = new Command();

program
  .name("loom")
  .description("Loom design-token compiler")
  .version("0.0.0");

program
  .command("gen")
  .description("Generate loom.css and Ui.Theme.* Elm modules")
  .argument("[design.json]", "path to design file", DEFAULT_DESIGN)
  .option("-o, --out <dir>", "output directory", ".")
  .action(async (designPath: string, opts: { out: string }) => {
    const result = await gen(designPath, opts.out);
    if (!result.ok) {
      for (const err of result.errors) {
        console.error(err);
      }
      process.exitCode = 1;
      return;
    }
    const files = [
      "loom.css",
      ...result.artifacts.elm.map((f) => f.relativePath),
    ];
    console.log(`Wrote ${files.length} file(s) under ${opts.out}:`);
    for (const f of files) console.log(`  ${f}`);
  });

program
  .command("check")
  .description("Validate design.json without writing")
  .argument("[design.json]", "path to design file", DEFAULT_DESIGN)
  .action(async (designPath: string) => {
    const result = await check(designPath);
    if (!result.ok) {
      for (const err of result.errors) {
        console.error(err);
      }
      process.exitCode = 1;
      return;
    }
    console.log("ok");
  });

// pnpm `run <script> -- …` may forward a leading `--` into argv; strip it so
// options like `--out` still parse as flags.
const argv =
  process.argv[2] === "--"
    ? [process.argv[0]!, process.argv[1]!, ...process.argv.slice(3)]
    : process.argv;

await program.parseAsync(argv);
