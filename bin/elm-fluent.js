#!/usr/bin/env node

const fs = require("fs");
const path = require("path");
const { Elm } = require("../generator/dist/elm.js");

const HELP = `elm-fluent — generate Elm locale modules from Fluent (.ftl) files

Usage:
  elm-fluent [options]

Options:
  --src <dir>      Directory holding .ftl files       (default: src/locales)
  --out <dir>      Directory to write Elm modules to   (default: src)
  --module <name>  Base module namespace               (default: Locale)
  -h, --help       Show this help

Each <name>.ftl produces <module>/<Name>.elm, plus a <module>.elm interface.
`;

function parseArgs(argv) {
  const opts = {};
  for (let i = 0; i < argv.length; i++) {
    const arg = argv[i];
    if (arg === "-h" || arg === "--help") {
      opts.help = true;
    } else if (arg.startsWith("--")) {
      opts[arg.slice(2)] = argv[++i];
    } else {
      console.error(`Unknown argument: ${arg}`);
      process.exit(1);
    }
  }
  return opts;
}

function capitalize(str) {
  return str.charAt(0).toUpperCase() + str.slice(1);
}

const opts = parseArgs(process.argv.slice(2));

if (opts.help) {
  process.stdout.write(HELP);
  process.exit(0);
}

const srcDir = opts.src || "src/locales";
const outDir = opts.out || "src";
const moduleBase = opts.module || "Locale";
const moduleDir = moduleBase.split(".").join("/");

if (!fs.existsSync(srcDir)) {
  console.error(`Source directory not found: ${srcDir}`);
  process.exit(1);
}

const locales = fs
  .readdirSync(srcDir)
  .filter((file) => path.extname(file) === ".ftl")
  .map((file) => ({
    output: path.join(moduleDir, capitalize(path.basename(file, ".ftl")) + ".elm"),
    content: fs.readFileSync(path.join(srcDir, file)).toString(),
  }));

if (locales.length === 0) {
  console.error(`No .ftl files found in ${srcDir}`);
  process.exit(1);
}

const app = Elm.Main.init({
  flags: { locales, interfaceOutput: moduleDir + ".elm" },
});

app.ports.writeFiles.subscribe((files) => {
  files.forEach(([name, code]) => {
    const dest = path.join(outDir, name);
    fs.mkdirSync(path.dirname(dest), { recursive: true });
    fs.writeFileSync(dest, code);
  });
  console.log(
    `elm-fluent: wrote ${files.length} module(s) to ${outDir} ` +
      `from ${locales.length} locale(s) in ${srcDir}`
  );
});
