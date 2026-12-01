#!/usr/bin/env node
/* Node wrapper for the Example.AskJev Platform.worker: builds the worker,
 * loads .env, polyfills XMLHttpRequest (elm/http needs it under Node), asks
 * TypeSafe's Jev to triage one support message and prints the typed answers.
 *
 * Usage:
 *   node ask-jev.js "My payouts have been failing for 3 days. Help!"
 *
 * Environment (via .env or the shell):
 *   JEV_API_KEY     required — your TypeSafe key (TYPESAFE_API_KEY, the name
 *                   TypeSafe's own SDKs read, is accepted too)
 *   JEV_MODEL       optional — defaults to jev-latest
 *   JEV_BASE_URL    optional — point at an emulation endpoint instead of the
 *                   real API, e.g. http://localhost:9000/typesafe
 */
const fs = require("fs");
const path = require("path");
const { execSync } = require("child_process");

// elm/http drives XMLHttpRequest, which Node lacks; xhr2 supplies it.
global.XMLHttpRequest = require("xhr2");

// Load .env (KEY=VALUE lines; shell environment wins; no dependency needed).
const envFile = path.join(__dirname, ".env");
if (fs.existsSync(envFile)) {
  for (const line of fs.readFileSync(envFile, "utf8").split("\n")) {
    const m = line.match(/^\s*([A-Za-z_][A-Za-z0-9_]*)\s*=\s*(.*?)\s*$/);
    if (m && !line.trim().startsWith("#") && !(m[1] in process.env)) {
      process.env[m[1]] = m[2];
    }
  }
}

const apiKey = process.env.JEV_API_KEY || process.env.TYPESAFE_API_KEY;
if (!apiKey || apiKey.startsWith("ts-your-")) {
  console.error(
    "JEV_API_KEY is not set — copy example.env to .env and put your real key in it."
  );
  process.exit(2);
}

// (Re)build the worker; incremental elm make is fast enough to always run.
const artifact = path.join(__dirname, "build", "ask-jev-worker.js");
try {
  execSync(
    `../node_modules/.bin/elm make src/Example/AskJev.elm --output=${JSON.stringify(artifact)}`,
    { cwd: __dirname, stdio: ["ignore", "pipe", "pipe"] }
  );
} catch (err) {
  console.error(String(err.stdout || "") + String(err.stderr || ""));
  process.exit(2);
}

// The compiled worker warns about DEV mode on require; keep output clean.
const warn = console.warn;
console.warn = () => {};
const { Elm } = require(artifact);
console.warn = warn;

const app = Elm.Example.AskJev.init({
  flags: {
    apiKey,
    model: process.env.JEV_MODEL || "jev-latest",
    baseUrl: process.env.JEV_BASE_URL || null,
    message:
      process.argv.slice(2).join(" ") ||
      "Hi, I've been trying to connect my Stripe account for 3 days and the integration keeps failing. I'm losing sales. Please help ASAP.",
  },
});

app.ports.done.subscribe(({ ok, output }) => {
  (ok ? console.log : console.error)(output);
  process.exit(ok ? 0 : 1);
});
