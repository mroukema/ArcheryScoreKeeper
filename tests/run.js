// Builds the app and checks it in a browser.
//
//   npm test                  everything
//   npm test -- bows units    only these files
//
// The browser has to be installed once: npx playwright install chromium
//
// Set SCREENSHOTS to a folder to also get pictures of the pages.

const fs = require("fs");
const os = require("os");
const path = require("path");
const { spawn, spawnSync } = require("child_process");

const root = path.join(__dirname, "..");
const atOnce = Math.max(1, Math.min(6, os.cpus().length));
const timeLimit = 180000;

const all = fs
  .readdirSync(__dirname)
  .filter(
    (file) => file.endsWith(".js") && !["lib.js", "run.js"].includes(file),
  )
  .map((file) => file.slice(0, -3));
const asked = process.argv.slice(2);
const unknown = asked.filter((name) => !all.includes(name));
if (unknown.length) {
  console.error(
    `No checks named ${unknown.join(", ")}. There are: ${all.join(", ")}`,
  );
  process.exit(1);
}

const folder = fs.mkdtempSync(path.join(os.tmpdir(), "app-"));
const elmJs = path.join(folder, "elm.js");
// Windows only finds npx through its shell, where a path can need quotes.
const windows = process.platform === "win32";
const output = windows ? `"--output=${elmJs}"` : `--output=${elmJs}`;
const build = spawnSync(
  "npx",
  ["elm", "make", "src/Main.elm", "--optimize", output],
  { cwd: root, stdio: ["ignore", "ignore", "inherit"], shell: windows },
);
if (build.status !== 0) {
  process.exit(1);
}
if (process.env.SCREENSHOTS) {
  process.env.SCREENSHOTS = path.resolve(process.env.SCREENSHOTS);
  fs.mkdirSync(process.env.SCREENSHOTS, { recursive: true });
}

function runFile(name) {
  return new Promise((resolve) => {
    let output = "";
    const child = spawn(
      process.execPath,
      [path.join(__dirname, name + ".js")],
      {
        env: { ...process.env, ELM_JS: elmJs },
        timeout: timeLimit,
      },
    );
    child.stdout.on("data", (data) => (output += data));
    child.stderr.on("data", (data) => (output += data));
    child.on("close", (code, signal) => {
      process.stdout.write(output);
      if (signal) {
        console.log(`FAIL ${name}: stopped after ${timeLimit / 1000} seconds`);
      }
      resolve(code === 0);
    });
  });
}

(async () => {
  const waiting = asked.length ? [...asked] : [...all];
  const failed = [];
  const worker = async () => {
    while (waiting.length) {
      const name = waiting.shift();
      if (!(await runFile(name))) failed.push(name);
    }
  };
  await Promise.all(Array.from({ length: atOnce }, worker));
  fs.rmSync(folder, { recursive: true });
  console.log(
    failed.length
      ? `\nFailed: ${failed.sort().join(", ")}`
      : "\nAll checks pass",
  );
  process.exit(failed.length ? 1 : 0);
})();
