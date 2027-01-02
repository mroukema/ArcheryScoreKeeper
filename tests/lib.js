// What the checks share. Each file with checks is a program of its own, which
// run.js starts.

const fs = require("fs");
const http = require("http");
const os = require("os");
const path = require("path");
const { chromium } = require("playwright");

const root = path.join(__dirname, "..");
const fixture = (name) => path.join(__dirname, "fixtures", name);

const types = {
  ".html": "text/html",
  ".js": "text/javascript",
  ".css": "text/css",
  ".svg": "image/svg+xml",
};

// The app as it is published, with the compiled code from run.js.
function serve() {
  const files = {
    "/elm.js": process.env.ELM_JS || path.join(root, "elm.js"),
    "/": path.join(root, "index.html"),
  };
  for (const name of [
    "style.css",
    "bear-target-face.svg",
    "squirrel-target-face.svg",
  ]) {
    files["/" + name] = path.join(root, name);
  }

  const server = http.createServer((request, response) => {
    const file = files[request.url.split("?")[0]];
    if (!file) {
      response.writeHead(404).end();
      return;
    }
    response.writeHead(200, {
      "Content-Type": types[path.extname(file)],
      "Cache-Control": "no-store",
    });
    fs.createReadStream(file).pipe(response);
  });
  return new Promise((resolve) =>
    server.listen(0, "127.0.0.1", () => resolve(server)),
  );
}

module.exports = async (name, run) => {
  let count = 0;
  let failed = 0;
  const check = (good, what) => {
    count++;
    if (!good) {
      failed++;
      console.log("FAIL", name + ":", what);
    }
  };

  const server = await serve();
  const address = `http://localhost:${server.address().port}/`;
  const browser = await chromium.launch();
  const folder = fs.mkdtempSync(path.join(os.tmpdir(), "checks-"));
  const temp = (file) => path.join(folder, file);

  const tools = {
    check,
    fs,
    path,
    root,
    address,
    fixture,
    temp,

    // A new browser window the size of a phone, with this in the storage.
    openApp: async (options = {}, storage = {}) => {
      const context = await browser.newContext({
        viewport: { width: 390, height: 844 },
        ...options,
      });
      context.setDefaultTimeout(10000);
      const page = await context.newPage();
      page.on("pageerror", (error) => check(false, "error on page: " + error));
      await page.goto(address + "style.css");
      await page.evaluate((items) => {
        for (const key in items) localStorage.setItem(key, items[key]);
      }, storage);
      await page.goto(address);
      await page.waitForTimeout(200);
      return page;
    },

    textOf: (page) => page.innerText("body"),

    // The same with the details of the round, which are closed again.
    detailsOf: async (page) => {
      await tools.press(page, "Details");
      const text = await tools.textOf(page);
      await tools.press(page, "Details");
      return text;
    },

    press: async (page, button) => {
      await page.getByRole("button", { name: button, exact: true }).click();
      await page.waitForTimeout(80);
    },

    follow: async (page, link) => {
      await page.getByRole("link", { name: link }).first().click();
      await page.waitForTimeout(200);
    },

    // From the middle of the target, in its own units.
    tapTarget: async (page, x, y) => {
      const isField = await page.locator("#FieldTarget").count();
      const target = page
        .locator("#FieldTarget,#TenRingTarget,#BearTarget,#SquirrelTarget")
        .first();
      await target.scrollIntoViewIfNeeded();
      const box = await target.boundingBox();
      const scale = box.width / (isField ? 80 : 90);
      await page.mouse.move(
        box.x + box.width / 2 + x * scale,
        box.y + box.height / 2 + y * scale,
      );
      await page.mouse.down();
      await page.mouse.up();
      await page.waitForTimeout(60);
    },

    stored: (page) =>
      page.evaluate(() => JSON.parse(localStorage.archeryRounds || "null")),

    face: async (page, name) => {
      await tools.press(page, "Change setup");
      await tools.press(page, name);
      await tools.press(page, "Done");
    },

    checkWidth: async (page, what) =>
      check(
        await page.evaluate(
          () =>
            document.documentElement.scrollWidth <=
            document.documentElement.clientWidth,
        ),
        "wider than the screen: " + what,
      ),

    // Only if a folder for them is given.
    screenshot: async (page, file) => {
      if (process.env.SCREENSHOTS) {
        await page.screenshot({
          path: path.join(process.env.SCREENSHOTS, `${name}-${file}.png`),
          fullPage: true,
        });
      }
    },

    // Arrows as they were before version 13, if what it added is empty.
    withoutEmpty: (value) =>
      JSON.parse(
        JSON.stringify(value, (key, item) => {
          if (!item || item.diameter === undefined) return item;
          const arrow = { ...item };
          if (arrow.spine === "") delete arrow.spine;
          if (arrow.weight === null) delete arrow.weight;
          if (arrow.tipWeight === null) delete arrow.tipWeight;
          return arrow;
        }),
      ),
    importFile: async (page, file) => {
      await page.evaluate(() => {
        location.hash = "#settings";
      });
      await page.waitForTimeout(150);
      const [chooser] = await Promise.all([
        page.waitForEvent("filechooser"),
        page.getByRole("button", { name: "Import rounds" }).click(),
      ]);
      await chooser.setFiles(file);
      await page.waitForTimeout(250);
    },
  };

  try {
    await run(tools);
  } catch (error) {
    check(false, error.stack.slice(0, 800));
  }
  await browser.close();
  fs.rmSync(folder, { recursive: true });
  console.log(`${name}: ${count - failed} of ${count} pass`);
  process.exit(failed ? 1 : 0);
};
