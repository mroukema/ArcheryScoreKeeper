require("./lib")(
  "theme",
  async ({
    check,
    openApp,
    textOf,
    press,
    tapTarget,
    stored,
    checkWidth,
    screenshot,
    fs,
    importFile,
    fixture,
    address,
  }) => {
    const url = (p, u) =>
      p
        .goto("about:blank")
        .then(() => p.goto(address + u))
        .then(() => p.waitForTimeout(250));
    const th = (p) =>
      p.evaluate(
        () =>
          document.documentElement.dataset.theme +
          getComputedStyle(document.body.querySelector(".ui") || document.body)
            .backgroundColor,
      );
    const on = (p, n) =>
      p
        .getByRole("button", { name: n, exact: true })
        .getAttribute("aria-pressed")
        .then((x) => x == "true");
    // text against what is really behind it
    const poor = (p) =>
      p.evaluate(() => {
        const c = (s) => s.match(/[\d.]+/g).map(Number),
          follow = ([r, g, b]) => {
            const f = (v) =>
              (v /= 255) <= 0.03928 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4;
            return 0.2126 * f(r) + 0.7152 * f(g) + 0.0722 * f(b);
          };
        const bad = new Set();
        const w = document.createTreeWalker(
          document.body,
          NodeFilter.SHOW_TEXT,
        );
        const test = (e, t) => {
          let b = e,
            g;
          for (; b; b = b.parentElement) {
            g = c(getComputedStyle(b).backgroundColor);
            if (g.length < 4 || g[3] > 0) break;
          }
          if (!b) g = [255, 255, 255];
          const a = follow(c(getComputedStyle(e).color)),
            d = follow(g),
            r = (Math.max(a, d) + 0.05) / (Math.min(a, d) + 0.05);
          if (r < 4.5) bad.add(t.slice(0, 25) + " " + r.toFixed(1));
        };
        while (w.nextNode()) {
          const e = w.currentNode.parentElement;
          if (
            !w.currentNode.data.trim() ||
            e.closest("svg,script,style") ||
            !e.offsetParent
          )
            continue;
          test(e, w.currentNode.data);
        }
        document
          .querySelectorAll("input,textarea")
          .forEach((e) => test(e, "input " + e.value));
        return [...bad];
      });
    const s = JSON.parse(fs.readFileSync(fixture("presets.json"))),
      n = JSON.parse(fs.readFileSync(fixture("version-9.json")));
    s.rounds.push(...n.rounds);
    s.arrows.push(...n.arrows);
    s.singleArrows.push(...n.singleArrows);
    s.defaultArrow = n.defaultArrow;
    const ls = { archeryRounds: JSON.stringify(s) };
    // auto follows the device, also while open
    const p = await openApp({ colorScheme: "dark" }, ls);
    await p
      .evaluate(() => {
        location.hash = "#settings";
      })
      .then(() => p.waitForTimeout(150));
    check(
      (await th(p)) == "darkrgb(14, 22, 25)" &&
        (await on(p, "Auto")) &&
        /like your device/.test(await textOf(p)),
      "auto dark " + (await th(p)),
    );
    await p.emulateMedia({ colorScheme: "light" });
    await p.waitForTimeout(80);
    check(
      (await th(p)) == "lightrgb(234, 240, 241)",
      "auto light " + (await th(p)),
    );
    await press(p, "Dark");
    check(
      (await th(p)).startsWith("dark") && (await on(p, "Dark")),
      "dark chosen",
    );
    check(
      (await p.evaluate(
        () => document.querySelector("meta[name=theme-color]").content,
      )) == "#0e1619",
      "browser bar",
    );
    await p.reload();
    await p.waitForTimeout(250);
    check((await th(p)).startsWith("dark") && (await on(p, "Dark")), "kept");
    check(
      !/archeryTheme|"theme"/.test(JSON.stringify(await stored(p))),
      "not in the data",
    );
    const t2 = await p.context().newPage();
    await t2.goto(address + "#settings");
    await t2.waitForTimeout(200);
    check((await th(t2)).startsWith("dark"), "other tab");
    await press(t2, "Light");
    await p.waitForTimeout(150);
    check(
      (await th(p)).startsWith("light") && (await on(p, "Light")),
      "tabs agree",
    );
    await t2.emulateMedia({ colorScheme: "dark" });
    await t2.waitForTimeout(80);
    check((await th(t2)).startsWith("light"), "light stays");
    await press(t2, "Auto");
    check((await th(t2)).startsWith("dark"), "back to auto");
    // every page in both
    await Promise.all(
      ["dark", "light"].map(async (k) => {
        const q = await openApp({ colorScheme: k }, ls);
        const see = async (u, f, act) => {
          await url(q, u);
          if (act) await act();
          await q.waitForTimeout(80);
          const b = await poor(q);
          check(!b.length, k + " " + f + ": " + b.join(" | "));
          await screenshot(q, k + f);
          await checkWidth(q, f);
        };
        await see("", "1");
        await see("#settings", "b");
        await see("", "c", () => press(q, "Menu"));
        await see("#new", "2");
        await see("#build", "3", () => press(q, "Sight"));
        await see("#bows", "4", async () => {
          await press(q, "Edit Hoyt");
          await q.getByLabel("Draw weight", { exact: true }).fill("999");
        });
        await see("#arrows", "5", () =>
          q.getByRole("button", { name: /^Edit/ }).first().click(),
        );
        await see("#arrows/" + n.singleArrows[0].arrow, "6");
        const f = s.rounds.find(
          (r) => !r.format && !r.finished && r.ends.length,
        );
        await see("#round/" + f.id, "7", async () => {
          await press(q, "Change setup");
          await q
            .getByRole("button", { name: "Field", exact: true })
            .first()
            .click();
          await tapTarget(q, 3, 0);
        });
        await q.getByRole("button", { name: "Black bear" }).click();
        await q.waitForTimeout(300);
        await screenshot(q, k + "8");
        await q.getByRole("button", { name: "Squirrel" }).click();
        await q.waitForTimeout(300);
        await screenshot(q, k + "9");
        await q
          .getByRole("button", { name: /^Change end 1:/ })
          .click()
          .catch(() => {});
        await q.waitForTimeout(80);
        const b = await poor(q);
        check(!b.length, k + " editing " + b);
        await screenshot(q, k + "a");
      }),
    );
  },
);
