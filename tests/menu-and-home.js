require("./lib")(
  "menu-and-home",
  async ({
    check,
    openApp,
    textOf: rawText,
    press,
    tapTarget,
    stored,
    checkWidth,
    screenshot,
    fs,
    fixture,
    temp,
    address,
  }) => {
    const textOf = async (p) => (await rawText(p)).replace(/\n+/g, "\n"),
      hash = (p) => p.evaluate(() => location.hash),
      w = (p) => p.waitForTimeout(200),
      back = (p) => p.goBack().then(() => w(p)),
      open = (p) => p.getByRole("dialog", { name: "Menu" }).count(),
      go = (p, n) =>
        p
          .getByRole("dialog")
          .getByRole("link", { name: n, exact: true })
          .click()
          .then(() => w(p)),
      foc = (p) => p.evaluate(() => document.activeElement.id);
    const n = await openApp();
    check(
      /import it under Settings/.test(await textOf(n)) &&
        !/Units|Your data/.test(await textOf(n)),
      "new home",
    );
    await screenshot(n, "x0");
    await press(n, "Menu");
    check(!/Numbers on the target/.test(await textOf(n)), "no number switch");
    const s = JSON.parse(fs.readFileSync(fixture("presets.json"))),
      v = JSON.parse(fs.readFileSync(fixture("version-9.json")));
    s.arrows.push(...v.arrows);
    s.singleArrows.push(...v.singleArrows);
    const r0 = s.rounds[0];
    s.rounds = s.rounds.filter((r) => !r.finished).slice(0, 2);
    for (let i = 0; i < 7; i++)
      s.rounds.push({
        ...r0,
        id: "9" + i,
        finished: true,
        started: r0.started - 864e5 * (i + 1),
      });
    const p = await openApp({}, { archeryRounds: JSON.stringify(s) });
    const sec = (await textOf(p))
      .split("Finished rounds")[1]
      .split("Your kit")[0];
    check(
      (sec.match(/ X\n/g) || []).length == 5 && /Show all 7/.test(sec),
      "five",
    );
    await screenshot(p, "x1");
    await checkWidth(p, "home");
    await p.getByRole("link", { name: "Show all 7" }).click();
    await w(p);
    check(
      (await hash(p)) == "#finished" &&
        ((await textOf(p)).match(/ X(\n|$)/g) || []).length == 7,
      "all",
    );
    await screenshot(p, "x2");
    await p
      .getByRole("link", { name: /Free shoot|Naked/ })
      .last()
      .click();
    await w(p);
    check(/#round/.test(await hash(p)), "round");
    await back(p);
    check((await hash(p)) == "#finished", "back to list");
    await back(p);
    for (const [k, u] of [
      ["Arrows", "#arrows"],
      ["Bows", "#bows"],
      ["Accessories", "#accessories"],
    ]) {
      await p.getByRole("link", { name: new RegExp("^" + k) }).click();
      await w(p);
      check((await hash(p)) == u, "kit " + k);
      await back(p);
    }
    // closing: back, beside, button, Escape
    await press(p, "Menu");
    await w(p);
    check((await open(p)) == 1 && (await foc(p)) == "CloseMenu", "opens");
    check(
      await p.evaluate(
        () =>
          !!document.getElementById("MenuButton").closest("[inert]") &&
          !document.getElementById("CloseMenu").closest("[inert]"),
      ),
      "page is inert",
    );
    await screenshot(p, "x3");
    await checkWidth(p, "menu");
    await back(p);
    check(
      !(await open(p)) &&
        (await foc(p)) == "MenuButton" &&
        (await hash(p)) == "",
      "back closes",
    );
    await press(p, "Menu");
    await p.mouse.click(30, 400);
    await w(p);
    check(!(await open(p)), "beside");
    await press(p, "Menu");
    await press(p, "Close");
    await w(p);
    check(!(await open(p)), "button");
    await press(p, "Menu");
    await p.keyboard.press("Escape");
    await w(p);
    check(!(await open(p)), "escape");
    // links take the menu's place in the history
    await press(p, "Menu");
    await go(p, "Bows");
    check(
      (await hash(p)) == "#bows" &&
        !(await open(p)) &&
        /Your bows/.test(await textOf(p)),
      "to bows",
    );
    await press(p, "Menu");
    await go(p, "Settings");
    check(
      /Units/.test(await textOf(p)) && /Export all/.test(await textOf(p)),
      "to settings",
    );
    await screenshot(p, "x4");
    await checkWidth(p, "settings");
    await press(p, "Menu");
    check(
      (await p.locator("[aria-current=page]").innerText()) == "Settings",
      "current",
    );
    await go(p, "Settings");
    check(
      !(await open(p)) && (await hash(p)) == "#settings",
      "same page closes",
    );
    await back(p);
    check((await hash(p)) == "#bows" && !(await open(p)), "one step back");
    await back(p);
    check(
      (await hash(p)) == "" &&
        !(await open(p)) &&
        /Your kit/.test(await textOf(p)),
      "then home",
    );
    await p.goForward();
    await w(p);
    await press(p, "Menu");
    await go(p, "Home");
    check(/Your kit/.test(await textOf(p)), "home link");
    await press(p, "Menu");
    await go(p, "New round");
    check((await hash(p)) == "#new", "new round");
    // during an end: placed arrows stay, quick settings work at once
    await press(p, "Start free shoot");
    await w(p);
    await tapTarget(p, 0, 0);
    await tapTarget(p, 20, 0);
    const url = await hash(p),
      c = JSON.stringify(
        (await stored(p)).rounds.find((r) => url.endsWith(r.id)).currentEnd,
      );
    await press(p, "Menu");
    await press(p, "Dark");
    await p
      .getByRole("dialog")
      .getByRole("button", { name: "Hide", exact: true })
      .click();
    await w(p);
    await screenshot(p, "x5");
    check(
      (await p.evaluate(() => document.documentElement.dataset.theme)) ==
        "dark" &&
        (await stored(p)).showArrowLabels === false &&
        (await open(p)) == 1,
      "quick settings",
    );
    await go(p, "Settings");
    await back(p);
    check(
      (await hash(p)) == url &&
        JSON.stringify(
          (await stored(p)).rounds.find((r) => url.endsWith(r.id)).currentEnd,
        ) == c &&
        c.length > 20,
      "end kept",
    );
    await screenshot(p, "x6");
    await tapTarget(p, 0, 20);
    check(
      (await stored(p)).rounds.find((r) => url.endsWith(r.id)).currentEnd
        .positions.length == 3,
      "goes on",
    );
    // reload with the menu open
    await press(p, "Menu");
    await w(p);
    await p.reload();
    await w(p);
    check((await open(p)) == 1, "reload");
    await press(p, "Close");
    await w(p);
    check(!(await open(p)) && (await hash(p)) == url, "closes");
    // every page has it; small and wide screens
    for (const u of [
      "#new",
      "#build",
      "#arrows",
      "#arrows/" + v.singleArrows[0].arrow,
      "#bows",
      "#accessories",
      "#settings",
      "#finished",
    ]) {
      await p.goto(address + u);
      await p.waitForTimeout(120);
      check(
        (await p.getByRole("button", { name: "Menu", exact: true }).count()) ==
          1,
        "menu on " + u,
      );
    }
    const m = await openApp(
      { viewport: { width: 320, height: 480 } },
      { archeryRounds: JSON.stringify(s) },
    );
    await checkWidth(m, "320");
    await press(m, "Menu");
    await checkWidth(m, "320 menu");
    await m
      .getByRole("dialog")
      .getByRole("button", { name: "Hide", exact: true })
      .click();
    check((await stored(m)).showArrowLabels === false, "scrolls");
    await m.screenshot({ path: temp("x7.png") });
    const d = await openApp(
      { viewport: { width: 1200, height: 800 } },
      { archeryRounds: JSON.stringify(s) },
    );
    await d.goto(
      address + url.replace(/\d+$/, s.rounds.find((r) => !r.finished).id),
    );
    await w(d);
    await d.screenshot({ path: temp("x8.png") });
    await press(d, "Menu");
    await w(d);
    await d.screenshot({ path: temp("x9.png") });
  },
);
