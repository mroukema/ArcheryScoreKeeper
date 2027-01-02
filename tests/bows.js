require("./lib")(
  "bows",
  async ({
    check,
    openApp,
    textOf,
    detailsOf,
    press,
    follow,
    tapTarget,
    stored,
    checkWidth,
    screenshot,
    fs,
    importFile,
    fixture,
    temp,
    address,
  }) => {
    const url = (p, u) =>
      p
        .goto("about:blank")
        .then(() => p.goto(address + u))
        .then(() => p.waitForTimeout(250));
    const fill = async (p, l, v) => {
      await p.getByLabel(l, { exact: true }).fill(v);
      await p.waitForTimeout(60);
    };
    const countButtons = (p, n) =>
      p.getByRole("button", { name: n, exact: true }).count();
    const end = async (p, x = 0) => {
      await tapTarget(p, x, 0);
      await press(p, "Save end");
    };
    // without bows nothing is in the way
    const p = await openApp();
    check(/Bows[\s\S]*Keep track of which bow/.test(await textOf(p)), "home");
    await url(p, "#new");
    check(!/\bBow\b/.test(await textOf(p)), "new without bows");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    await press(p, "Change setup");
    check(
      !(await countButtons(p, "No bow")) && !/Bow:/.test(await detailsOf(p)),
      "round without bows",
    );
    await press(p, "Done");
    await end(p);
    let s = await stored(p);
    check(
      s.version == 14 &&
        s.rounds[0].bows.length == 0 &&
        !("bow" in s.rounds[0].ends[0]) &&
        !("bow" in s.rounds[0].currentEnd),
      "stored without bow",
    );
    const oldRound = s.rounds[0].id;
    // add bows
    await url(p, "#bows");
    await screenshot(p, "p1");
    await press(p, "Add a bow");
    check(/Give the bow a name/.test(await textOf(p)), "name needed");
    await fill(p, "Name", "Hoyt");
    await press(p, "Recurve");
    await fill(p, "Draw weight", "400");
    check(
      /from 5 to 150 lb/.test(await textOf(p)) &&
        !(await countButtons(p, "Save bow")),
      "range",
    );
    await fill(p, "Draw weight", "38,5");
    await fill(p, "Draw length", "28.5");
    await fill(p, "Bow length", "68");
    await fill(p, "Notes and history", "New string in May");
    await screenshot(p, "p2");
    await checkWidth(p, "form");
    await p.evaluate(() => {
      const x = [...document.querySelectorAll("[role=button]")].find(
        (e) => e.innerText == "Save bow",
      );
      x.click();
      x.click();
    });
    await p.waitForTimeout(150);
    s = await stored(p);
    const hoyt = s.bows[0].id;
    check(
      s.bows.length == 1 &&
        s.defaultBow == hoyt &&
        s.bows[0].category == "recurve" &&
        s.bows[0].drawWeight.amount == 38.5 &&
        s.bows[0].drawWeight.unit == "lb" &&
        s.bows[0].length.unit == "in" &&
        s.bows[0].notes == "New string in May",
      "saved once, default " + JSON.stringify(s.bows),
    );
    check(
      /Hoyt\n+recurve, 38\.5 lb, draw length 28\.5 in, length 68 in/.test(
        await textOf(p),
      ),
      "described",
    );
    // custom category from the bow form; the bow form continues
    await press(p, "Add a bow");
    await fill(p, "Name", "Magyar");
    await press(p, "Add a category");
    await fill(p, "Name", "recurve");
    check(/already is a category/.test(await textOf(p)), "duplicate");
    await fill(p, "Name", "Hungarian");
    await press(p, "Horsebow");
    await press(p, "Traditional");
    await screenshot(p, "p3");
    await checkWidth(p, "category");
    await press(p, "Save category");
    check(
      (await p.getByLabel("Name", { exact: true }).inputValue()) == "Magyar" &&
        (await p
          .getByRole("button", { name: "Hungarian", exact: true })
          .getAttribute("aria-pressed")) == "true",
      "form continues",
    );
    await press(p, "kg");
    await fill(p, "Draw weight", "20");
    await press(p, "Save bow");
    await press(p, "Add a bow");
    await fill(p, "Name", "Plain");
    await press(p, "Save bow");
    s = await stored(p);
    check(
      s.bows.length == 3 &&
        s.defaultBow == hoyt &&
        s.bowCategories[0].type.countsAs.join() == "horsebow,traditional",
      "three",
    );
    await screenshot(p, "p4");
    await checkWidth(p, "list");
    const id = (n) => s.bows.find((b) => b.name == n).id;
    // free shoot: switch between ends
    await url(p, "#new");
    await screenshot(p, "p5");
    await checkWidth(p, "new");
    await press(p, "Magyar");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    check(
      /Bow: Magyar, hungarian, 20 kg/.test(await detailsOf(p)),
      "chosen bow",
    );
    await end(p);
    check(!/\nMagyar\n/.test(await textOf(p)), "one bow not repeated");
    await press(p, "Change setup");
    await screenshot(p, "p6");
    await checkWidth(p, "setup");
    await press(p, "Hoyt");
    await press(p, "Done");
    await end(p, 5);
    let t = await detailsOf(p);
    check(
      /Bow: Magyar, hungarian, 20 kg\n+Bow: Hoyt, recurve, 38\.5 lb/.test(t) &&
        /\nMagyar\n/.test(t) &&
        /\nHoyt\n/.test(t),
      "per end",
    );
    await press(p, "Change setup");
    await press(p, "No bow");
    await press(p, "Done");
    await end(p, 9);
    check(/\nNo bow\n/.test(await textOf(p)), "no bow shown");
    await screenshot(p, "p7");
    await checkWidth(p, "round");
    const last = () => s.rounds.find((r) => r.id != oldRound && !r.format);
    s = await stored(p);
    let r = last();
    check(
      r.bows.length == 2 &&
        r.bows[r.ends[0].bow].name == "Magyar" &&
        r.bows[r.ends[1].bow].name == "Hoyt" &&
        !("bow" in r.ends[2]) &&
        !("notes" in r.bows[0]),
      "stored per end",
    );
    // survives reload, editing an end keeps its bow and can change only that one
    await p.reload();
    await p.waitForTimeout(250);
    await p.getByRole("button", { name: /^Change end 1:/ }).click();
    await p.waitForTimeout(100);
    await press(p, "Save changes");
    check(
      JSON.stringify(
        ((r = last((s = await stored(p)))), r.ends.map((e) => e.bow)),
      ) == "[0,1,null]" || r.bows[r.ends[0].bow].name == "Magyar",
      "edit keeps bow",
    );
    await p.getByRole("button", { name: /^Change end 2:/ }).click();
    await p.waitForTimeout(100);
    await press(p, "Change setup");
    check(
      (await p
        .getByRole("button", { name: "Hoyt", exact: true })
        .getAttribute("aria-pressed")) == "true" &&
        /only for the end you are editing/.test(await textOf(p)),
      "bow of the end",
    );
    await press(p, "Plain");
    await press(p, "Save changes");
    s = await stored(p);
    r = last();
    check(
      r.bows[r.ends[1].bow].name == "Plain" && !("bow" in r.currentEnd),
      "only that end",
    );
    await p.getByRole("button", { name: /^Change end 2:/ }).click();
    await p.waitForTimeout(100);
    await press(p, "Change setup");
    await press(p, "Hoyt");
    await press(p, "Cancel");
    s = await stored(p);
    r = last();
    check(r.bows[r.ends[1].bow].name == "Plain", "cancelled");
    await press(p, "Change setup");
    await press(p, "Hoyt");
    await press(p, "Use Hoyt for earlier ends too");
    s = await stored(p);
    r = last();
    check(
      r.bows.length == 1 &&
        r.ends.every((e) => e.bow === 0) &&
        r.currentEnd.bow === 0,
      "for all",
    );
    // renamed everywhere, weight as shot; category renamed everywhere
    await url(p, "#bows");
    await press(p, "Edit Hoyt");
    await fill(p, "Name", "Hoyt X");
    await fill(p, "Draw weight", "42");
    await press(p, "Save bow");
    s = await stored(p);
    r = last();
    check(
      r.bows[0].name == "Hoyt X" &&
        r.bows[0].drawWeight.amount == 38.5 &&
        s.defaultBow == hoyt,
      "rename",
    );
    // rules
    await url(p, "#build");
    await fill(p, "Name", "Trad");
    await fill(p, "Ends", "2");
    await fill(p, "Arrows per end", "1");
    await press(p, "Traditional");
    await fill(p, "Lowest", "50");
    await fill(p, "Highest", "40");
    check(
      /lowest draw weight cannot be more/.test(await textOf(p)) &&
        !(await countButtons(p, "Save prescribed round")),
      "order",
    );
    await fill(p, "Lowest", "");
    await fill(p, "Highest", "45");
    await screenshot(p, "p8");
    await checkWidth(p, "rules");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    t = await textOf(p);
    check(
      /bow: traditional · draw weight up to 45 lb|bow: traditional.*draw weight up to 45 lb/.test(
        t,
      ) &&
        /Not with Hoyt X, recurve, 42 lb: recurve is not allowed\. Choose another bow/.test(
          t,
        ) &&
        !(await countButtons(p, "Start Trad")),
      "not with recurve " + t.match(/Trad[\s\S]{0,200}/),
    );
    await screenshot(p, "p9");
    await press(p, "No bow");
    check(
      /Choose the bow you shoot it with first/.test(await textOf(p)) &&
        !(await countButtons(p, "Start Trad")),
      "bow needed",
    );
    await press(p, "Plain");
    check(
      /category not filled in, draw weight not filled in/.test(await textOf(p)),
      "not filled in",
    );
    await press(p, "Magyar");
    check(await countButtons(p, "Start Trad"), "counts as, 20 kg = 44.1 lb");
    await press(p, "Start Trad");
    await p.waitForTimeout(200);
    await end(p);
    await press(p, "Change setup");
    check(
      (await countButtons(p, "Magyar")) &&
        !(await countButtons(p, "Hoyt X")) &&
        !(await countButtons(p, "No bow")),
      "only allowed",
    );
    await press(p, "Done");
    await end(p, 3);
    await press(p, "Finish round");
    check(/Bow: Magyar/.test(await detailsOf(p)), "finished");
    s = await stored(p);
    const pr = s.rounds.find((x) => x.format);
    check(
      pr.format.bowRules.maxDrawWeight.amount == 45 && pr.ends.length == 2,
      "rules in round",
    );
    // kg limit just under the same bow
    await url(p, "#new");
    await follow(p, "Edit Trad");
    check(
      (await p.getByLabel("Highest", { exact: true }).inputValue()) == "45",
      "edit shows rules",
    );
    await p.getByRole("button", { name: "kg", exact: true }).click();
    await fill(p, "Highest", "19.9");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    await press(p, "Magyar");
    check(/draw weight too high/.test(await textOf(p)), "kg limit");
    await follow(p, "Edit Trad");
    await fill(p, "Highest", "");
    await fill(p, "Lowest", "20");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    await press(p, "Magyar");
    check(await countButtons(p, "Start Trad"), "exact limit");
    // a prescribed round without bow rules: one bow for all ends
    await press(p, "Plain");
    const n = await p
      .getByRole("button", { name: /^Start (?!free|Trad)/ })
      .first()
      .getAttribute("aria-label")
      .catch(() => null);
    await p
      .getByRole("button", { name: /^Start (?!free|Trad)/ })
      .first()
      .click();
    await p.waitForTimeout(200);
    await press(p, "Change setup");
    await press(p, "Hoyt X");
    check(
      /for the whole round/.test(await textOf(p)) &&
        /Bow: Hoyt X, recurve, 42 lb\n/.test(await detailsOf(p)),
      "whole round",
    );
    // category edit and delete
    await url(p, "#bows");
    await press(p, "Edit Hungarian");
    await fill(p, "Name", "Magyar horsebow");
    await press(p, "Save category");
    s = await stored(p);
    check(
      s.bows.find((b) => b.name == "Magyar").category.name ==
        "Magyar horsebow" &&
        s.rounds.some((x) =>
          x.bows.some(
            (b) => b.category && b.category.name == "Magyar horsebow",
          ),
        ) &&
        s.bowCategories.length == 1,
      "category renamed",
    );
    await press(p, "Edit Magyar horsebow");
    await press(p, "Delete category");
    await press(p, "Delete");
    s = await stored(p);
    check(
      !s.bowCategories.length &&
        s.bows.find((b) => b.name == "Magyar").category.name ==
          "Magyar horsebow",
      "category deleted, bow keeps it",
    );
    // export, import
    fs.writeFileSync(temp("wa.json"), JSON.stringify(s));
    const q = await openApp();
    await importFile(q, temp("wa.json"));
    check(
      /3 bows added/.test(await textOf(q)) &&
        JSON.stringify(await stored(q)) == JSON.stringify(s),
      "import same",
    );
    await importFile(q, temp("wa.json"));
    check(/3 bows already here/.test(await textOf(q)), "again");
    const bad = async (m, f) => {
      const c = JSON.parse(JSON.stringify(s));
      f(c);
      fs.writeFileSync(temp("wb.json"), JSON.stringify(c));
      await importFile(q, temp("wb.json"));
      check(/could not be read/.test(await textOf(q)), "refused " + m);
    };
    await bad(
      "index",
      (c) => (c.rounds.find((x) => x.bows.length).ends[0].bow = 9),
    );
    await bad(
      "negative",
      (c) => (c.rounds.find((x) => x.bows.length).ends[0].bow = -1),
    );
    await bad(
      "weight",
      (c) => (c.bows[0].drawWeight = { amount: 900, unit: "lb" }),
    );
    await bad(
      "unit",
      (c) => (c.bows[0].drawWeight = { amount: 30, unit: "in" }),
    );
    await bad("name", (c) => (c.bows[0].name = " "));
    // delete a bow: the round keeps it
    await press(p, "Edit Hoyt X");
    await press(p, "Delete bow");
    await screenshot(p, "pa");
    await press(p, "Delete");
    s = await stored(p);
    check(
      s.bows.length == 2 &&
        s.defaultBow === null &&
        s.rounds.some((x) => x.bows.some((b) => b.name == "Hoyt X")),
      "deleted",
    );
    r = last();
    await url(p, "#round/" + r.id);
    await press(p, "Change setup");
    check(
      /This uses Hoyt X, recurve, 38\.5 lb, as it was/.test(await textOf(p)),
      "deleted one still used",
    );
    await press(p, "Done");
    await end(p, 1);
    s = await stored(p);
    r = last();
    check(r.bows[r.ends[3].bow].name == "Hoyt X", "and kept");
    await url(p, "#");
    check(/Bows\n+2 bows/.test(await textOf(p)), "home count");
    // metric start, old files
    const m = await openApp({ viewport: { width: 320, height: 700 } });
    await m
      .evaluate(() => {
        location.hash = "#settings";
      })
      .then(() => m.waitForTimeout(150));
    await press(m, "Metric");
    await url(m, "#bows");
    await press(m, "Add a bow");
    for (const u of ["kg", "cm"])
      check(
        (await m
          .getByRole("button", { name: u, exact: true })
          .first()
          .getAttribute("aria-pressed")) == "true",
        "metric " + u,
      );
    await fill(m, "Name", "HOYT FORMULA XI WOOD");
    await fill(m, "Draw weight", "18.14");
    await fill(m, "Draw length", "72.39");
    await checkWidth(m, "narrow form");
    await press(m, "Save bow");
    await checkWidth(m, "narrow list");
    await url(m, "#new");
    await checkWidth(m, "narrow new");
    await url(m, "#build");
    await checkWidth(m, "narrow build");
    await screenshot(m, "pb");
    await url(m, "#new");
    await press(m, "Start free shoot");
    await m.waitForTimeout(200);
    await end(m);
    await press(m, "Change setup");
    await press(m, "No bow");
    await press(m, "Done");
    await end(m, 3);
    await checkWidth(m, "narrow round");
    await screenshot(m, "pc");
    const o = await openApp(
      {},
      { archeryRounds: fs.readFileSync(fixture("version-9.json"), "utf8") },
    );
    check(!(await o.getByText("could not be read").count()), "version 9 opens");
    await o
      .evaluate(() => {
        location.hash = "#settings";
      })
      .then(() => o.waitForTimeout(150));
    await press(o, "Metric");
    const v = JSON.parse(fs.readFileSync(fixture("version-9.json"))),
      w = await stored(o);
    check(
      w.version == 14 &&
        w.rounds.length == v.rounds.length &&
        w.bows.length == 0 &&
        JSON.stringify(w.rounds.map((x) => x.ends)) ==
          JSON.stringify(v.rounds.map((x) => x.ends)),
      "version 9 kept",
    );
  },
);
