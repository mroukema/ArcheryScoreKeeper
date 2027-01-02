require("./lib")(
  "arrow-parts",
  async ({
    check,
    openApp,
    textOf,
    press,
    follow,
    tapTarget,
    stored,
    checkWidth,
    screenshot,
    fs,
    importFile,
    temp,
    address,
  }) => {
    const p = await openApp();
    const url = (u) => p.goto(address + u).then(() => p.waitForTimeout(200));
    const pick = (l, n = 0) =>
      p
        .getByRole("button", { name: l, exact: true })
        .nth(n)
        .click()
        .then(() => p.waitForTimeout(50));
    await p
      .evaluate(() => {
        location.hash = "#arrows";
      })
      .then(() => p.waitForTimeout(150));
    const add = async (n, d, len, parts) => {
      await press(p, "Add arrows");
      await p.getByLabel("Name").fill(n);
      await p.getByLabel("Diameter in mm").fill(d);
      await p.getByLabel("Length", { exact: true }).fill(len);
      await p.waitForTimeout(50);
      for (const x of parts) await pick(x);
    };
    await add("Longbow", "8", "99", []);
    check(/from 10 to 40 in\./.test(await textOf(p)), "length range");
    await p.getByLabel("Length", { exact: true }).fill("x");
    await p.waitForTimeout(60);
    check(/Enter the length as/.test(await textOf(p)), "length not a number");
    await p.getByLabel("Length", { exact: true }).fill("28,5");
    await p.waitForTimeout(50);
    for (const x of [
      "Wood",
      "Broadhead",
      "Judo",
      "Judo",
      "Field point",
      "Feather",
    ])
      await pick(x);
    await screenshot(p, "g1");
    await checkWidth(p, "form");
    await press(p, "Save arrows");
    let s = await stored(p);
    check(
      JSON.stringify(s.arrows[0].arrow) ==
        '{"name":"Longbow","diameter":8,"length":{"amount":28.5,"unit":"in"},"spine":"","weight":null,"tipWeight":null,"shaft":"wood","tip":"fieldPoint","fletching":"feather"}',
      "stored " + JSON.stringify(s.arrows[0].arrow),
    );
    check(
      /8 mm, 28\.5 in, wood, field point, feather/.test(await textOf(p)),
      "described",
    );
    await add("Carbon", "5", "", ["Carbon fiber", "Target point", "Spin vane"]);
    await press(p, "Save arrows");
    await add("Flu", "8", "", ["Wood", "Blunt", "Flu-flu"]);
    await press(p, "Save arrows");
    await screenshot(p, "g2");
    await checkWidth(p, "list");
    await press(p, "Edit Longbow");
    check(
      (await p.getByLabel("Length", { exact: true }).inputValue()) == "28.5",
      "edit keeps length",
    );
    await press(p, "Cancel");
    // a rule for everything at once
    await url("#build");
    await p.getByLabel("Name").fill("Trad");
    await p.getByLabel("Ends", { exact: true }).fill("1");
    await p.getByLabel("Arrows per end", { exact: true }).fill("1");
    await p.getByLabel("Thinnest").fill("7");
    for (const x of [
      "Wood",
      "Fiberglass",
      "Field point",
      "Blunt",
      "Blunt",
      "Feather",
    ])
      await pick(x);
    check(!/shaft length/i.test(await textOf(p)), "no length rule");
    await screenshot(p, "g3");
    await checkWidth(p, "rules");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    s = await stored(p);
    check(
      JSON.stringify(s.formats[0].format.arrowRules) ==
        '{"minDiameter":7,"maxDiameter":null,"shafts":["wood","fiberglass"],"tips":["fieldPoint"],"fletchings":["feather"],"sameAllRound":false}',
      "rules stored",
    );
    let t = await textOf(p);
    check(
      /arrows of at least 7 mm, shaft: wood or fiberglass, tip: field point, fletching: feather/.test(
        t,
      ) && (await p.getByRole("button", { name: "Start Trad" }).count()) == 1,
      "allowed",
    );
    const not = async (a, re, n) => {
      await p.getByRole("button", { name: a }).first().click();
      await p.waitForTimeout(60);
      check(
        re.test(await textOf(p)) &&
          !(await p.getByRole("button", { name: "Start Trad" }).count()),
        n + (await textOf(p)).match(/Not with.*/),
      );
    };
    await not(
      /^Carbon,/,
      /Not with Carbon, 5 mm: too thin, carbon fiber is not allowed, target point is not allowed, spin vane is not allowed/,
      "all wrong ",
    );
    await not(
      /^Flu,/,
      /: blunt is not allowed, flu-flu is not allowed\./,
      "two wrong ",
    );
    await not(
      /^Standard,/,
      /: too thin, shaft not filled in, tip not filled in, fletching not filled in/,
      "not filled in ",
    );
    await screenshot(p, "g4");
    await checkWidth(p, "new");
    await p.getByRole("button", { name: /^Longbow,/ }).click();
    await press(p, "Start Trad");
    await p.waitForTimeout(200);
    await press(p, "Change setup");
    check(
      !(await p
        .getByRole("button", { name: /^(Carbon|Flu|Standard),/ })
        .count()),
      "only allowed ones in the round",
    );
    await screenshot(p, "g5");
    await url("#arrows");
    await press(p, "Edit Longbow");
    await pick("Blunt");
    await press(p, "Save arrows");
    s = await stored(p);
    check(
      s.rounds[0].arrow.tip == "fieldPoint" &&
        s.arrows.find((a) => a.arrow.name == "Longbow").arrow.tip == "blunt",
      "round keeps its copy",
    );
    await url("#round/" + s.rounds[0].id);
    await press(p, "Change setup");
    check(
      /This round uses Longbow, 8 mm, as it was/.test(await textOf(p)),
      "changed since",
    );
    await screenshot(p, "g6");
    // files: round trip, data from the earlier commit of this PR, unknown values
    fs.writeFileSync(temp("pa.json"), JSON.stringify(s));
    const q = await openApp();
    await importFile(q, temp("pa.json"));
    check(JSON.stringify(await stored(q)) == JSON.stringify(s), "import");
    const o = JSON.parse(JSON.stringify(s));
    for (const a of [...o.arrows.map((x) => x.arrow), o.rounds[0].arrow])
      for (const k of ["length", "shaft", "tip", "fletching"]) delete a[k];
    for (const r of [o.formats[0].format.arrowRules])
      for (const k of ["shafts", "tips", "fletchings"]) delete r[k];
    delete o.rounds[0].format;
    const before = JSON.stringify(o);
    o.rounds = [];
    fs.writeFileSync(temp("pb.json"), JSON.stringify(o));
    const r = await openApp();
    await importFile(r, temp("pb.json"));
    const n = await stored(r);
    check(
      n.arrows.length == 3 &&
        n.arrows[0].arrow.shaft === null &&
        n.formats[0].format.arrowRules.shafts.length == 0,
      "without the new fields",
    );
    for (const [k, v] of [
      ["shaft", "jelly"],
      ["length", 99],
    ]) {
      const b = JSON.parse(JSON.stringify(s));
      b.arrows[0].arrow[k] = v;
      fs.writeFileSync(temp("pc.json"), JSON.stringify(b));
      const w = await openApp();
      await importFile(w, temp("pc.json"));
      check(/could not be read/.test(await textOf(w)), "bad " + k);
    }
    const w = await openApp(
      { viewport: { width: 320, height: 640 } },
      { archeryRounds: JSON.stringify(s) },
    );
    for (const u of ["#arrows", "#new", "#build"]) {
      await w.goto(address + u);
      await w.waitForTimeout(150);
      if (u == "#arrows") {
        await press(w, "Edit Longbow");
        await screenshot(w, "g7");
      }
      await checkWidth(w, "320 " + u);
    }
  },
);
