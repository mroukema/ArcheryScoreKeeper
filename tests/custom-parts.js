require("./lib")(
  "custom-parts",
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
    fixture,
    temp,
    address,
  }) => {
    const p = await openApp();
    const url = (u, q = p) =>
      q.goto(address + u).then(() => q.waitForTimeout(200));
    const pick = (l, q = p) =>
      q
        .getByRole("button", { name: l, exact: true })
        .first()
        .click()
        .then(() => q.waitForTimeout(60));
    const fill = (l, v, q = p) =>
      q
        .getByLabel(l, { exact: true })
        .fill(v)
        .then(() => q.waitForTimeout(50));
    await url("#arrows");
    await pick("Add arrows");
    await fill("Name", "Yumi");
    await fill("Diameter in mm", "8");
    await pick("cm");
    await fill("Length", "24");
    check(/from 25 to 102 cm\./.test(await textOf(p)), "cm range");
    await fill("Length", "95,5");
    // type added from the arrow form, which keeps what was typed
    await pick("Add a type of shaft");
    await fill("Name", "  Carbon   Fiber ");
    check(/already is a type/.test(await textOf(p)), "name taken");
    await fill("Name", "A name of over 20 characters");
    check(/up to 20/.test(await textOf(p)), "too long");
    await fill("Name", "Bamboo");
    check(
      /Only rounds that ask for this name/.test(await textOf(p)),
      "own label only",
    );
    await pick("Wood");
    await pick("Fiberglass");
    await pick("Fiberglass");
    check(
      /Rounds that allow wood will accept it too/.test(await textOf(p)),
      "counts as",
    );
    await screenshot(p, "h1");
    await checkWidth(p, "type form");
    await p.evaluate(() => {
      const x = [...document.querySelectorAll("[role=button]")].find(
        (e) => e.innerText == "Save type",
      );
      x.click();
      x.click();
    });
    await p.waitForTimeout(150);
    check(
      (await p.getByLabel("Diameter in mm").inputValue()) == "8" &&
        (await p
          .getByRole("button", { name: "Bamboo" })
          .getAttribute("aria-pressed")) == "true",
      "back in form with the type chosen",
    );
    await screenshot(p, "h2");
    await checkWidth(p, "arrow form");
    await pick("Feather");
    await pick("Save arrows");
    let s = await stored(p);
    check(
      JSON.stringify(s.arrows[0].arrow) ==
        '{"name":"Yumi","diameter":8,"length":{"amount":95.5,"unit":"cm"},"spine":"","weight":null,"tipWeight":null,"shaft":{"name":"Bamboo","countsAs":["wood"]},"tip":null,"fletching":"feather"}' &&
        s.arrowParts.length == 1,
      "stored " + JSON.stringify(s.arrows[0]),
    );
    check(
      /8 mm, 95\.5 cm, bamboo, feather/.test(await textOf(p)) &&
        /Shaft, also counts as wood/.test(await textOf(p)),
      "listed",
    );
    // own label only, added from the list; same name for another part is fine
    await pick("Add a type");
    await pick("Tip");
    await fill("Name", "Bamboo");
    await pick("Save type");
    await pick("Add a type");
    await fill("Name", "Reed");
    await pick("Save type");
    await pick("Add a type");
    await fill("Name", "Cane");
    await pick("Bamboo");
    await pick("Save type");
    await screenshot(p, "h3");
    await checkWidth(p, "list");
    s = await stored(p);
    check(
      s.arrowParts.length == 4 &&
        /Cane\n\n?Shaft, also counts as bamboo/.test(await textOf(p)) &&
        /Reed\n\n?Shaft, matches only its own name/.test(await textOf(p)),
      "four types",
    );
    const arrow = async (n, t) => {
      await pick("Add arrows");
      await fill("Name", n);
      await fill("Diameter in mm", "8");
      if (t) await pick(t);
      await pick("Save arrows");
    };
    await arrow("R", "Reed");
    await arrow("C", "Cane");
    await arrow("W", "Wood");
    const build = async (n, t) => {
      await url("#build");
      await fill("Name", n);
      await fill("Ends", "1");
      await fill("Arrows per end", "1");
      for (const x of t) await pick(x);
      await pick("Save prescribed round");
      await p.waitForTimeout(150);
    };
    await build("Woodies", ["Wood"]);
    await build("Bams", ["Bamboo"]);
    await build("Reeds", ["Reed"]);
    const can = async () => {
      const g = {};
      for (const a of ["Yumi", "R", "C", "W", "Standard"]) {
        await p
          .getByRole("button", { name: new RegExp("^" + a + ", ") })
          .first()
          .click();
        await p.waitForTimeout(60);
        g[a] = (
          await Promise.all(
            ["Woodies", "Bams", "Reeds"].map((f) =>
              p.getByRole("button", { name: "Start " + f }).count(),
            ),
          )
        ).join("");
      }
      return JSON.stringify(g);
    };
    let g = await can();
    check(
      g == '{"Yumi":"110","R":"001","C":"010","W":"100","Standard":"000"}',
      "matching " + g,
    );
    await screenshot(p, "h4");
    // running round, then rename and change what it counts as
    await p.getByRole("button", { name: /^Yumi/ }).click();
    await press(p, "Start Bams");
    await p.waitForTimeout(200);
    await tapTarget(p, 0, 0);
    await url("#arrows");
    await p.getByRole("button", { name: "Edit Bamboo" }).first().click();
    await p.waitForTimeout(60);
    if (!/Edit shaft type/.test(await textOf(p))) {
      await pick("Cancel");
      await p.getByRole("button", { name: "Edit Bamboo" }).nth(1).click();
      await p.waitForTimeout(60);
    }
    await fill("Name", "Bamboo cane");
    await pick("Wood");
    await pick("Save type");
    s = await stored(p);
    const j = JSON.stringify(s);
    check(
      s.arrowParts.length == 4 &&
        (j.match(/"name":"Bamboo"/g) || []).length == 1 &&
        s.arrows[0].arrow.shaft.name == "Bamboo cane" &&
        s.rounds[0].arrow.shaft.name == "Bamboo cane" &&
        s.rounds[0].format.arrowRules.shafts[0].name == "Bamboo cane" &&
        s.rounds[0].currentEnd.positions.length == 1 &&
        j.includes('"countsAs":["custom:bamboo cane"]'),
      "renamed everywhere",
    );
    await url("#new");
    g = await can();
    check(
      g == '{"Yumi":"010","R":"001","C":"010","W":"100","Standard":"000"}',
      "matching after change " + g,
    );
    // files: round trip, other device with own Reed, earlier commit, bad data
    fs.writeFileSync(temp("ca.json"), j);
    const q = await openApp();
    await importFile(q, temp("ca.json"));
    check(
      JSON.stringify(await stored(q)) == j &&
        /4 arrow parts added/.test(await textOf(q)),
      "import",
    );
    const w = await openApp();
    await url("#arrows", w);
    await pick("Add a type", w);
    await fill("Name", "reed", w);
    await pick("Wood", w);
    await pick("Save type", w);
    await pick("Add arrows", w);
    await fill("Name", "Mine", w);
    await fill("Diameter in mm", "7", w);
    await pick("reed", w);
    await pick("Save arrows", w);
    await url("", w);
    await importFile(w, temp("ca.json"));
    const n = await stored(w);
    check(
      n.arrowParts.length == 4 &&
        n.arrows.every(
          (a) =>
            !/reed/i.test(JSON.stringify(a.arrow.shaft)) ||
            a.arrow.shaft.countsAs[0] == "wood",
        ) &&
        /1 arrow part already here|arrow part already here/.test(
          await textOf(w),
        ),
      "same name is the same type " + (await textOf(w)).match(/Import done.*/),
    );
    await url("#new", w);
    await w.getByRole("button", { name: /^Mine/ }).click();
    await w.waitForTimeout(60);
    check(
      (await w.getByRole("button", { name: "Start Reeds" }).count()) == 1,
      "own type fits an imported round",
    );
    const o = await openApp();
    await importFile(o, fixture("custom-parts.json"));
    const os = await stored(o);
    check(
      os.arrows.some(
        (a) =>
          a.arrow.length &&
          a.arrow.length.unit == "in" &&
          a.arrow.length.amount == 28.5,
      ) && os.arrowParts.length == 0,
      "data of the earlier commit",
    );
    for (const [k, f] of [
      ["part", (b) => (b.arrowParts[0].part = "nock")],
      [
        "counts as",
        (b) => (b.arrowParts[0].type = { name: "x", countsAs: ["jelly"] }),
      ],
      ["unit", (b) => (b.arrows[0].arrow.length = { amount: 30, unit: "ft" })],
    ]) {
      const b = JSON.parse(j);
      f(b);
      fs.writeFileSync(temp("cb.json"), JSON.stringify(b));
      const x = await openApp();
      await importFile(x, temp("cb.json"));
      check(/could not be read/.test(await textOf(x)), "bad " + k);
    }
    // delete: what uses it keeps it
    await url("#arrows");
    await pick("Edit Reed");
    await pick("Delete type");
    await pick("Delete");
    s = await stored(p);
    check(
      s.arrowParts.length == 3 &&
        s.arrows.some((a) => a.arrow.shaft && a.arrow.shaft.name == "Reed"),
      "deleted",
    );
    await pick("Edit R");
    check(
      (await p
        .getByRole("button", { name: "Reed", exact: true })
        .getAttribute("aria-pressed")) == "true",
      "still shown on the arrow",
    );
    await url("#new");
    g = await can();
    check(/"R":"001"/.test(g), "still matches");
    await follow(p, "Edit Reeds");
    check(
      (await p
        .getByRole("button", { name: "Reed", exact: true })
        .getAttribute("aria-pressed")) == "true",
      "still shown in the rules",
    );
    const m = await openApp(
      { viewport: { width: 320, height: 640 } },
      { archeryRounds: j },
    );
    for (const u of ["#arrows", "#new", "#build"]) {
      await url(u, m);
      await checkWidth(m, "320 " + u);
      if (u == "#arrows") {
        await screenshot(m, "h5");
        await pick("Add arrows", m);
        await checkWidth(m, "320 arrow form");
        await pick("Add a type of tip", m);
        await checkWidth(m, "320 type form");
      }
    }
  },
);
