require("./lib")(
  "presets",
  async ({
    check,
    openApp,
    textOf,
    detailsOf,
    press,
    tapTarget,
    stored,
    checkWidth,
    screenshot,
    fs,
    importFile,
    fixture,
    temp,
    address,
    withoutEmpty,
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
    const on = (p, n) =>
      p
        .getByRole("button", { name: n, exact: true })
        .getAttribute("aria-pressed")
        .then((x) => x == "true");
    const end = async (p, x = 0) => {
      await tapTarget(p, x, 0);
      await press(p, "Save end");
    };
    const ac = (id, name, kind) => ({ id, updated: 1, name, kind, notes: "" }),
      bow = (id, name, accessories) => ({
        id,
        updated: 1,
        name,
        category: null,
        drawWeight: null,
        drawLength: null,
        length: null,
        braceHeight: null,
        notes: "",
        accessories,
      });
    const st = {
      app: "ArcheryScoreKeeper",
      version: 10,
      rounds: [],
      formats: [],
      arrows: [],
      defaultArrow: null,
      bows: [bow("1", "Hoyt", ["1", "2"]), bow("2", "Spare", [])],
      defaultBow: "1",
      accessories: [
        ac("1", "Ultima", "sight"),
        ac("2", "Long rod", "stabilizer"),
        ac("3", "Puck", "weight"),
      ],
    };
    const n = await openApp();
    await url(n, "#bows");
    await press(n, "Add a bow");
    check(!/Presets/.test(await textOf(n)), "hidden without accessories");
    const p = await openApp({}, { archeryRounds: JSON.stringify(st) });
    await url(p, "#new");
    check(!/Accessories/.test(await textOf(p)), "nothing new without presets");
    // make presets
    await url(p, "#bows");
    await press(p, "Edit Hoyt");
    check(/save the accessories for each/.test(await textOf(p)), "hint");
    await press(p, "Add a preset");
    check(
      (await on(p, "Ultima")) &&
        (await on(p, "Long rod")) &&
        !(await on(p, "Puck")) &&
        /Give the preset a name/.test(await textOf(p)),
      "starts with what is on it",
    );
    await fill(p, "Name", "Full");
    await screenshot(p, "u1");
    await checkWidth(p, "form");
    await press(p, "Save preset");
    check(await on(p, "Full"), "chosen");
    await press(p, "Add a preset");
    await fill(p, "Name", "full ");
    check(/already has a preset/.test(await textOf(p)), "name taken");
    await fill(p, "Name", "Bare");
    check(
      /preset Full has the same/.test(await textOf(p)) &&
        !(await countButtons(p, "Save preset")),
      "same set",
    );
    await press(p, "Ultima");
    await press(p, "Long rod");
    await press(p, "Puck");
    await press(p, "Save preset");
    check(
      (await on(p, "Bare")) &&
        (await on(p, "Puck")) &&
        !(await on(p, "Ultima")),
      "applied",
    );
    await press(p, "Add a preset");
    await fill(p, "Name", "Woods");
    await press(p, "Puck");
    await press(p, "Add an accessory");
    await fill(p, "Name", "Short rod");
    await press(p, "Stabilizer");
    await press(p, "Save accessory");
    check(
      (await p.getByLabel("Name", { exact: true }).inputValue()) == "Woods" &&
        (await on(p, "Short rod")),
      "new accessory goes in the preset",
    );
    await press(p, "Ultima");
    await press(p, "Save preset");
    await press(p, "Full");
    check(
      (await on(p, "Long rod")) &&
        !(await on(p, "Short rod")) &&
        (await countButtons(p, "Edit preset Full")),
      "tap applies",
    );
    await screenshot(p, "u2");
    await checkWidth(p, "bow form");
    await press(p, "Save bow");
    let s = await stored(p);
    const H = () => {
      const b = s.bows.find((b) => b.name == "Hoyt");
      return {
        ...b,
        presets: b.presets
          .map((i) => s.presets.find((x) => x.id == i))
          .filter((x) => x),
      };
    };
    check(
      s.version == 16 &&
        H()
          .presets.map((x) => x.name)
          .join() == "Full,Bare,Woods" &&
        H()
          .presets.map((x) => x.accessories.length)
          .join() == "2,1,2" &&
        H().accessories.length == 2,
      "saved",
    );
    // swap on the bows page
    await screenshot(p, "u3");
    await checkWidth(p, "list");
    await press(p, "Woods");
    s = await stored(p);
    check(
      H().accessories.slice().sort().join() ==
        H().presets[2].accessories.slice().sort().join() &&
        /With Short rod, Ultima/.test(await textOf(p)),
      "swap on list",
    );
    // new round, then between ends
    await url(p, "#new");
    check(
      (await on(p, "Woods")) && /With Short rod, Ultima/.test(await textOf(p)),
      "new round shows",
    );
    await press(p, "Full");
    await screenshot(p, "u4");
    await checkWidth(p, "new");
    await press(p, "Spare");
    check(!(await countButtons(p, "Full")), "other bow has none");
    await press(p, "Hoyt");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    await end(p);
    check(
      /Bow: Hoyt, with Long rod, Ultima\n/.test(await detailsOf(p)),
      "round",
    );
    await press(p, "Change setup");
    await press(p, "Bare");
    check(
      !/You changed/.test(await textOf(p)) && (await on(p, "Bare")),
      "swapped",
    );
    await screenshot(p, "u5");
    await checkWidth(p, "setup");
    await press(p, "Done");
    await end(p, 4);
    s = await stored(p);
    const names = (r, i) =>
      r.bows[r.ends[i].bow].accessories.map((a) => a.name).join();
    let r = s.rounds[0];
    check(
      names(r, 0) == "Long rod,Ultima" &&
        names(r, 1) == "Puck" &&
        H().accessories.length == 1,
      "per end, bow follows",
    );
    await p.reload();
    await p.waitForTimeout(250);
    check(
      JSON.stringify((await stored(p)).rounds) == JSON.stringify(s.rounds),
      "reload",
    );
    // a saved end: only that end, the bow stays
    await p.getByRole("button", { name: /^Change end 1:/ }).click();
    await p.waitForTimeout(100);
    await press(p, "Change setup");
    check(await on(p, "Full"), "of that end");
    await press(p, "Woods");
    await press(p, "Save changes");
    s = await stored(p);
    r = s.rounds[0];
    check(
      names(r, 0) == "Short rod,Ultima" &&
        names(r, 1) == "Puck" &&
        H().accessories.length == 1 &&
        r.bows[r.currentEnd.bow].accessories[0].name == "Puck",
      "only that end",
    );
    // editing or deleting a preset leaves rounds alone
    const rb = JSON.stringify(s.rounds);
    await url(p, "#bows");
    await press(p, "Edit Hoyt");
    await press(p, "Edit preset Bare");
    await fill(p, "Name", "Plain");
    await press(p, "Long rod");
    await press(p, "Save preset");
    await press(p, "Woods");
    await press(p, "Edit preset Woods");
    await press(p, "Delete preset");
    await press(p, "Delete");
    await press(p, "Save bow");
    s = await stored(p);
    check(
      H()
        .presets.map((x) => x.name + x.accessories.length)
        .join() == "Full2,Plain2" && JSON.stringify(s.rounds) == rb,
      "changed, rounds not",
    );
    await press(p, "Edit Hoyt");
    await press(p, "Plain");
    await press(p, "Edit preset Plain");
    await press(p, "Long rod");
    await press(p, "Save preset");
    await press(p, "Full");
    await press(p, "Save bow");
    // a deleted accessory leaves the presets too
    await url(p, "#accessories");
    await press(p, "Edit Short rod");
    await press(p, "Delete accessory");
    await press(p, "Delete");
    // prescribed: only allowed presets
    await url(p, "#build");
    await fill(p, "Name", "Naked");
    await fill(p, "Ends", "3");
    await fill(p, "Arrows per end", "1");
    await press(p, "Sight");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    check(!(await countButtons(p, "Start Naked")), "not as it is");
    await press(p, "Plain");
    check(await countButtons(p, "Start Naked"), "one tap makes it fit");
    await press(p, "Start Naked");
    await p.waitForTimeout(200);
    await end(p);
    await press(p, "Change setup");
    check(
      (await countButtons(p, "Plain")) && !(await countButtons(p, "Full")),
      "only allowed presets",
    );
    // import, damaged, older
    s = await stored(p);
    fs.writeFileSync(temp("qa.json"), JSON.stringify(s));
    const q = await openApp();
    await importFile(q, temp("qa.json"));
    check(JSON.stringify(await stored(q)) == JSON.stringify(s), "import");
    const c = JSON.parse(JSON.stringify(s));
    c.presets[0].name = " ";
    fs.writeFileSync(temp("qb.json"), JSON.stringify(c));
    await importFile(q, temp("qb.json"));
    check(/could not be read/.test(await textOf(q)), "refused");
    const v = JSON.parse(fs.readFileSync(fixture("version-10.json"))),
      o = await openApp(
        { viewport: { width: 320, height: 700 } },
        { archeryRounds: JSON.stringify(v) },
      );
    await o
      .evaluate(() => {
        location.hash = "#settings";
      })
      .then(() => o.waitForTimeout(150));
    await press(o, "Metric");
    const w = await stored(o);
    check(
      w.version == 16 &&
        JSON.stringify(withoutEmpty(w.rounds)) == JSON.stringify(v.rounds) &&
        w.bows.every(
          (b, i) =>
            JSON.stringify({ ...b, presets: 0 }) ==
            JSON.stringify({ ...v.bows[i], presets: 0 }),
        ),
      "version 10 kept",
    );
    await url(o, "#bows");
    await press(o, "Edit Hoyt");
    await press(o, "Add a preset");
    await fill(o, "Name", "HOYT FORMULA XI WOOD");
    const free = await o.getByRole("button", { name: "Save preset" }).count();
    await checkWidth(o, "narrow preset");
    if (free) {
      await press(o, "Save preset");
      await checkWidth(o, "narrow form");
      await press(o, "Save bow");
      await checkWidth(o, "narrow list");
    }
    check(free, "narrow saved");
  },
);
