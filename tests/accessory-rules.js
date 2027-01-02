require("./lib")(
  "accessory-rules",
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
    const ac = (id, name, kind) => ({ id, updated: 1, name, kind, notes: "" }),
      bow = (id, name, accessories) => ({
        id,
        updated: 1,
        name,
        category: null,
        drawWeight: null,
        drawLength: null,
        length: null,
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
      bows: [
        bow("1", "Full", ["1", "2"]),
        bow("2", "Bare", ["3"]),
        bow("3", "Untyped", ["4"]),
        bow("4", "Empty", []),
      ],
      defaultBow: "1",
      accessories: [
        ac("1", "Ultima", "sight"),
        ac("2", "Long rod", "stabilizer"),
        ac("3", "Puck", "weight"),
        ac("4", "Thing", null),
      ],
    };
    const p = await openApp({}, { archeryRounds: JSON.stringify(st) });
    await url(p, "#build");
    await fill(p, "Name", "Naked");
    await fill(p, "Ends", "3");
    await fill(p, "Arrows per end", "1");
    for (const k of ["Stabilizer", "Clicker", "Sight", "Clicker"])
      await press(p, k);
    await screenshot(p, "r1");
    await checkWidth(p, "form");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    let s = await stored(p);
    check(
      s.formats[0].format.bowRules.forbiddenAccessories.join() ==
        "stabilizer,sight",
      "stored",
    );
    let t = await textOf(p);
    check(
      /not allowed on the bow: stabilizer or sight/.test(t) &&
        /Not with Full: Ultima \(sight\) is not allowed, Long rod \(stabilizer\) is not allowed\. Choose another/.test(
          t.replace(
            "Long rod (stabilizer) is not allowed, Ultima (sight) is not allowed",
            "Ultima (sight) is not allowed, Long rod (stabilizer) is not allowed",
          ),
        ) &&
        !(await countButtons(p, "Start Naked")),
      "refused " + t.match(/Not with.*/),
    );
    await screenshot(p, "r2");
    await checkWidth(p, "new");
    await press(p, "No bow");
    check(!(await countButtons(p, "Start Naked")), "needs a bow");
    await press(p, "Untyped");
    check(
      /type of Thing not filled in/.test(await textOf(p)) &&
        !(await countButtons(p, "Start Naked")),
      "untyped",
    );
    await press(p, "Empty");
    check(await countButtons(p, "Start Naked"), "nothing attached");
    await press(p, "Bare");
    await press(p, "Start Naked");
    await p.waitForTimeout(200);
    await tapTarget(p, 0, 0);
    await press(p, "Save end");
    await press(p, "Change setup");
    check(
      (await countButtons(p, "Empty")) &&
        !(await countButtons(p, "Full")) &&
        !(await countButtons(p, "Untyped")) &&
        !(await countButtons(p, "No bow")),
      "only allowed ones",
    );
    const rid = (await stored(p)).rounds[0].id;
    // a sight put on during the round cannot be used in it
    await url(p, "#bows");
    await press(p, "Edit Bare");
    await press(p, "Ultima");
    await press(p, "Save bow");
    await url(p, "#round/" + rid);
    await press(p, "Change setup");
    check(
      !(await countButtons(p, "Use Bare as it is now")) &&
        /This uses Bare, with Puck, as it was/.test(await textOf(p)),
      "not taken into the round",
    );
    await press(p, "Done");
    await tapTarget(p, 3, 0);
    await press(p, "Save end");
    s = await stored(p);
    check(
      s.rounds[0].bows.length == 1 &&
        s.rounds[0].bows[0].accessories.length == 1,
      "goes on as it was",
    );
    // fixing the type allows it; edit the rule
    await url(p, "#accessories");
    await press(p, "Edit Thing");
    await press(p, "Add a type");
    await fill(p, "Name", "sight");
    check(/already is a type/.test(await textOf(p)), "duplicate");
    await fill(p, "Name", "Tassel");
    check(
      /Only rounds that rule out this name/.test(await textOf(p)),
      "own name only",
    );
    await screenshot(p, "r3");
    await press(p, "Save type");
    check(
      (await p.getByLabel("Name", { exact: true }).inputValue()) == "Thing" &&
        (await p
          .getByRole("button", { name: "Tassel", exact: true })
          .getAttribute("aria-pressed")) == "true",
      "form continues",
    );
    await press(p, "Save accessory");
    s = await stored(p);
    check(
      s.accessoryTypes[0].type.name == "Tassel" &&
        !s.bowCategories.length &&
        s.accessories.find((a) => a.name == "Thing").kind.name == "Tassel",
      "type stored",
    );
    await url(p, "#new");
    await press(p, "Untyped");
    check(await countButtons(p, "Start Naked"), "typed now");
    await follow(p, "Edit Naked");
    check(
      (await p
        .getByRole("button", { name: "Sight", exact: true })
        .getAttribute("aria-pressed")) == "true",
      "edit shows rules",
    );
    await press(p, "Tassel");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    await press(p, "Untyped");
    check(
      /Thing \(tassel\) is not allowed/.test(await textOf(p)),
      "own type ruled out",
    );
    // counts as: a type that counts as a sight is refused with sights. Rename reaches accessories and rules, not rounds
    await follow(p, "Edit Naked");
    await press(p, "Tassel");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    await press(p, "Untyped");
    check(await countButtons(p, "Start Naked"), "fine again");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    await tapTarget(p, 0, 0);
    await press(p, "Save end");
    s = await stored(p);
    const rb = JSON.stringify(s.rounds.map((r) => r.bows));
    await url(p, "#accessories");
    await press(p, "Edit Tassel");
    await fill(p, "Name", "Scope");
    await press(p, "Sight");
    check(
      /Rounds that do not allow sight will refuse it too/.test(await textOf(p)),
      "explains",
    );
    await checkWidth(p, "type form");
    await press(p, "Save type");
    await screenshot(p, "r4");
    await checkWidth(p, "types");
    s = await stored(p);
    check(
      s.accessoryTypes.length == 1 &&
        s.accessories.find((a) => a.name == "Thing").kind.name == "Scope" &&
        JSON.stringify(s.rounds.map((r) => r.bows)) == rb,
      "rounds untouched",
    );
    await url(p, "#new");
    await press(p, "Untyped");
    check(
      /Thing \(scope\) is not allowed/.test(await textOf(p)) &&
        !(await countButtons(p, "Start Naked")),
      "counts as sight",
    );
    await url(p, "#accessories");
    await press(p, "Edit Scope");
    await press(p, "Delete type");
    await press(p, "Delete");
    s = await stored(p);
    check(
      !s.accessoryTypes.length &&
        s.accessories.find((a) => a.name == "Thing").kind.name == "Scope",
      "deleted, accessory keeps it",
    );
    await press(p, "Add an accessory type");
    await fill(p, "Name", "Silencer");
    await press(p, "Save type");
    s = await stored(p);
    fs.writeFileSync(temp("ya.json"), JSON.stringify(s));
    const q = await openApp();
    await importFile(q, temp("ya.json"));
    check(
      JSON.stringify(await stored(q)) == JSON.stringify(s) &&
        /1 accessory type added/.test(await textOf(q)),
      "import",
    );
    const c = JSON.parse(JSON.stringify(s));
    delete c.formats[0].format.bowRules.forbiddenAccessories;
    const o = await openApp(
      { viewport: { width: 320, height: 700 } },
      { archeryRounds: JSON.stringify(c) },
    );
    await url(o, "#new");
    check(await countButtons(o, "Start Naked"), "without the field");
    await url(o, "#build");
    await checkWidth(o, "narrow");
  },
);
