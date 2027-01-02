require("./lib")(
  "accessories-page",
  async ({
    check,
    openApp,
    textOf: rawText,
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
    withoutEmpty,
  }) => {
    const textOf = async (p) => (await rawText(p)).replace(/\n+/g, "\n");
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
    // nothing yet
    const n = await openApp();
    check(
      /Accessories\nSights, stabilizers and more for your bows/.test(
        await textOf(n),
      ),
      "home card",
    );
    await screenshot(n, "w0");
    await url(n, "#accessories");
    check(
      /^‹ Home\nMenu\nYour accessories/.test(await textOf(n)) &&
        !/Your bows|Presets/.test(await textOf(n)),
      "page",
    );
    await press(n, "Add an accessory");
    await fill(n, "Name", "Ultima");
    await press(n, "Sight");
    await press(n, "Save accessory");
    check(
      /Your accessories/.test(await textOf(n)) &&
        (await countButtons(n, "Edit Ultima")),
      "added, stays here",
    );
    await press(n, "Add a preset");
    check(/When you have added a bow/.test(await textOf(n)), "no bows yet");
    await fill(n, "Name", "Full");
    await press(n, "Ultima");
    await press(n, "Save preset");
    check(
      /Full\nWith Ultima\nNot for any bow yet/.test(await textOf(n)),
      "without a bow",
    );
    await url(n, "#bows");
    check(
      !/Ultima|accessory type/.test(await textOf(n)) &&
        (await countButtons(n, "Add a category")),
      "bows page has only bows",
    );
    // version 11: presets of each bow become presets of their own
    const old = JSON.parse(fs.readFileSync(fixture("version-11.json"))),
      p = await openApp({}, { archeryRounds: JSON.stringify(old) });
    check(
      /Accessories\n\d+ accessories, 2 presets/.test(await textOf(p)),
      "counts",
    );
    await url(p, "#accessories");
    const both = old.bows[0].presets;
    await press(p, "Edit preset " + both[0].name);
    check((await on(p, "Hoyt")) && !(await on(p, "Spare")), "its bow");
    await press(p, "Spare");
    await screenshot(p, "w1");
    await checkWidth(p, "form");
    await press(p, "Save preset");
    check(
      new RegExp(both[0].name + "\\nWith .*\\nFor Hoyt, Spare").test(
        await textOf(p),
      ),
      "for both",
    );
    await screenshot(p, "w2");
    await checkWidth(p, "page");
    let s = await stored(p);
    const H = () => s.bows.find((b) => b.name == "Hoyt"),
      S = () => s.bows.find((b) => b.name == "Spare"),
      P = (x) => s.presets.find((q) => q.name == x);
    check(
      s.version == 16 &&
        s.presets.length == 2 &&
        s.presets.every(
          (x) =>
            JSON.stringify(x.accessories) ==
            JSON.stringify(both.find((y) => y.name == x.name).accessories),
        ) &&
        H().presets.length == 2 &&
        S().presets.join() == P("Full").id &&
        JSON.stringify(withoutEmpty(s.rounds)) == JSON.stringify(old.rounds) &&
        JSON.stringify(H().accessories) ==
          JSON.stringify(old.bows[0].accessories),
      "moved",
    );
    // importing the old file again adds nothing
    fs.writeFileSync(temp("wo.json"), JSON.stringify(old));
    await url(p, "");
    await importFile(p, temp("wo.json"));
    check(
      JSON.stringify((await stored(p)).presets) == JSON.stringify(s.presets),
      "old file again",
    );
    // use on the other bow; then a change reaches the bow that has it on, not the rounds or the other
    await url(p, "#new");
    await press(p, "Spare");
    await press(p, "Full");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    await tapTarget(p, 0, 0);
    await press(p, "Save end");
    s = await stored(p);
    const rb = JSON.stringify(s.rounds),
      hb = H().accessories.join();
    check(
      S().accessories.slice().sort().join() ==
        P("Full").accessories.slice().sort().join() &&
        hb != S().accessories.join(),
      "on spare",
    );
    await url(p, "#accessories");
    await press(p, "Edit preset Full");
    await press(p, "Puck");
    await press(p, "Save preset");
    s = await stored(p);
    check(
      S().accessories.length == P("Full").accessories.length &&
        S().accessories.includes(
          s.accessories.find((a) => a.name == "Puck").id,
        ) &&
        H().accessories.join() == hb &&
        JSON.stringify(s.rounds) == rb,
      "bow follows, round stays",
    );
    // names and sets only have to differ on the same bow
    await press(p, "Add a preset");
    check(!(await on(p, "Hoyt")) && !(await on(p, "Spare")), "none chosen");
    await fill(p, "Name", "plain");
    check(await countButtons(p, "Save preset"), "free without bow");
    await press(p, "Hoyt");
    check(/already has a preset/.test(await textOf(p)), "taken on hoyt");
    await press(p, "Hoyt");
    await press(p, "Spare");
    check(await countButtons(p, "Save preset"), "free on spare");
    await press(p, "Add an accessory");
    await fill(p, "Name", "Clicker");
    await press(p, "Save accessory");
    check(
      (await p.getByLabel("Name", { exact: true }).inputValue()) == "plain" &&
        (await on(p, "Spare")),
      "form kept",
    );
    await press(p, "Clicker");
    await press(p, "Save preset");
    s = await stored(p);
    check(
      S().presets.length == 2 && P("plain").accessories.length == 0,
      "bare preset",
    );
    check(
      /plain\nNo accessories\nFor Spare/.test(await textOf(p)),
      "bare shown",
    );
    // take away from a bow, edit from the bow page
    await press(p, "Edit preset Full");
    await press(p, "Hoyt");
    await press(p, "Save preset");
    s = await stored(p);
    check(
      H().presets.length == 1 &&
        JSON.stringify(H().accessories) ==
          JSON.stringify(old.bows[0].accessories),
      "taken away",
    );
    await url(p, "#bows");
    await press(p, "Edit Hoyt");
    check(
      !(await countButtons(p, "Full")) && (await countButtons(p, "Plain")),
      "bow form",
    );
    await press(p, "Cancel");
    await press(p, "Edit Spare");
    await press(p, "Full");
    await press(p, "Edit preset Full");
    check(/This is for the bow you are editing/.test(await textOf(p)), "note");
    await press(p, "Cancel");
    await press(p, "Cancel");
    await url(p, "#accessories");
    await press(p, "Edit preset Full");
    await press(p, "Delete preset");
    check(/for all bows/.test(await textOf(p)), "asks");
    await press(p, "Delete");
    s = await stored(p);
    check(!P("Full") && S().accessories.length > 0, "bow keeps them");
    // a new bow gets a preset before it is saved
    await url(p, "#bows");
    await press(p, "Add a bow");
    await fill(p, "Name", "Third");
    await press(p, "Clicker");
    await press(p, "Add a preset");
    await fill(p, "Name", "Click");
    await press(p, "Save preset");
    check(await on(p, "Click"), "on new bow");
    await press(p, "Save bow");
    s = await stored(p);
    check(
      s.bows.find((b) => b.name == "Third").presets.join() == P("Click").id,
      "new bow",
    );
    await url(p, "");
    fs.writeFileSync(temp("wn.json"), JSON.stringify(s));
    const q = await openApp();
    await importFile(q, temp("wn.json"));
    check(
      JSON.stringify(await stored(q)) == JSON.stringify(s) &&
        /3 presets added/.test(await textOf(q)),
      "import",
    );
    const d = await openApp(
      { viewport: { width: 320, height: 700 }, colorScheme: "dark" },
      { archeryRounds: JSON.stringify(s) },
    );
    await checkWidth(d, "narrow home");
    await url(d, "#accessories");
    await checkWidth(d, "narrow");
    await screenshot(d, "w3");
    await press(d, "Add an accessory type");
    await fill(d, "Name", "Tassel");
    await press(d, "Save type");
    check(
      /Your accessories/.test(await textOf(d)) &&
        /Tassel\nMatches only/.test(await textOf(d)),
      "type",
    );
  },
);
