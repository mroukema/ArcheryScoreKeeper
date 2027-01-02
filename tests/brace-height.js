require("./lib")(
  "brace-height",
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
    const p = await openApp({ viewport: { width: 320, height: 700 } });
    await url(p, "#bows");
    await press(p, "Add a bow");
    await fill(p, "Name", "Hoyt");
    await fill(p, "Brace height", "15");
    check(
      /from 3 to 12 in/.test(await textOf(p)) &&
        !(await p.getByRole("button", { name: "Save bow" }).count()),
      "range",
    );
    await fill(p, "Brace height", "8,75");
    await screenshot(p, "t1");
    await checkWidth(p, "form");
    await press(p, "Save bow");
    let s = await stored(p);
    check(
      JSON.stringify(s.bows[0].braceHeight) == '{"amount":8.75,"unit":"in"}' &&
        /brace height 8\.75 in/.test(await textOf(p)),
      "saved",
    );
    await url(p, "#new");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    await tapTarget(p, 0, 0);
    await press(p, "Save end");
    check(
      /Bow: Hoyt, brace height 8\.75 in\n/.test(await detailsOf(p)),
      "in the round",
    );
    s = await stored(p);
    const rb = JSON.stringify(s.rounds[0].bows),
      id = s.rounds[0].id;
    await url(p, "#bows");
    await press(p, "Edit Hoyt");
    check(
      (await p.getByLabel("Brace height", { exact: true }).inputValue()) ==
        "8.75",
      "edit",
    );
    await fill(p, "Brace height", "9");
    await press(p, "Save bow");
    s = await stored(p);
    check(JSON.stringify(s.rounds[0].bows) == rb, "round unchanged");
    await url(p, "#round/" + id);
    await press(p, "Change setup");
    await press(p, "Use Hoyt as it is now");
    await press(p, "Done");
    await tapTarget(p, 3, 0);
    await press(p, "Save end");
    await screenshot(p, "t2");
    s = await stored(p);
    const r = s.rounds[0];
    check(
      r.ends.map((e) => r.bows[e.bow].braceHeight.amount).join() == "8.75,9" &&
        /Hoyt, brace height 9 in\n/.test(await textOf(p)),
      "per end",
    );
    fs.writeFileSync(temp("za.json"), JSON.stringify(s));
    const q = await openApp();
    await importFile(q, temp("za.json"));
    check(JSON.stringify(await stored(q)) == JSON.stringify(s), "import");
    const c = JSON.parse(JSON.stringify(s));
    c.bows[0].braceHeight.amount = 99;
    fs.writeFileSync(temp("zb.json"), JSON.stringify(c));
    await importFile(q, temp("zb.json"));
    check(/could not be read/.test(await textOf(q)), "refused");
  },
);
