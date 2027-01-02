require("./lib")(
  "accessories",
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
    const names = (b) => b.accessories.map((a) => a.name).join();
    const p = await openApp();
    await url(p, "#accessories");
    // made on its own, then attached; saved once on a double tap
    await press(p, "Add an accessory");
    check(/Give the accessory a name/.test(await textOf(p)), "name needed");
    await fill(p, "Name", "x".repeat(31));
    check(/up to 30/.test(await textOf(p)), "length");
    await fill(p, "Name", "Shibuya Ultima");
    await press(p, "Sight");
    await press(p, "Rest");
    await press(p, "Sight");
    await fill(p, "Notes and history", "New pin");
    await screenshot(p, "q1");
    await checkWidth(p, "form");
    await p.evaluate(() => {
      const x = [...document.querySelectorAll("[role=button]")].find(
        (e) => e.innerText == "Save accessory",
      );
      x.click();
      x.click();
    });
    await p.waitForTimeout(150);
    let s = await stored(p);
    check(
      s.accessories.length == 1 &&
        s.accessories[0].kind == "sight" &&
        s.accessories[0].notes == "New pin",
      "saved once",
    );
    // made from the bow form, which continues with it attached
    await url(p, "#bows");
    await press(p, "Add a bow");
    await fill(p, "Name", "Hoyt");
    await fill(p, "Draw weight", "38");
    await press(p, "Shibuya Ultima");
    await press(p, "Add an accessory");
    await fill(p, "Name", "Long rod");
    await press(p, "Cancel");
    check(
      (await p.getByLabel("Name", { exact: true }).inputValue()) == "Hoyt",
      "cancel keeps bow",
    );
    await press(p, "Add an accessory");
    await fill(p, "Name", "Long rod");
    await press(p, "Stabilizer");
    await press(p, "Save accessory");
    check(
      (await p.getByLabel("Draw weight", { exact: true }).inputValue()) ==
        "38" &&
        (await p
          .getByRole("button", { name: "Long rod", exact: true })
          .getAttribute("aria-pressed")) == "true",
      "attached at once",
    );
    await screenshot(p, "q2");
    await checkWidth(p, "bow");
    await press(p, "Save bow");
    s = await stored(p);
    check(s.bows[0].accessories.length == 2, "on bow");
    check(/With Long rod, Shibuya Ultima/.test(await textOf(p)), "bow listed");
    await url(p, "#accessories");
    check(/Sight, on Hoyt/.test(await textOf(p)), "listed");
    await screenshot(p, "q3");
    await press(p, "Add an accessory");
    await fill(p, "Name", "Blade");
    await press(p, "Save accessory");
    // free shoot keeps what was on it
    await url(p, "#new");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    await end(p);
    check(
      /Bow: Hoyt, 38 lb, with Long rod, Shibuya Ultima\n/.test(
        await detailsOf(p),
      ),
      "header",
    );
    s = await stored(p);
    const R = () => s.rounds.find((r) => !r.format);
    const before = JSON.stringify(R().bows);
    const rurl = "#round/" + R().id;
    check(
      names(R().bows[0]) == "Long rod,Shibuya Ultima" &&
        !/New pin/.test(before),
      "copy",
    );
    await url(p, "#accessories");
    await press(p, "Edit Long rod");
    await fill(p, "Name", "Short rod");
    await press(p, "Save accessory");
    await url(p, "#bows");
    await press(p, "Edit Hoyt");
    await press(p, "Shibuya Ultima");
    await press(p, "Blade");
    await press(p, "Save bow");
    s = await stored(p);
    check(
      JSON.stringify(R().bows) == before,
      "round unchanged by rename and swap",
    );
    // the round takes the change only when asked, from the current end on
    await url(p, rurl);
    await press(p, "Change setup");
    check(
      /You changed Hoyt since\. This still uses Hoyt, 38 lb, with Long rod, Shibuya Ultima\./.test(
        await textOf(p),
      ),
      "told",
    );
    await press(p, "Hoyt");
    s = await stored(p);
    check(JSON.stringify(R().bows) == before, "tap on chosen bow does nothing");
    await screenshot(p, "q4");
    await checkWidth(p, "setup");
    await press(p, "Use Hoyt as it is now");
    check(!(await countButtons(p, "Use Hoyt as it is now")), "offer gone");
    await press(p, "Done");
    await end(p, 5);
    s = await stored(p);
    let r = R();
    check(
      names(r.bows[r.ends[0].bow]) == "Long rod,Shibuya Ultima" &&
        names(r.bows[r.ends[1].bow]) == "Blade,Short rod",
      "per end",
    );
    check(
      (await detailsOf(p)).match(/Hoyt, 38 lb, with/g).length == 4,
      "ends tell which",
    );
    await screenshot(p, "q5");
    await checkWidth(p, "round");
    await p.reload();
    await p.waitForTimeout(250);
    check(
      JSON.stringify((await stored(p)).rounds) == JSON.stringify(s.rounds),
      "reload",
    );
    // delete: off the bow, still in the round
    await url(p, "#accessories");
    await press(p, "Edit Blade");
    await press(p, "Delete accessory");
    check(/taken off your bows/.test(await textOf(p)), "asks");
    await press(p, "Delete");
    check(!/Blade/.test(await textOf(p)), "off the bow");
    s = await stored(p);
    check(
      names(R().bows[R().ends[1].bow]) == "Blade,Short rod",
      "round keeps it",
    );
    await url(p, "#bows");
    await press(p, "Edit Hoyt");
    await press(p, "Save bow");
    s = await stored(p);
    check(s.bows[0].accessories.length == 1, "cleaned up");
    // prescribed: a change to the same bow is only from now on, another bow for the whole round
    await press(p, "Add a bow");
    await fill(p, "Name", "Spare");
    await press(p, "Save bow");
    await url(p, "#new");
    await press(p, "Start WA 18 m Indoor");
    await p.waitForTimeout(200);
    const pe = async () => {
      for (const x of [0, 4, 8]) await tapTarget(p, x, 0);
      await press(p, "Save end");
    };
    await pe();
    s = await stored(p);
    const pid = s.rounds.find((x) => x.format).id,
      P = () => s.rounds.find((x) => x.id == pid);
    await url(p, "#bows");
    await press(p, "Edit Hoyt");
    await press(p, "Shibuya Ultima");
    await press(p, "Save bow");
    await url(p, "#round/" + pid);
    await press(p, "Change setup");
    await press(p, "Use Hoyt as it is now");
    await press(p, "Done");
    await pe();
    s = await stored(p);
    r = P();
    check(
      names(r.bows[r.ends[0].bow]) == "Short rod" &&
        names(r.bows[r.ends[1].bow]) == "Shibuya Ultima,Short rod",
      "prescribed from now on",
    );
    await press(p, "Change setup");
    await press(p, "Use Hoyt for earlier ends too");
    s = await stored(p);
    r = P();
    check(r.bows.length == 1, "for earlier ends on request");
    await press(p, "Spare");
    s = await stored(p);
    r = P();
    check(
      r.bows.length == 1 && r.bows[0].name == "Spare",
      "other bow whole round",
    );
    // export, import, damaged and older data
    fs.writeFileSync(temp("xa.json"), JSON.stringify(s));
    const q = await openApp();
    await importFile(q, temp("xa.json"));
    check(
      /2 accessories added/.test(await textOf(q)) &&
        JSON.stringify(await stored(q)) == JSON.stringify(s),
      "import " + (await textOf(q)).match(/Import done.*/),
    );
    const c = JSON.parse(JSON.stringify(s));
    c.accessories[0].name = "";
    fs.writeFileSync(temp("xb.json"), JSON.stringify(c));
    await importFile(q, temp("xb.json"));
    check(/could not be read/.test(await textOf(q)), "refused");
    const o = await openApp(
      { viewport: { width: 320, height: 700 } },
      {
        archeryRounds: fs
          .readFileSync(fixture("bows.json"), "utf8")
          .replace(/,"accessories":\[[^\]]*\]/g, ""),
      },
    );
    check(
      !/could not be read/.test(await textOf(o)),
      "bows without accessories open",
    );
    await url(o, "#accessories");
    await press(o, "Add an accessory");
    await fill(o, "Name", "Beiter Plunger Button 20 click");
    await press(o, "Save accessory");
    await url(o, "#bows");
    await press(o, "Edit Magyar");
    await press(o, "Beiter Plunger Button 20 click");
    await checkWidth(o, "narrow form");
    await press(o, "Save bow");
    await checkWidth(o, "narrow list");
    await screenshot(o, "q6");
  },
);
