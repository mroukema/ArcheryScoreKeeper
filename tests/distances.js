require("./lib")(
  "distances",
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
  }) => {
    const p = await openApp();
    await follow(p, "Start a new round");
    await press(p, "Start free shoot");
    await p.waitForTimeout(150);
    await tapTarget(p, 0, 0);
    await press(p, "Save end");
    await press(p, "Change setup");
    const f = p.getByLabel("Distance", { exact: true });
    await f.fill("18");
    await p.waitForTimeout(80);
    check(/Ten ring, 18 m/.test(await textOf(p)), "label");
    await checkWidth(p, "setup");
    await screenshot(p, "e1");
    let s = await stored(p);
    check(
      s.rounds[0].currentEnd.distance.amount == 18 &&
        s.rounds[0].ends[0].distance === null,
      "only from here",
    );
    await press(p, "Use 18 m for earlier ends too");
    s = await stored(p);
    check(s.rounds[0].ends[0].distance.amount == 18, "for all");
    check(!/earlier ends/.test(await textOf(p)), "button gone");
    await f.fill("1x");
    await p.waitForTimeout(60);
    check(
      /whole number from 1 to 200/.test(await textOf(p)) &&
        (await stored(p)).rounds[0].currentEnd.distance.amount == 18,
      "bad keeps last",
    );
    await f.fill("30");
    await press(p, "yd");
    await press(p, "Field");
    await press(p, "Done");
    await tapTarget(p, 0, 0);
    await press(p, "Save end");
    check(/Field, 30 yd/.test(await textOf(p)), "carries forward");
    await p.reload();
    await p.waitForTimeout(200);
    check(/Field, 30 yd/.test(await textOf(p)), "reload");
    await tapTarget(p, 0, 12);
    await press(p, "Save end");
    s = await stored(p);
    check(
      JSON.stringify(
        s.rounds[0].ends.map((e) => [
          e.target,
          e.distance.amount,
          e.distance.unit,
        ]),
      ) == '[["tenRing",18,"m"],["field",30,"yd"],["field",30,"yd"]]',
      "tags",
    );
    // one end only
    await p.getByRole("button", { name: /Change end 3:/ }).click();
    await p.waitForTimeout(120);
    await press(p, "Change setup");
    check(/only for the end you are editing/.test(await textOf(p)), "hint");
    await f.fill("45");
    await press(p, "Save changes");
    s = await stored(p);
    check(
      s.rounds[0].ends[2].distance.amount == 45 &&
        s.rounds[0].ends[1].distance.amount == 30 &&
        s.rounds[0].currentEnd.distance.amount == 30,
      "one end changed",
    );
    await press(p, "Finish round");
    await screenshot(p, "e2");
    check((await p.locator("#arrowCircle").count()) == 1, "one spot shown");
    await press(p, "Ten ring, 18 m");
    check((await p.locator("#TenRingTarget").count()) == 1, "view other spot");
    await follow(p, "Home");
    check(
      /Several targets, sizes or distances/.test(await textOf(p)),
      "home mixed",
    );
    // mixed format
    await follow(p, "Start a new round");
    await follow(p, "Create a prescribed round");
    await p.getByLabel("Name").fill("3D mix");
    const set = async (face, d, n) => {
      await press(p, face);
      await f.fill(d);
      await p.getByLabel("Ends", { exact: true }).fill(n);
      await p.getByLabel("Arrows per end", { exact: true }).fill("2");
      await p.waitForTimeout(60);
    };
    await set("Black bear", "40", "1");
    check(!/X line/.test(await textOf(p)), "no X on animals");
    await press(p, "Add another part");
    await set("Squirrel", "15", "2");
    await press(p, "Add another part");
    await set("Field", "", "1");
    await screenshot(p, "e3");
    await checkWidth(p, "parts");
    check(
      /Maximum score 134/.test(await textOf(p)),
      "mixed max " + (await textOf(p)),
    ); // 2*20+4*21+2*5
    await press(p, "Move up");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    s = await stored(p);
    check(
      s.formats[0].format.stages.map((x) => x.target) == "bear,field,squirrel",
      "order",
    );
    check(
      /4 ends, Black bear 84\.1 cm, Field, Squirrel 43\.2 cm, 40 m, 15 m, maximum 134/.test(
        await textOf(p),
      ),
      "describe " + (await textOf(p)),
    );
    await screenshot(p, "e4");
    await follow(p, "Edit 3D mix");
    await press(p, "Change Part 2");
    await press(p, "Remove part");
    check(/Maximum score 124/.test(await textOf(p)), "removed");
    await p.goBack();
    await p.waitForTimeout(200);
    await press(p, "Start 3D mix");
    await p.waitForTimeout(400);
    let t = await textOf(p);
    check(/Black bear 84\.1 cm, 40 m/.test(t) && /End 1 of 4/.test(t), "end 1");
    check(
      (await p.evaluate(async () => {
        const i = new Image();
        i.src =
          document.querySelector("image").getAttribute("xlink:href") ||
          document.querySelector("image").href.baseVal;
        await i.decode();
        return i.naturalWidth;
      })) == 841,
      "art loads",
    );
    await tapTarget(p, 8, 3);
    await tapTarget(p, -40, 0);
    await screenshot(p, "e5");
    await press(p, "Save end");
    t = await textOf(p);
    check(
      /Field\n/.test(t) && !/Field, 40 m/.test(t),
      "end 2 open distance " + t,
    );
    await press(p, "Change setup");
    await f.fill("25");
    await press(p, "Done");
    await tapTarget(p, 0, 0);
    await tapTarget(p, 0, 1);
    await press(p, "Save end");
    t = await textOf(p);
    check(/Squirrel 43\.2 cm, 15 m/.test(t) && /End 3 of 4/.test(t), "end 3");
    await tapTarget(p, -9, 4);
    await tapTarget(p, -9, 14);
    await screenshot(p, "e6");
    await press(p, "Save end");
    await tapTarget(p, 0, 0);
    await tapTarget(p, 0, 9);
    await press(p, "Save end");
    t = await textOf(p);
    check(/All ends are shot/.test(t), "done");
    await screenshot(p, "e7");
    s = await stored(p);
    const r = s.rounds.find((x) => x.format);
    check(
      JSON.stringify(
        r.ends.map((e) => [e.target, e.distance && e.distance.amount]),
      ) == '[["bear",40],["field",25],["squirrel",15],["squirrel",15]]',
      "ends tagged",
    );
    check(
      r.ends[0].shots.map((a) => a.label) == "20,M" &&
        r.ends[2].shots[0].label == "21",
      "animal scores " +
        JSON.stringify(r.ends.map((e) => e.shots.map((a) => a.label))),
    );
    // unset distance carries within open stages
    await follow(p, "Home");
    await follow(p, "Start a new round");
    await press(p, "Start WA 720 Outdoor");
    await p.waitForTimeout(200);
    await press(p, "Change setup");
    await f.fill("70");
    await press(p, "Done");
    for (let i = 0; i < 6; i++) await tapTarget(p, 0, i * 3);
    await press(p, "Save end");
    check(/Ten ring, 70 m/.test(await textOf(p)), "720 distance carries");
    const w = await openApp({ viewport: { width: 1280, height: 800 } });
    await follow(w, "Start a new round");
    await press(w, "Start free shoot");
    await w.waitForTimeout(150);
    await press(w, "Change setup");
    await checkWidth(w, "wide");
    await w.screenshot({ path: temp("ew.png") });
  },
);
