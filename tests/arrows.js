require("./lib")(
  "arrows",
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
    temp,
    address,
  }) => {
    const p = await openApp();
    await p
      .evaluate(() => {
        location.hash = "#arrows";
      })
      .then(() => p.waitForTimeout(150));
    check(
      /Standard[\s\S]*6\.5 mm[\s\S]*Default/.test(await textOf(p)),
      "standard default",
    );
    const add = async (n, d) => {
      await press(p, "Add arrows");
      await p.getByLabel("Name").fill(n);
      await p.getByLabel("Diameter in mm").fill(d);
      await p.waitForTimeout(60);
    };
    await add("Bad", "40");
    check(
      /from 2 to 15/.test(await textOf(p)) &&
        !(await p.getByRole("button", { name: "Save arrows" }).count()),
      "range",
    );
    await p.getByLabel("Diameter in mm").fill("abc");
    await p.waitForTimeout(60);
    check(/Enter the diameter/.test(await textOf(p)), "not number");
    await press(p, "Cancel");
    await add("Outdoor", "3,2");
    await p.evaluate(() => {
      const x = [...document.querySelectorAll("[role=button]")].find(
        (e) => e.innerText == "Save arrows",
      );
      x.click();
      x.click();
    });
    await p.waitForTimeout(150);
    let s = await stored(p);
    check(
      s.arrows.length == 1 &&
        s.arrows[0].arrow.diameter == 3.2 &&
        s.defaultArrow == s.arrows[0].id,
      "comma, saved once, default",
    );
    await add("Indoor", "9.3");
    await press(p, "Save arrows");
    s = await stored(p);
    check(
      s.arrows.length == 2 &&
        s.defaultArrow == s.arrows.find((a) => a.arrow.name == "Outdoor").id,
      "default stays",
    );
    await screenshot(p, "f1");
    await checkWidth(p, "arrows");
    // round uses the default
    await follow(p, "Home");
    check(/Default: Outdoor, 3\.2 mm/.test(await textOf(p)), "home");
    await follow(p, "Start a new round");
    await screenshot(p, "f2");
    await checkWidth(p, "new");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    check(/Arrows: Outdoor, 3\.2 mm/.test(await detailsOf(p)), "default used");
    // 10 ring: radius 3.9. Placed at 4.5: thin (0.32) is a 9, thick (0.93) touches the 10.
    await tapTarget(p, 4.5, 0);
    await press(p, "Save end");
    s = await stored(p);
    check(s.rounds[0].ends[0].shots[0].label == "9", "thin is 9");
    await tapTarget(p, 0, 4.5);
    const rad = () =>
      p.evaluate(
        () => +document.querySelector("#arrowCircle").getAttribute("r"),
      );
    check(Math.abs((await rad()) - 0.32) < 1e-6, "drawn thin");
    await press(p, "Change setup");
    await p
      .getByRole("button", { name: "Indoor, 9.3 mm", exact: true })
      .first()
      .click();
    await press(p, "Use Indoor for the whole round");
    await screenshot(p, "f3");
    await checkWidth(p, "setup");
    s = await stored(p);
    check(
      s.rounds[0].ends[0].shots[0].label == "10" &&
        s.rounds[0].arrow.diameter == 9.3 &&
        s.rounds[0].currentEnd.positions.length == 1,
      "rescored",
    );
    check(
      Math.abs((await rad()) - 0.93) < 1e-6 &&
        /End 2\n\n?10/.test(await textOf(p)),
      "current end rescored " + (await textOf(p)).slice(0, 600),
    );
    await p
      .getByRole("button", { name: "Standard, 6.5 mm", exact: true })
      .first()
      .click();
    await press(p, "Use Standard for the whole round");
    check(
      (await stored(p)).rounds[0].ends[0].shots[0].label == "10",
      "standard touches too",
    );
    await p
      .getByRole("button", { name: "Outdoor, 3.2 mm", exact: true })
      .first()
      .click();
    await press(p, "Use Outdoor for the whole round");
    check(
      (await stored(p)).rounds[0].ends[0].shots[0].label == "9",
      "and back",
    );
    // independent check of all rings and sizes
    const rings = [
      [1.9, "X"],
      [3.9, "10"],
      [7.9, "9"],
      [11.9, "8"],
      [15.9, "7"],
      [19.9, "6"],
      [24, "5"],
      [27.9, "4"],
      [32, "3"],
      [35.9, "2"],
      [39.9, "1"],
    ];
    const pts = [];
    for (let r = 0; r < 43; r += 0.13) pts.push(r);
    let diff = 0;
    for (const d of [2, 3.2, 9.3, 15]) {
      const st = {
        app: "ArcheryScoreKeeper",
        version: 4,
        formats: [],
        arrows: [],
        defaultArrow: null,
        rounds: [
          {
            id: "1",
            started: 1,
            updated: 1,
            finished: false,
            format: null,
            arrow: { name: "t", diameter: d },
            ends: [],
            currentEnd: {
              target: "tenRing",
              innerX: false,
              distance: null,
              positions: pts.map((x) => ({ x, y: 0 })),
            },
          },
        ],
      };
      const q = await openApp({}, { archeryRounds: JSON.stringify(st) });
      await q.goto(address + "#round/1");
      await q.waitForTimeout(400);
      await press(q, "Save end");
      const g = (await stored(q)).rounds[0].ends[0].shots.map((x) => x.label);
      pts.forEach((x, i) => {
        const w = (rings.find((r) => x - d / 10 < r[0]) || [0, "M"])[1];
        if (w != g[i]) diff++;
      });
      await q.close();
    }
    check(diff == 0, "geometry " + diff);
    // edit the arrows: the round keeps its copy
    await follow(p, "Home");
    await p
      .evaluate(() => {
        location.hash = "#arrows";
      })
      .then(() => p.waitForTimeout(150));
    await press(p, "Edit Outdoor");
    await p.getByLabel("Diameter in mm").fill("4");
    await p.waitForTimeout(60);
    await press(p, "Save arrows");
    s = await stored(p);
    check(
      s.arrows.length == 2 && s.rounds[0].arrow.diameter == 3.2,
      "copy kept",
    );
    await press(p, "Make Indoor the default");
    s = await stored(p);
    check(
      s.defaultArrow == s.arrows.find((a) => a.arrow.name == "Indoor").id,
      "make default",
    );
    // prescribed rules
    await follow(p, "Home");
    const build = async (n, r) => {
      await follow(p, "Start a new round");
      await follow(p, "Create a prescribed round");
      await p.getByLabel("Name").fill(n);
      await p.getByLabel("Ends", { exact: true }).fill("2");
      await p.getByLabel("Arrows per end", { exact: true }).fill("1");
      for (const x of r) await press(p, x);
      if (n == "Only") await screenshot(p, "f4");
      await press(p, "Save prescribed round");
      await p.waitForTimeout(150);
    };

    const R = "Thickest",
      lim = async (a, b) => {
        await p.getByLabel("Thinnest").fill(a);
        await p.getByLabel(R).fill(b);
        await p.waitForTimeout(60);
      };
    // criteria; arrows now: Indoor 9.3 (default), Outdoor 4, Standard 6.5
    await follow(p, "Start a new round");
    await follow(p, "Create a prescribed round");
    await p.getByLabel("Name").fill("Thin");
    await p.getByLabel("Ends", { exact: true }).fill("2");
    await p.getByLabel("Arrows per end", { exact: true }).fill("1");
    await lim("7", "6");
    check(
      /cannot be thicker/.test(await textOf(p)) &&
        !(await p
          .getByRole("button", { name: "Save prescribed round" })
          .count()),
      "min over max",
    );
    await lim("", "99");
    check(/from 2 to 15/.test(await textOf(p)), "limit range");
    await lim("", "6,5");
    await screenshot(p, "f4");
    await checkWidth(p, "rules");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    let t = await textOf(p);
    check(
      /arrows up to 6\.5 mm/.test(t) &&
        /Not with Indoor, 9\.3 mm/.test(t) &&
        !(await p.getByRole("button", { name: "Start Thin" }).count()),
      "not with these arrows",
    );
    await screenshot(p, "f6");
    await press(p, "Standard, 6.5 mm");
    check(!/Not with/.test(await textOf(p)), "exactly the limit is allowed");
    await press(p, "Start Thin");
    await p.waitForTimeout(200);
    await tapTarget(p, 0, 0);
    await press(p, "Save end");
    await press(p, "Change setup");
    check(
      (await p.getByRole("button", { name: "Outdoor, 4 mm" }).count()) == 1 &&
        !(await p.getByRole("button", { name: /Indoor/ }).count()),
      "only allowed ones to choose",
    );
    await press(p, "Outdoor, 4 mm");
    check(
      /Arrows: Outdoor, 4 mm and Standard, 6\.5 mm\n/.test(await detailsOf(p)),
      "changed mid round",
    );
    await follow(p, "Home");
    await build("Same", ["Not allowed"]);
    await press(p, "Standard, 6.5 mm");
    await press(p, "Start Same");
    await p.waitForTimeout(200);
    await press(p, "Change setup");
    await press(p, "Indoor, 9.3 mm");
    await press(p, "Done");
    await tapTarget(p, 0, 0);
    await press(p, "Save end");
    t = await detailsOf(p);
    check(/Indoor, 9\.3 mm \(fixed/.test(t), "fixed after first end");
    await press(p, "Change setup");
    check(
      !(await p.getByRole("button", { name: /Standard/ }).count()),
      "cannot change",
    );
    s = await stored(p);
    check(
      JSON.stringify(s.formats.map((f) => f.format.arrowRules)) ==
        '[{"minDiameter":null,"maxDiameter":6.5,"shafts":[],"tips":[],"fletchings":[],"sameAllRound":false},{"minDiameter":null,"maxDiameter":null,"shafts":[],"tips":[],"fletchings":[],"sameAllRound":true}]',
      "rules stored",
    );
    await follow(p, "Home");
    await follow(p, "Start a new round");
    await follow(p, "Edit Thin");
    check((await p.getByLabel(R).inputValue()) == "6.5", "edit shows limit");
    await lim("5", "9.3");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(100);
    check(
      /arrows from 5 to 9\.3 mm/.test(await textOf(p)) &&
        (await p.getByRole("button", { name: "Start Thin" }).count()) == 1,
      "range",
    );
    s = await stored(p);
    // export and import, delete
    await p
      .evaluate(() => {
        location.hash = "#settings";
      })
      .then(() => p.waitForTimeout(150));
    const [d] = await Promise.all([
      p.waitForEvent("download"),
      press(p, "Export all rounds"),
    ]);
    await d.saveAs(temp("arr.json"));
    const q = await openApp();
    await importFile(q, temp("arr.json"));
    check(
      /2 arrow types added/.test(await textOf(q)) &&
        JSON.stringify(await stored(q)) == JSON.stringify(s),
      "import",
    );
    await p
      .evaluate(() => {
        location.hash = "#arrows";
      })
      .then(() => p.waitForTimeout(150));
    await press(p, "Edit Indoor");
    await press(p, "Delete arrows");
    await press(p, "Delete");
    s = await stored(p);
    check(
      s.arrows.length == 1 &&
        s.defaultArrow === null &&
        s.rounds.some((r) => r.arrow.name == "Indoor"),
      "deleted, default falls back",
    );
    const w = await openApp(
      { viewport: { width: 320, height: 640 } },
      { archeryRounds: JSON.stringify(s) },
    );
    await w.goto(address + "#arrows");
    await w.waitForTimeout(150);
    await press(w, "Add arrows");
    await w.getByLabel("Diameter in mm").fill("10.72");
    await w.getByLabel("Name").fill("Easton ProTour 420 XL");
    await w.waitForTimeout(60);
    check(/up to 20/.test(await textOf(w)), "name length");
    await w.getByLabel("Name").fill("Easton ProTour 420 X");
    await w.waitForTimeout(60);
    await press(w, "Save arrows");
    for (const u of ["#arrows", "#new", "#build"]) {
      await w.goto(address + u);
      await w.waitForTimeout(150);
      await checkWidth(w, "320 " + u);
    }
    await w.goto(address + "#arrows");
    await w.waitForTimeout(150);
    await screenshot(w, "f5");
  },
);
