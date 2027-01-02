require("./lib")(
  "target-sizes",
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
    const A = (name, diameter) => ({
      name,
      diameter,
      length: null,
      shaft: null,
      tip: null,
      fletching: null,
    });
    const url = (p, u) => p.goto(address + u).then(() => p.waitForTimeout(250));
    const rd = (o) => ({
      id: "1",
      started: 1,
      updated: 1,
      finished: false,
      format: null,
      arrow: A("t", 9.3),
      otherArrows: [],
      ends: [],
      currentEnd: {
        target: "tenRing",
        innerX: false,
        distance: null,
        size: null,
        positions: [],
      },
      ...o,
    });
    const st = (rounds, x = {}) => ({
      archeryRounds: JSON.stringify({
        app: "ArcheryScoreKeeper",
        version: 6,
        formats: [],
        arrows: [],
        defaultArrow: null,
        arrowParts: [],
        rounds,
        ...x,
      }),
    });
    // Line calls, worked out in millimetres on the real target
    const ten = [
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
      ],
      field = [
        [3.5, "X"],
        [7.5, "5"],
        [15.5, "4"],
        [23.5, "3"],
        [31.2, "2"],
        [39.5, "1"],
      ];
    const pts = [];
    for (let r = 0; r < 44; r += 0.0537) pts.push(r);
    let diff = 0,
      n = 0;
    await Promise.all(
      [
        ["tenRing", ten, 122, 9.3],
        ["tenRing", ten, 80, 3.2],
        ["tenRing", ten, 60, 15],
        ["tenRing", ten, 40, 9.3],
        ["tenRing", ten, 37.5, 5],
        ["field", field, 20, 9.3],
        ["field", field, 80, 6.5],
      ].map(async ([target, rings, size, d]) => {
        const q = await openApp(
          {},
          st([
            rd({
              arrow: A("t", d),
              currentEnd: {
                target,
                innerX: false,
                distance: null,
                size,
                positions: pts.map((x) => ({ x, y: 0 })),
              },
            }),
          ]),
        );
        await url(q, "#round/1");
        await press(q, "Save end");
        const g = (await stored(q)).rounds[0].ends[0].shots.map((x) => x.label);
        pts.forEach((x, i) => {
          const mm = (x / 40) * size * 5;
          const w = (rings.find((r) => mm - d / 2 < (r[0] / 40) * size * 5) || [
            0,
            "M",
          ])[1];
          n++;
          if (w != g[i]) diff++;
        });
        await q.close();
      }),
    );
    check(diff == 0, "line calls " + diff + " of " + n);
    // free shoot
    const p = await openApp(
      {},
      st([], {
        arrows: [{ id: "1", updated: 1, arrow: A("Indoor", 9.3) }],
        defaultArrow: "1",
      }),
    );
    await url(p, "#new");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    check(
      /No size set\. Lines are called as if it is 40 cm/.test(await textOf(p)),
      "prompt",
    );
    await tapTarget(p, 4.5, 0);
    await press(p, "Save end");
    await tapTarget(p, 4.5, 0);
    let s = await stored(p);
    check(
      s.rounds[0].ends[0].shots[0].label == "10" &&
        s.rounds[0].ends[0].size === null,
      "without size as before",
    );
    await press(p, "Change setup");
    await press(p, "122 cm");
    check(
      /Ten ring 122 cm/.test(await textOf(p)) &&
        !/No size set/.test(await textOf(p)),
      "chosen",
    );
    s = await stored(p);
    check(
      s.rounds[0].currentEnd.size == 122 &&
        s.rounds[0].ends[0].shots[0].label == "10",
      "only this end",
    );
    await screenshot(p, "k1");
    await checkWidth(p, "setup");
    const rad = () =>
      p.evaluate(
        () => +document.querySelector("#arrowCircle").getAttribute("r"),
      );
    check(
      Math.abs((await rad()) - 9.3 / 2 / 15.25) < 1e-6,
      "drawn to scale " + (await rad()),
    );
    await press(p, "Use 122 cm for earlier ends too");
    s = await stored(p);
    check(
      s.rounds[0].ends[0].size == 122 &&
        s.rounds[0].ends[0].shots[0].label == "9",
      "earlier ends scored again",
    );
    await p.getByLabel("Target size in cm").fill("999");
    await p.waitForTimeout(60);
    check(
      /A size from 5 to 200 cm/.test(await textOf(p)) &&
        (await stored(p)).rounds[0].currentEnd.size == 122,
      "bad size keeps the last",
    );
    await p.getByLabel("Target size in cm").fill("37,55");
    await p.waitForTimeout(60);
    check((await stored(p)).rounds[0].currentEnd.size == 37.6, "any size");
    await press(p, "80 cm");
    await press(p, "Done");
    await screenshot(p, "k2");
    await press(p, "Save end");
    await press(p, "Change setup");
    await press(p, "Black bear");
    check(
      /Black bear 84\.1 cm/.test(await textOf(p)) &&
        (await p.getByLabel("Target size in cm").inputValue()) == "84.1",
      "animal brings its size",
    );
    await screenshot(p, "k3");
    await press(p, "Done");
    await tapTarget(p, 0, 0);
    const br = await rad();
    check(
      Math.abs(br - 9.3 / 2 / (841 / ((841 * 90) / 820))) < 1e-6,
      "animal to scale " + br,
    );
    await press(p, "Save end");
    await press(p, "Change setup");
    await press(p, "Ten ring");
    check(/No size set/.test(await textOf(p)), "asks again");
    await press(p, "60 cm");
    await press(p, "Done");
    // saved end
    await p.getByRole("button", { name: /^Change end 2/ }).click();
    await p.waitForTimeout(150);
    check(/Ten ring 80 cm/.test(await textOf(p)), "end has own size");
    await press(p, "Change setup");
    await press(p, "40 cm");
    await press(p, "Save changes");
    s = await stored(p);
    check(
      s.rounds[0].ends[1].size == 40 &&
        s.rounds[0].ends[1].shots[0].label == "10" &&
        s.rounds[0].currentEnd.size == 60,
      "edited",
    );
    await p.getByRole("button", { name: "Finish round" }).click();
    await p.waitForTimeout(100);
    check(
      (await p.getByRole("button", { name: "Ten ring 122 cm" }).count()) == 1 &&
        (await p.getByRole("button", { name: "Ten ring 40 cm" }).count()) == 1,
      "shown apart",
    );
    await screenshot(p, "k4");
    await url(p, "#new");
    await press(p, "Start free shoot");
    await p.waitForTimeout(150);
    check(
      /Ten ring 60 cm/.test(await textOf(p)),
      "next round starts with the last size",
    );
    // prescribed
    await url(p, "#new");
    check(
      /Ten ring 40 cm, 18 m, 20 ends of 3/.test(await textOf(p)) &&
        /Black bear 84\.1 cm, Squirrel 43\.2 cm/.test(await textOf(p)),
      "ready-made",
    );
    await press(p, "Start WA 18 m Indoor");
    await p.waitForTimeout(150);
    await press(p, "Change setup");
    check(
      !(await p.getByLabel("Target size in cm").count()),
      "prescribed size fixed",
    );
    const build = async (n, size) => {
      await url(p, "#build");
      await p.getByLabel("Name").fill(n);
      await p.getByLabel("Ends", { exact: true }).fill("3");
      await p.getByLabel("Arrows per end", { exact: true }).fill("1");
      if (size) await p.getByLabel("Target size in cm").fill(size);
      await p.waitForTimeout(50);
      if (n == "Fixed") {
        await screenshot(p, "k5");
        await checkWidth(p, "builder");
      }
    };
    await build("Bad", "2");
    check(/Correct the numbers/.test(await textOf(p)), "builder checks");
    await build("Fixed", "65");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    check(/Ten ring 65 cm, 3 ends of 1/.test(await textOf(p)), "own size");
    await build("Open", "");
    await press(p, "Save prescribed round");
    await p.waitForTimeout(150);
    await press(p, "Start Open");
    await p.waitForTimeout(200);
    check(/No size set/.test(await textOf(p)), "open asks");
    await press(p, "Change setup");
    await press(p, "122 cm");
    await press(p, "Done");
    await tapTarget(p, 4.5, 0);
    await press(p, "Save end");
    check(/Ten ring 122 cm/.test(await textOf(p)), "carries over");
    // files
    const cur = await stored(p);
    fs.writeFileSync(temp("sa.json"), JSON.stringify(cur));
    const q = await openApp();
    await importFile(q, temp("sa.json"));
    check(JSON.stringify(await stored(q)) == JSON.stringify(cur), "import");
    cur.rounds[0].currentEnd.size = -1;
    fs.writeFileSync(temp("sb.json"), JSON.stringify(cur));
    const q2 = await openApp();
    await importFile(q2, temp("sb.json"));
    check(/could not be read/.test(await textOf(q2)), "bad size in file");
    const v = JSON.parse(fs.readFileSync(fixture("version-5.json"))),
      q3 = await openApp();
    await importFile(q3, fixture("version-5.json"));
    const m = await stored(q3);
    check(
      v.version == 5 &&
        m.version == 16 &&
        m.rounds.length == v.rounds.length &&
        m.rounds.every(
          (x, i) =>
            JSON.stringify(x.ends.map((e) => e.shots)) ==
              JSON.stringify(v.rounds[i].ends.map((e) => e.shots)) &&
            x.ends.every((e) => e.size === null),
        ),
      "version 5",
    );
    // thinnest arrow on the largest target stays visible
    const w = await openApp(
      { viewport: { width: 320, height: 640 } },
      st([
        rd({
          arrow: A("thin", 3.2),
          currentEnd: {
            target: "tenRing",
            innerX: false,
            distance: null,
            size: 122,
            positions: [
              { x: 6, y: 6 },
              { x: -20, y: 3 },
              { x: 2, y: -30 },
            ],
          },
        }),
      ]),
    );
    await url(w, "#round/1");
    await screenshot(w, "k6");
    await press(w, "Change setup");
    await checkWidth(w, "320 setup");
    await url(w, "#build");
    await checkWidth(w, "320 builder");
  },
);
