require("./lib")(
  "units",
  async ({
    check,
    openApp,
    textOf,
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
    const A = (name, length) => ({
      name,
      diameter: 6,
      length,
      shaft: null,
      tip: null,
      fletching: null,
    });
    const old = {
      app: "ArcheryScoreKeeper",
      version: 7,
      formats: [],
      arrowParts: [],
      rounds: [],
      arrows: [
        { id: "1", updated: 1, arrow: A("None", null) },
        { id: "2", updated: 1, arrow: A("Inch", { amount: 28, unit: "in" }) },
        { id: "3", updated: 1, arrow: A("Cent", { amount: 71, unit: "cm" }) },
      ],
      defaultArrow: "1",
      singleArrows: [
        {
          id: "1-1",
          updated: 1,
          arrow: "1",
          label: "1",
          weight: null,
          description: "",
          notes: "",
          inUse: true,
        },
        {
          id: "1-2",
          updated: 1,
          arrow: "1",
          label: "2",
          weight: { amount: 25, unit: "g" },
          description: "",
          notes: "",
          inUse: true,
        },
        {
          id: "1-3",
          updated: 1,
          arrow: "1",
          label: "3",
          weight: { amount: 400, unit: "gr" },
          description: "",
          notes: "",
          inUse: true,
        },
      ],
    };
    const on = (p, n) =>
      p
        .getByRole("button", { name: n, exact: true })
        .first()
        .getAttribute("aria-pressed")
        .then((x) => x == "true");
    const both = async (p, a, b) =>
      ((await on(p, a)) ? a : "") + ((await on(p, b)) ? b : "");
    await Promise.all(
      [
        [null, "m", "in", "gr"],
        ["Metric", "m", "cm", "g"],
        ["Imperial", "yd", "in", "gr"],
      ].map(async ([name, d, l, w]) => {
        const p = await openApp(
          { viewport: { width: 320, height: 700 } },
          { archeryRounds: JSON.stringify(old) },
        );
        await p
          .evaluate(() => {
            location.hash = "#settings";
          })
          .then(() => p.waitForTimeout(150));
        check(await on(p, "Mixed"), "starts mixed");
        if (name) {
          await press(p, name);
          await p.reload();
          await p.waitForTimeout(250);
          check(
            (await on(p, name)) &&
              (await stored(p)).units == name.toLowerCase(),
            "kept " + name,
          );
        }
        check(
          (await textOf(p)).includes(
            `These are chosen first: ${d} for distances, ${l} for lengths of arrows and bows, ${w} for arrow weights and ${d == "m" && l == "cm" ? "kg" : "lb"} for draw weights.`,
          ),
          "text",
        );
        await checkWidth(p, "home");
        await url(p, "#build");
        check((await both(p, "m", "yd")) == d, "builder " + name);
        await url(p, "#new");
        await press(p, "Start free shoot");
        await p.waitForTimeout(200);
        await press(p, "Change setup");
        check((await both(p, "m", "yd")) == d, "round " + name);
        const other = d == "m" ? "yd" : "m";
        await press(p, other);
        await p.getByLabel("Distance", { exact: true }).fill("30");
        await p.waitForTimeout(80);
        check(
          (await stored(p)).rounds[0].currentEnd.distance.unit == other,
          "other unit",
        );
        await press(p, "Done");
        await press(p, "Change setup");
        check((await both(p, "m", "yd")) == other, "typed unit stays");
        await url(p, "#arrows");
        for (const [n, u] of [
          ["None", l],
          ["Inch", "in"],
          ["Cent", "cm"],
        ]) {
          await press(p, "Edit " + n);
          check((await both(p, "in", "cm")) == u, "length " + n + name);
          await press(p, "Cancel");
        }
        await press(p, "Add arrows");
        check((await both(p, "in", "cm")) == l, "new length " + name);
        await url(p, "#arrows/1");
        for (const [n, u] of [
          [1, w],
          [2, "g"],
          [3, "gr"],
        ]) {
          await press(p, "Edit arrow " + n);
          check((await both(p, "gr", "g")) == u, "weight " + n + name);
          await press(p, "Cancel");
        }
        await press(p, "Add an arrow");
        check((await both(p, "gr", "g")) == w, "new weight " + name);
        if (name == "Metric") {
          const s = await stored(p);
          fs.writeFileSync(temp("ua.json"), JSON.stringify(s));
          const q = await openApp();
          await q
            .evaluate(() => {
              location.hash = "#settings";
            })
            .then(() => q.waitForTimeout(150));
          await press(q, "Imperial");
          await importFile(q, temp("ua.json"));
          check(
            (await stored(q)).units == "imperial",
            "import keeps own setting",
          );
          s.units = "cubits";
          fs.writeFileSync(temp("ub.json"), JSON.stringify(s));
          await importFile(q, temp("ub.json"));
          check(/could not be read/.test(await textOf(q)), "bad units");
        }
      }),
    );
  },
);
