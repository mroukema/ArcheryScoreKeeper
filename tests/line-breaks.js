require("./lib")(
  "line-breaks",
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
    const choose = async (p, question, answer) => {
      await p
        .getByText(question, { exact: true })
        .locator(
          `xpath=following::*[@role='button' and normalize-space()='${answer}'][1]`,
        )
        .click();
      await p.waitForTimeout(80);
    };
    const X = "An arrow touching the X line",
      LINES = "An arrow touching any other line";

    // A 6.5 mm arrow on a target of 40 cm has a radius of 0.65. The lines are at 1.9 (X), 3.9, 7.9 ... 39.9 on
    // the ten ring, and at 3.5 (X), 7.5, 15.5 ... 39.5 on the field target.
    const arrow = {
      name: "Standard",
      diameter: 6.5,
      length: null,
      spine: "",
      weight: null,
      tipWeight: null,
      shaft: null,
      tip: null,
      fletching: null,
    };
    const places = {
      tenRing: [0, 1.5, 2.3, 3, 3.5, 4.3, 5, 39, 39.5, 40.3, 41],
      field: [0, 3.1, 3.9, 5, 7.1, 7.9, 9, 38, 39.1, 39.9, 41],
    };
    const want = {
      // innerX, linesDown
      "tenRing false false": "X X X 10 10 10 9 1 1 1 M",
      "tenRing true false": "X 10 10 10 10 10 9 1 1 1 M",
      "tenRing false true": "X X X 10 9 9 9 1 M M M",
      "tenRing true true": "X 10 10 10 9 9 9 1 M M M",
      "field false false": "X X X 5 5 5 4 1 1 1 M",
      "field true false": "X 5 5 5 5 5 4 1 1 1 M",
      "field false true": "X X X 5 4 4 4 1 M M M",
      "field true true": "X 5 5 5 4 4 4 1 M M M",
    };
    const rounds = Object.keys(want).map((key, i) => {
      const [target, innerX, linesDown] = key.split(" ");
      return {
        id: String(i + 1),
        started: i + 1,
        updated: i + 1,
        finished: false,
        format: null,
        arrow,
        tracksSingles: true,
        otherArrows: [],
        bows: [],
        ends: [],
        currentEnd: {
          target,
          innerX: innerX == "true",
          linesDown: linesDown == "true",
          distance: null,
          size: 40,
          positions: places[target].map((x) => ({ x: x * 0.6, y: x * 0.8 })),
        },
      };
    });
    const a = await openApp(
      {},
      {
        archeryRounds: JSON.stringify({
          app: "ArcheryScoreKeeper",
          version: 16,
          rounds,
          formats: [],
        }),
      },
    );
    for (const [i, key] of Object.keys(want).entries()) {
      await url(a, "#round/" + (i + 1));
      await press(a, "Save end");
      await a.waitForTimeout(80);
      const got = (await stored(a)).rounds
        .find((r) => r.id == i + 1)
        .ends[0].shots.map((s) => s.label)
        .join(" ");
      check(got == want[key], key + ": " + got);
    }

    // choosing it, in a free shoot
    const p = await openApp({ viewport: { width: 320, height: 700 } });
    await url(p, "#new");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    const total = async () => (await textOf(p)).match(/End \d+\n+(\d+)/)[1];
    await tapTarget(p, 4, 0);
    check((await total()) == "10", "up at first");
    check(
      !/scores down/.test(await textOf(p)),
      "nothing told of the usual rule",
    );
    await press(p, "Change setup");
    await choose(p, LINES, "Scores down");
    await screenshot(p, "l1");
    await checkWidth(p, "setup");
    check((await total()) == "9", "scored again");
    await choose(p, X, "Scores up");
    let s = await stored(p);
    check(
      s.rounds[0].currentEnd.linesDown === true &&
        s.rounds[0].currentEnd.innerX === false,
      "the X on its own",
    );
    await press(p, "Done");
    check(
      /An arrow touching a line scores down, but up at the X\./.test(
        await textOf(p),
      ),
      "told when shooting",
    );
    await press(p, "Save end");
    await tapTarget(p, 4, 0);
    check((await total()) == "9", "stays for the next end");
    await press(p, "Change setup");
    await choose(p, LINES, "Scores up");
    await press(p, "Done");
    await press(p, "Save end");
    s = await stored(p);
    check(
      s.rounds[0].ends
        .map((e) => e.shots[0].label + (e.linesDown ? " down" : ""))
        .join() == "9 down,10",
      "each end its own",
    );
    check(
      /line breaks score down in some ends/.test(await detailsOf(p)),
      "in the details",
    );
    await press(p, "Change setup");
    await press(p, "Squirrel");
    check(
      (await p
        .getByText("An arrow touching a line", { exact: true })
        .count()) == 1 && !(await p.getByText(X).count()),
      "animals have no X",
    );
    await choose(p, "An arrow touching a line", "Scores down");
    await press(p, "Done");

    // in a prescribed round
    await url(p, "#build");
    await p.getByLabel("Name", { exact: true }).fill("Strict");
    await choose(p, LINES, "Scores down");
    await screenshot(p, "l2");
    await checkWidth(p, "build");
    await p.getByRole("button", { name: /^Save/ }).click();
    await p.waitForTimeout(150);
    s = await stored(p);
    check(
      s.formats[0].format.stages[0].linesDown === true &&
        /Strict[\s\S]*line breaks score down/.test(await textOf(p)),
      "prescribed " + (await textOf(p)).slice(0, 600),
    );
    await press(p, "Start Strict");
    await p.waitForTimeout(200);
    check(
      (await stored(p)).rounds.some((r) => r.format && r.currentEnd.linesDown),
      "used when shot",
    );

    // export and import
    s = await stored(p);
    const q = await openApp();
    fs.writeFileSync(temp("l.json"), JSON.stringify(s));
    await importFile(q, temp("l.json"));
    check(JSON.stringify(await stored(q)) == JSON.stringify(s), "import");
    s.rounds[0].currentEnd.linesDown = "yes";
    fs.writeFileSync(temp("bad.json"), JSON.stringify(s));
    await importFile(q, temp("bad.json"));
    check(/could not be read/.test(await textOf(q)), "refused");

    const old = JSON.parse(fs.readFileSync(fixture("version-15.json")));
    const o = await openApp({}, { archeryRounds: JSON.stringify(old) });
    await url(o, "#settings");
    await press(o, "Metric");
    await o.waitForTimeout(100);
    const n = await stored(o);
    check(
      old.version == 15 &&
        n.version == 16 &&
        JSON.stringify(n.rounds) == JSON.stringify(old.rounds),
      "version 15 upgraded",
    );
  },
);
