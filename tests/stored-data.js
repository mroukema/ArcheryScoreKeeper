require("./lib")(
  "stored-data",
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
    const v1 = fs.readFileSync(fixture("version-1.json"), "utf8"),
      o = JSON.parse(v1);
    check(o.version == 1, "fixture");
    let p = await openApp({}, { archeryRounds: v1 });
    let t = await textOf(p);
    check(
      /39/.test(t) && /24/.test(t) && !/could not/.test(t),
      "v1 storage " + t,
    );
    await screenshot(p, "d1");
    await follow(p, /Earlier round/);
    check(
      /End 3/.test(await textOf(p)) &&
        (await p.locator("#arrowCircle").count()) == 1,
      "v1 open end",
    );
    await tapTarget(p, 0, 10);
    let s = await stored(p);
    check(
      s.version == 14 &&
        s.rounds.length == 2 &&
        s.rounds.every((r) => r.format === null),
      "upgraded",
    );
    for (const r of o.rounds) {
      const m = s.rounds.find((x) => x.id == r.id);
      check(
        JSON.stringify(m.ends.map((e) => e.shots)) == JSON.stringify(r.ends) &&
          m.ends.every((e) => e.target == r.target && e.innerX == r.innerX) &&
          m.started == r.started,
        "nothing lost " + r.id,
      );
    }
    let q = await openApp();
    await importFile(q, fixture("version-1.json"));
    check(/2 rounds added/.test(await textOf(q)), "v1 import");
    await importFile(q, fixture("version-1.json"));
    check(/2 rounds already here/.test(await textOf(q)), "again");
    const j = await stored(q);
    j.rounds[0].updated += 1e6;
    j.rounds[0].finished = !j.rounds[0].finished;
    fs.writeFileSync(temp("nw.json"), JSON.stringify(j));
    await importFile(q, temp("nw.json"));
    check(
      /1 round updated, 1 round already/.test(await textOf(q)),
      "newest wins",
    );

    {
      const v2 = JSON.parse(fs.readFileSync(fixture("version-2.json")));
      check(v2.version == 2, "v2 fixture");
      const w = await openApp({}, { archeryRounds: JSON.stringify(v2) });
      check(/Club 2x4/.test(await textOf(w)), "v2 storage");
      await importFile(w, fixture("version-1.json"));
      const n = await stored(w);
      const a = v2.rounds[0],
        b = n.rounds.find((r) => r.id == a.id);
      check(
        n.version == 14 &&
          JSON.stringify(a.ends.map((e) => [e.target, e.innerX, e.shots])) ==
            JSON.stringify(b.ends.map((e) => [e.target, e.innerX, e.shots])) &&
          b.format.stages[0].ends == a.format.ends &&
          b.format.stages[0].arrows == a.format.arrows &&
          n.formats[0].format.stages[0].ends == v2.formats[0].format.ends &&
          b.ends[0].distance === null,
        "v2 upgraded",
      );
      await importFile(q, fixture("version-2.json"));
      check(
        /1 round added, .*1 prescribed round added/.test(await textOf(q)),
        "v2 import " + (await textOf(q)),
      );
      const x = await stored(w);
      x.rounds[0].ends[0].distance = { amount: 0, unit: "m" };
      fs.writeFileSync(temp("bdd.json"), JSON.stringify(x));
      await importFile(w, temp("bdd.json"));
      check(/could not be read/.test(await textOf(w)), "bad distance");
    }
    {
      const v = JSON.parse(fs.readFileSync(fixture("version-3.json")));
      check(v.version == 3 && !v.rounds[0].arrow, "v3 fixture");
      const w = await openApp();
      await importFile(w, fixture("version-3.json"));
      const n = await stored(w);
      check(
        n.version == 14 &&
          JSON.stringify(n.rounds[0].ends) ==
            JSON.stringify(
              v.rounds[0].ends.map(({ shots, ...e }) => ({
                ...e,
                size: null,
                shots,
              })),
            ) &&
          n.rounds[0].arrow.diameter == 6.5 &&
          n.formats[0].format.arrowRules.maxDiameter === null,
        "v3 upgraded",
      );
      n.rounds[0].arrow.diameter = 99;
      fs.writeFileSync(temp("bdd.json"), JSON.stringify(n));
      await importFile(w, temp("bdd.json"));
      check(/could not be read/.test(await textOf(w)), "bad diameter");
    }
    const b4 = JSON.stringify(await stored(q));
    for (const b of [
      "x",
      "",
      "[]",
      '{"app":"ArcheryScoreKeeper","version":14,"rounds":[{}],"formats":[]}',
    ]) {
      fs.writeFileSync(temp("bd.json"), b);
      await importFile(q, temp("bd.json"));
      check(/could not be read/.test(await textOf(q)), "bad " + b);
    }
    fs.writeFileSync(
      temp("bd.json"),
      '{"app":"ArcheryScoreKeeper","version":15}',
    );
    await importFile(q, temp("bd.json"));
    check(/newer version/.test(await textOf(q)), "newer");
    check(JSON.stringify(await stored(q)) == b4, "unchanged");
    // oldest formats
    const e = (l, v, x) => ({ label: l, value: v, x, y: 0 });
    for (const [l, re] of [
      [
        [
          [
            { label: "9", value: 9 },
            { label: "X", value: 10 },
          ],
        ],
        /19/,
      ],
      [{ ends: [[e("9", 9, 5)]], currentEnd: [{ x: 0, y: 0 }] }, /9/],
      [
        {
          target: "field",
          innerX: false,
          arrows: 3,
          ends: [[e("5", 5, 5)]],
          currentEnd: [],
        },
        /5/,
      ],
    ]) {
      q = await openApp({}, { archeryScorecard: JSON.stringify(l) });
      check(
        /Earlier round/.test(await textOf(q)) && re.test(await textOf(q)),
        "legacy " + re,
      );
      await q.close();
    }
    // other tab, unreadable, full, delete
    q = await openApp();
    const q2 = await q.context().newPage();
    await q2.goto(address + "#new");
    await q2.waitForTimeout(200);
    await press(q2, "Start free shoot");
    await q.waitForTimeout(250);
    check(/In progress/.test(await textOf(q)), "other tab");
    await press(q2, "Delete round");
    await press(q2, "Delete round");
    await q2.waitForTimeout(200);
    check(
      (await stored(q2)).rounds.length == 0 &&
        /Start a new round/.test(await textOf(q2)),
      "delete",
    );
    q = await openApp({}, { archeryRounds: "{broken" });
    check(
      /could not be read/.test(await textOf(q)) &&
        (await q.evaluate(() => localStorage.archeryRoundsUnreadable)) ==
          "{broken",
      "unreadable",
    );
    await q.evaluate(() => {
      Storage.prototype.setItem = () => {
        throw Error("full");
      };
    });
    await follow(q, "Start a new round");
    await press(q, "Start free shoot");
    await q.waitForTimeout(150);
    check(/could not save/.test(await textOf(q)), "save failure");
  },
);
