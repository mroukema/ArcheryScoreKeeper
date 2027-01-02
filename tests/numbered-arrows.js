require("./lib")(
  "numbered-arrows",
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
    const A = (name, diameter = 9.3) => ({
      name,
      diameter,
      length: null,
      shaft: null,
      tip: null,
      fletching: null,
    });
    const url = (p, u) => p.goto(address + u).then(() => p.waitForTimeout(250));
    const base = (x = {}) => ({
      archeryRounds: JSON.stringify({
        app: "ArcheryScoreKeeper",
        version: 6,
        formats: [],
        arrowParts: [],
        rounds: [],
        arrows: [
          { id: "1", updated: 1, arrow: A("Indoor") },
          { id: "2", updated: 1, arrow: A("Field", 6) },
        ],
        defaultArrow: "1",
        ...x,
      }),
    });
    const labels = (p) =>
      p.evaluate(() =>
        [...document.querySelectorAll("#Lens")].length
          ? "lens"
          : [...document.querySelectorAll(".arrowLabel")]
              .map((x) => x.textContent)
              .join(),
      );
    const tags = (e) =>
      (e.shots || e.positions)
        .map((s) => (s.single ? s.single.label : "-"))
        .join();
    const start = async (p) => {
      await url(p, "#new");
      await press(p, "Start free shoot");
      await p.waitForTimeout(200);
    };
    // nothing changes for others
    const o = await openApp({}, base());
    await start(o);
    await tapTarget(o, 0, 0);
    let t = await textOf(o);
    check(
      !/Arrow numbers|Which arrow/.test(t) &&
        (await o.locator(".arrowLabel").count()) == 0 &&
        (await o.locator("g:has(> #arrowCircle) > #Center").count()) == 1,
      "unobtrusive",
    );
    await press(o, "Change setup");
    check(!/Arrow numbers/.test(await textOf(o)), "setup too");
    // numbering
    const p = await openApp({}, base());
    await url(p, "#arrows");
    await p.getByRole("link", { name: "Numbers of Indoor" }).click();
    await p.waitForTimeout(150);
    check(/How many arrows/.test(await textOf(p)), "asks count");
    const f = p.getByLabel("How many arrows do you have?");
    await f.fill("0");
    check(/From 1 to 99/.test(await textOf(p)), "count");
    await f.fill("4");
    await press(p, "Number them 1 to 4");
    let s = await stored(p);
    check(
      s.version == 14 &&
        s.singleArrows.length == 4 &&
        new Set(s.singleArrows.map((x) => x.id)).size == 4,
      "numbered",
    );
    const edit = async (n) => {
      await press(p, "Edit arrow " + n);
    };
    await edit(2);
    await p.getByLabel("Number", { exact: true }).fill("3");
    check(/already has this number/.test(await textOf(p)), "double");
    await p.getByLabel("Number", { exact: true }).fill("1234");
    check(/up to 3/.test(await textOf(p)), "long");
    await p.getByLabel("Number", { exact: true }).fill("2");
    await p.getByLabel("Measured weight", { exact: true }).fill("9");
    check(/from 50 to 2000 gr/.test(await textOf(p)), "weight");
    await p.getByLabel("Measured weight", { exact: true }).fill("412,5");
    check(!/Description/.test(await textOf(p)), "no description");
    await p.getByLabel("Notes and history").fill("Refletched\nin May");
    await screenshot(p, "n1");
    await checkWidth(p, "form");
    await press(p, "Save arrow");
    s = await stored(p);
    let two = s.singleArrows.find((x) => x.label == "2");
    check(
      two.weight.amount == 412.5 &&
        two.weight.unit == "gr" &&
        two.notes == "Refletched\nin May" &&
        /412\.5 gr/.test(await textOf(p)),
      "details",
    );
    await press(p, "Add an arrow");
    check(
      (await p.getByLabel("Number", { exact: true }).inputValue()) == "5",
      "next number",
    );
    await p.getByLabel("Number", { exact: true }).fill("B");
    await press(p, "Save arrow");
    await edit("B");
    await p.getByRole("button", { name: "No", exact: true }).click();
    await press(p, "Save arrow");
    check(/Not in use/.test(await textOf(p)), "out of use");
    // shooting
    await start(p);
    await tapTarget(p, 0, 0);
    check(
      (await labels(p)) == "1" &&
        (await p.locator("g:has(> #arrowCircle) > #Center").count()) == 1,
      "label and cross " + (await labels(p)),
    );
    await tapTarget(p, 0, 6);
    await tapTarget(p, 0, -14);
    await tapTarget(p, 10, 0);
    s = await stored(p);
    check(tags(s.rounds[0].currentEnd) == "1,2,3,4", "in order");
    await tapTarget(p, 20, 0);
    s = await stored(p);
    check(tags(s.rounds[0].currentEnd) == "1,2,3,4,-", "more than there are");
    await p.getByRole("button", { name: "Arrow 5: " }).click();
    await p.waitForTimeout(80);
    await press(p, "Remove arrow");
    await screenshot(p, "num2");
    await p.getByRole("button", { name: /^Arrow 1: / }).click();
    await p.waitForTimeout(80);
    check(
      /Which arrow was it/.test(await textOf(p)) &&
        !(await p.getByRole("button", { name: "B", exact: true }).count()),
      "choices",
    );
    await screenshot(p, "num3");
    await press(p, "3");
    s = await stored(p);
    check(tags(s.rounds[0].currentEnd) == "3,2,1,4", "swapped");
    await p.getByRole("button", { name: /^Arrow 2: / }).click();
    await p.waitForTimeout(80);
    await press(p, "Unknown");
    check(tags((await stored(p)).rounds[0].currentEnd) == "3,-,1,4", "unknown");
    await p.reload();
    await p.waitForTimeout(250);
    check((await labels(p)).split(",").sort().join() == "1,3,4", "kept");
    await press(p, "Save end");
    // skipped ones are left for the next place
    await tapTarget(p, 0, 0);
    await p.getByRole("button", { name: /^Arrow 1: / }).click();
    await p.waitForTimeout(80);
    await press(p, "2");
    await tapTarget(p, 0, 6);
    await tapTarget(p, 6, 6);
    check(
      tags((await stored(p)).rounds[0].currentEnd) == "2,1,3",
      "next is the first left",
    );
    // other type without numbers, and back
    await p.getByRole("button", { name: /^Arrow 3: / }).click();
    await p.waitForTimeout(80);
    check(/Type of arrow/.test(await textOf(p)), "type too");
    await press(p, "Field, 6 mm");
    s = await stored(p);
    check(tags(s.rounds[0].currentEnd) == "2,1,-", "no numbers on other type");
    await p.getByRole("button", { name: /^Arrow 3: / }).click();
    await p.waitForTimeout(80);
    await press(p, "Indoor, 9.3 mm");
    check(tags((await stored(p)).rounds[0].currentEnd) == "2,1,3", "back");
    // dragging keeps the number
    const bx = await p.locator("#TenRingTarget").boundingBox(),
      k = bx.width / 90,
      cx = bx.x + bx.width / 2,
      cy = bx.y + bx.height / 2;
    await p.mouse.move(cx, cy);
    await p.mouse.down();
    await p.mouse.move(cx + 15 * k, cy, { steps: 4 });
    await p.mouse.up();
    await p.waitForTimeout(80);
    s = await stored(p);
    check(
      tags(s.rounds[0].currentEnd) == "2,1,3" &&
        s.rounds[0].currentEnd.positions[0].x > 10,
      "dragged",
    );
    await press(p, "Save end");
    s = await stored(p);
    check(s.rounds[0].ends.map(tags).join("|") == "3,-,1,4|2,1,3", "ends");
    // saved end
    await p.getByRole("button", { name: /^Change end 1/ }).click();
    await p.waitForTimeout(150);
    await p.getByRole("button", { name: /^Arrow 2: / }).click();
    await p.waitForTimeout(80);
    await press(p, "2");
    await press(p, "Save changes");
    s = await stored(p);
    check(tags(s.rounds[0].ends[0]) == "3,2,1,4", "edited");
    await screenshot(p, "n4");
    // turned off
    await press(p, "Change setup");
    await press(p, "Not in this round");
    await press(p, "Done");
    await tapTarget(p, 0, 0);
    s = await stored(p);
    check(
      s.rounds[0].tracksSingles === false &&
        tags(s.rounds[0].currentEnd) == "-" &&
        !/Which arrow/.test(await textOf(p)),
      "off",
    );
    await press(p, "Save end");
    await press(p, "Change setup");
    await press(p, "Keep track");
    await press(p, "Done");
    await tapTarget(p, 0, 0);
    check(tags((await stored(p)).rounds[0].currentEnd) == "1", "on again");
    await press(p, "Save end");
    // results against a separate count
    s = await stored(p);
    const all = s.rounds[0].ends
        .flatMap((e) => e.shots)
        .filter((x) => x.single),
      avg = (l) => l.reduce((a, x) => a + x.value, 0) / l.length;
    await url(p, "#arrows/1");
    t = (await textOf(p)).replace(/\s+/g, " ");
    for (const n of ["1", "2", "3", "4"]) {
      const own = all.filter((x) => x.single.label == n),
        d = avg(own) - avg(all),
        c = Math.sign(d) * Math.round(Math.abs(d) * 100 + 1e-9);
      const w =
        `${n} ${own.length} ${own.filter((x) => x.label == "X").length} ${avg(own).toFixed(2)} ` +
        (c == 0
          ? "0.00"
          : (c > 0 ? "+" : "−") + (Math.abs(c) / 100).toFixed(2));
      check(
        t.includes(w),
        "result " + w + " in " + t.slice(t.indexOf("Results")),
      );
    }
    check(t.includes(`All ${all.length} `), "total");
    await screenshot(p, "n5");
    // relabel and delete
    await edit(3);
    await p.getByLabel("Number", { exact: true }).fill("3a");
    await press(p, "Save arrow");
    s = await stored(p);
    check(tags(s.rounds[0].ends[0]) == "3a,2,1,4", "relabelled in rounds");
    await edit(4);
    await press(p, "Delete arrow");
    check(/Delete this arrow with its notes/.test(await textOf(p)), "asks");
    await press(p, "Delete");
    s = await stored(p);
    check(
      s.singleArrows.length == 4 && tags(s.rounds[0].ends[0]) == "3a,2,1,4",
      "rounds keep it",
    );
    // files
    fs.writeFileSync(temp("na.json"), JSON.stringify(s));
    const q = await openApp();
    await importFile(q, temp("na.json"));
    check(
      JSON.stringify(await stored(q)) == JSON.stringify(s) &&
        /numbered arrow/.test(await textOf(q)),
      "import " + (await textOf(q)).slice(0, 200),
    );
    const bad = JSON.parse(JSON.stringify(s));
    bad.singleArrows[0].label = "";
    fs.writeFileSync(temp("nb.json"), JSON.stringify(bad));
    const q2 = await openApp();
    await importFile(q2, temp("nb.json"));
    check(/could not be read/.test(await textOf(q2)), "bad file");
    const v = JSON.parse(fs.readFileSync(fixture("version-6.json"))),
      q3 = await openApp();
    await importFile(q3, fixture("version-6.json"));
    const m = await stored(q3);
    check(
      v.version == 6 &&
        m.version == 14 &&
        JSON.stringify(m.rounds.map((r) => r.ends)) ==
          JSON.stringify(v.rounds.map((r) => r.ends)),
      "version 6",
    );
    // descriptions of version 8 are kept in the notes
    {
      const v8 = JSON.parse(fs.readFileSync(fixture("version-8.json")));
      const d = [
        ["Red nock", "Refletched\nin May"],
        ["Blue nock", ""],
        ["", "Old"],
        ["", ""],
      ];
      v8.singleArrows = v8.singleArrows
        .slice(0, 4)
        .map((x, i) => ({ ...x, description: d[i][0], notes: d[i][1] }));
      const want = "Red nock\nRefletched\nin May|Blue nock|Old|";
      const byId = (s) =>
        v8.singleArrows
          .map((x) => s.singleArrows.find((y) => y.id == x.id).notes)
          .join("|");
      fs.writeFileSync(temp("v8d.json"), JSON.stringify(v8));
      const e = await openApp();
      await importFile(e, temp("v8d.json"));
      let z = await stored(e);
      check(
        v8.version == 8 &&
          z.version == 14 &&
          byId(z) == want &&
          z.singleArrows.every((x) => !("description" in x)),
        "description moved",
      );
      const g = await openApp({}, { archeryRounds: JSON.stringify(v8) });
      await url(g, "#arrows/1");
      await press(g, "Edit arrow " + v8.singleArrows[0].label);
      check(
        (await g.getByLabel("Notes and history").inputValue()) ==
          "Red nock\nRefletched\nin May",
        "shown",
      );
      await screenshot(g, "d1");
      await press(g, "Save arrow");
      await g.reload();
      await g.waitForTimeout(250);
      check(byId(await stored(g)) == want, "moved once");
    }
    // deleting the type
    await url(p, "#arrows");
    await press(p, "Edit Indoor");
    await p
      .getByRole("button", { name: /^Delete/ })
      .first()
      .click();
    await p.waitForTimeout(80);
    check(/numbers and notes are deleted too/.test(await textOf(p)), "warns");
    // prescribed, narrow, a dozen, touch lens
    const arrows = [...Array(12)].map((_, i) => ({
      id: "1-" + (i + 1),
      updated: 1,
      arrow: "1",
      label: "" + (i + 1),
      weight: null,
      description: "",
      notes: "",
      inUse: true,
    }));
    const w = await openApp(
      { viewport: { width: 320, height: 640 }, hasTouch: true },
      base({ version: 7, singleArrows: arrows }),
    );
    await url(w, "#new");
    await press(w, "Start WA 18 m Indoor");
    await w.waitForTimeout(200);
    t = (await textOf(w)).replace(/\s+/g, " ");
    await tapTarget(w, 3, 3);
    await tapTarget(w, -5, 2);
    await tapTarget(w, 12, -20);
    await checkWidth(w, "320 round");
    await w.getByRole("button", { name: /^Arrow 2: / }).click();
    await w.waitForTimeout(80);
    await checkWidth(w, "320 choices");
    await screenshot(w, "n6");
    await press(w, "12");
    check(tags((await stored(w)).rounds[0].currentEnd) == "1,12,3", "dozen");
    await press(w, "Remove arrow");
    check(
      tags((await stored(w)).rounds[0].currentEnd) == "1,12",
      "last removed",
    );
    const c = await w.context().newCDPSession(w),
      r = await w.locator("#TenRingTarget").boundingBox(),
      tp = [{ x: r.x + 100, y: r.y + 180 }];
    await c.send("Input.dispatchTouchEvent", {
      type: "touchStart",
      touchPoints: tp,
    });
    await w.waitForTimeout(600);
    check(
      (await w.locator("#Lens .arrowLabel").count()) == 1,
      "number of this arrow in lens",
    );
    await w.screenshot({ path: temp("n7.png") });
    await c.send("Input.dispatchTouchEvent", {
      type: "touchEnd",
      touchPoints: [],
    });
    await url(w, "#arrows");
    await checkWidth(w, "320 arrows");
    await url(w, "#arrows/1");
    await checkWidth(w, "320 numbers");
  },
);
