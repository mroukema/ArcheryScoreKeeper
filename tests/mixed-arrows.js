require("./lib")(
  "mixed-arrows",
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
    fixture,
    temp,
    withoutEmpty,
  }) => {
    const arrows = [
      ["1", "Indoor", 9.3],
      ["2", "Outdoor", 3.2],
    ].map(([id, name, diameter]) => ({
      id,
      updated: 1,
      arrow: {
        name,
        diameter,
        length: null,
        shaft: null,
        tip: null,
        fletching: null,
      },
    }));
    const base = JSON.stringify({
      app: "ArcheryScoreKeeper",
      version: 4,
      formats: [],
      arrows,
      defaultArrow: "2",
      arrowParts: [],
      rounds: [],
    });
    const first = (p, t) =>
      p
        .getByRole("button", { name: t, exact: true })
        .first()
        .click()
        .then(() => p.waitForTimeout(70));
    const radii = (p) =>
      p.evaluate(() =>
        [...document.querySelectorAll("#arrowCircle")]
          .map((e) => +(+e.getAttribute("r")).toFixed(3))
          .sort()
          .join(),
      );
    const p = await openApp({}, { archeryRounds: base });
    await follow(p, "Start a new round");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    // one type: nothing about mixing in the way
    await tapTarget(p, 4.5, 0);
    check(
      !/Next arrow/.test(await textOf(p)) &&
        /Arrows: Outdoor, 3\.2 mm\n/.test(await detailsOf(p)),
      "single stays simple",
    );
    await press(p, "Change setup");
    await press(p, "Indoor, 9.3 mm");
    await screenshot(p, "j1");
    await checkWidth(p, "setup");
    await press(p, "Done");
    check(
      /Arrows: Indoor, 9\.3 mm and Outdoor, 3\.2 mm/.test(await detailsOf(p)) &&
        /Next arrow/.test(await textOf(p)),
      "picker appears",
    );
    await tapTarget(p, -4.5, 0);
    check((await radii(p)) == "0.32,0.93", "own size " + (await radii(p)));
    await press(p, "Outdoor, 3.2 mm");
    await tapTarget(p, 0, 4.5);
    await screenshot(p, "j2");
    let s = await stored(p),
      r = s.rounds[0];
    check(
      s.version == 14 &&
        r.arrow.name == "Outdoor" &&
        r.otherArrows.length == 1 &&
        r.currentEnd.positions.map((x) => x.arrow).join() == ",0,",
      "stored by place " + JSON.stringify(r.currentEnd),
    );
    // selecting a score changes that arrow, and only that one
    await press(p, "Arrow 1: 9");
    check(/Arrow 1\n/.test(await textOf(p)), "selected");
    await screenshot(p, "j3");
    await checkWidth(p, "selected");
    await press(p, "Indoor, 9.3 mm");
    r = (await stored(p)).rounds[0];
    check(
      r.currentEnd.positions.map((x) => x.arrow).join() == "0,0," &&
        (await p.getByRole("button", { name: "Arrow 1: 10" }).count()) == 1 &&
        /Next arrow/.test(await textOf(p)) &&
        r.arrow.name == "Outdoor",
      "changed one",
    );
    await press(p, "Arrow 1: 10");
    await press(p, "Arrow 1: 10");
    check(/Next arrow/.test(await textOf(p)), "tap again deselects");
    await press(p, "Arrow 2: 10");
    await press(p, "Remove arrow");
    check(
      (await stored(p)).rounds[0].currentEnd.positions
        .map((x) => x.arrow)
        .join() == "0,",
      "removed the right one",
    );
    // reload keeps it, saving too
    await p.reload();
    await p.waitForTimeout(250);
    check((await radii(p)) == "0.32,0.93", "reload");
    await press(p, "Save end");
    r = (await stored(p)).rounds[0];
    check(
      r.ends[0].shots.map((x) => x.label + (x.arrow ?? "-")).join() == "100,9-",
      "saved end " + JSON.stringify(r.ends[0].shots),
    );
    await tapTarget(p, 0, 0);
    await press(p, "Save end");
    check(/1 Indoor, 1 Outdoor/.test(await textOf(p)), "counts per end");
    await screenshot(p, "j4");
    await checkWidth(p, "card");
    // edit a saved end
    await p.getByRole("button", { name: /^Change end 1/ }).click();
    await p.waitForTimeout(150);
    check((await radii(p)) == "0.32,0.93", "end opened");
    await press(p, "Arrow 2: 9");
    await press(p, "Indoor, 9.3 mm");
    await press(p, "Cancel");
    check(
      (await stored(p)).rounds[0].ends[0].shots[1].label == "9",
      "cancelled",
    );
    await p.getByRole("button", { name: /^Change end 1/ }).click();
    await p.waitForTimeout(150);
    await press(p, "Arrow 2: 9");
    await press(p, "Indoor, 9.3 mm");
    await press(p, "Save changes");
    r = (await stored(p)).rounds[0];
    check(
      r.ends[0].shots.map((x) => x.label + (x.arrow ?? "-")).join() ==
        "100,100" &&
        r.ends[1].shots[0].arrow === undefined &&
        r.arrow.name == "Outdoor",
      "edited end",
    );
    // dragging keeps the type
    await tapTarget(p, -20, 0);
    await first(p, "Indoor, 9.3 mm");
    const box = await p.locator("#TenRingTarget").boundingBox(),
      k = box.width / 90,
      X = box.x + box.width / 2,
      Y = box.y + box.height / 2;
    await p.mouse.move(X - 20 * k, Y);
    await p.mouse.down();
    await p.mouse.move(X - 10 * k, Y, { steps: 4 });
    await p.mouse.up();
    await p.waitForTimeout(80);
    r = (await stored(p)).rounds[0];
    check(
      Math.abs(r.currentEnd.positions[0].x + 10) < 0.6 &&
        r.otherArrows[r.currentEnd.positions[0].arrow].name == "Outdoor" &&
        r.arrow.name == "Indoor",
      "drag " + JSON.stringify(r.currentEnd.positions),
    );
    // files
    fs.writeFileSync(temp("ma.json"), JSON.stringify(await stored(p)));
    const q = await openApp();
    await importFile(q, temp("ma.json"));
    check(
      JSON.stringify(await stored(q)) == JSON.stringify(await stored(p)),
      "import",
    );
    const bad = await stored(p);
    bad.rounds[0].ends[0].shots[0].arrow = 7;
    fs.writeFileSync(temp("mb.json"), JSON.stringify(bad));
    const q2 = await openApp();
    await importFile(q2, temp("mb.json"));
    check(/could not be read/.test(await textOf(q2)), "bad place");
    const v = JSON.parse(fs.readFileSync(fixture("version-4.json"))),
      q3 = await openApp();
    await importFile(q3, fixture("version-4.json"));
    const n = await stored(q3);
    check(
      v.version == 4 &&
        n.version == 14 &&
        n.rounds.length == v.rounds.length &&
        n.rounds.every(
          (x, i) =>
            JSON.stringify(x.ends) == JSON.stringify(v.rounds[i].ends) &&
            JSON.stringify(withoutEmpty(x.arrow)) ==
              JSON.stringify(v.rounds[i].arrow) &&
            !x.otherArrows.length,
        ),
      "version 4",
    );
    // whole round, then finish: all arrows drawn in their own size
    await press(p, "Finish round").catch(() => 0);
    if (await p.getByRole("button", { name: "Finish round" }).count())
      await p.getByRole("button", { name: "Finish round" }).last().click();
    await p.waitForTimeout(100);
    check((await radii(p)) == "0.32,0.93,0.93", "finished " + (await radii(p)));
    check(!/Next arrow/.test(await textOf(p)), "nothing to pick");
    await screenshot(p, "j5");
    await press(p, "Reopen round");
    await press(p, "Change setup");
    await press(p, "Use Indoor for the whole round");
    r = (await stored(p)).rounds[0];
    check(
      !r.otherArrows.length &&
        /Arrows: Indoor, 9\.3 mm\n/.test(await detailsOf(p)) &&
        !/Next arrow/.test(await textOf(p)),
      "whole round",
    );
    // prescribed: no mixing, and a rule for diameters
    const rules = (a, b, x) => ({
        minDiameter: a,
        maxDiameter: b,
        shafts: [],
        tips: [],
        fletchings: [],
        sameAllRound: x,
      }),
      st = {
        target: "tenRing",
        innerX: false,
        distance: null,
        ends: 2,
        arrows: 2,
      };
    const f = JSON.parse(base);
    f.formats = [
      ["7", "Same", rules(null, null, true)],
      ["8", "Thin", rules(null, 7, false)],
    ].map(([id, name, arrowRules]) => ({
      id,
      updated: 1,
      format: { name, stages: [st], arrowRules },
    }));
    const w = await openApp(
      { viewport: { width: 320, height: 640 } },
      { archeryRounds: JSON.stringify(f) },
    );
    await follow(w, "Start a new round");
    await press(w, "Start Same");
    await w.waitForTimeout(200);
    await tapTarget(w, 4.5, 0);
    check(
      !(await w.getByRole("button", { name: /^Arrow 1/ }).count()),
      "same: no picking",
    );
    await press(w, "Change setup");
    await press(w, "Indoor, 9.3 mm");
    r = (await stored(w)).rounds[0];
    check(
      r.arrow.name == "Indoor" &&
        !r.otherArrows.length &&
        r.currentEnd.positions.length == 1,
      "same: changes all placed",
    );
    await press(w, "Done");
    await tapTarget(w, 0, 0);
    await press(w, "Save end");
    check(/fixed for this round/.test(await detailsOf(w)), "same: fixed");
    await follow(w, "Home");
    await follow(w, "Start a new round");
    await press(w, "Start Thin");
    await w.waitForTimeout(200);
    await tapTarget(w, 4.5, 0);
    await tapTarget(w, 0, 0);
    await press(w, "Arrow 1: 9");
    check(
      !(await w.getByRole("button", { name: /Indoor/ }).count()) &&
        (await w.getByRole("button", { name: "Standard, 6.5 mm" }).count()) ==
          1,
      "only allowed",
    );
    await press(w, "Standard, 6.5 mm");
    check(
      (await w.getByRole("button", { name: "Arrow 1: 10" }).count()) == 1,
      "full end: changed",
    );
    await screenshot(w, "j6");
    await checkWidth(w, "320");
    await press(w, "Save end");
    await checkWidth(w, "320 card");
  },
);
