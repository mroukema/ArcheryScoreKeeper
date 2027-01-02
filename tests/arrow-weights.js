require("./lib")(
  "arrow-weights",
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
    withoutEmpty,
  }) => {
    const url = (p, u) =>
      p
        .goto("about:blank")
        .then(() => p.goto(address + u))
        .then(() => p.waitForTimeout(250));
    const field = (p, l) => p.getByLabel(l, { exact: true });
    const fill = async (p, l, v) => {
      await field(p, l).fill(v);
      await p.waitForTimeout(60);
    };
    const unit = async (p, l, u) => {
      await field(p, l)
        .locator(
          "xpath=following::*[@role='button' and normalize-space()='" +
            u +
            "'][1]",
        )
        .click();
      await p.waitForTimeout(60);
    };
    const canSave = (p, b) => p.getByRole("button", { name: b }).count();

    const p = await openApp({ viewport: { width: 320, height: 700 } });
    await url(p, "#arrows");
    await press(p, "Add arrows");
    await fill(p, "Name", "X10");
    await fill(p, "Diameter in mm", "5.5");
    check(
      (await canSave(p, "Save arrows")) == 1,
      "weights and spine are optional",
    );
    await fill(p, "Total weight", "20");
    check(
      /The weight has to be from 50 to 2000 gr/.test(await textOf(p)) &&
        !(await canSave(p, "Save arrows")),
      "total too light",
    );
    await fill(p, "Total weight", "heavy");
    check(
      /Enter the weight as a number/.test(await textOf(p)),
      "total not a number",
    );
    await fill(p, "Total weight", "350");
    await fill(p, "Tip weight", "5");
    check(
      /The tip weight has to be from 10 to 1000 gr/.test(await textOf(p)),
      "tip too light",
    );
    await unit(p, "Tip weight", "g");
    check((await canSave(p, "Save arrows")) == 1, "tip in grams");
    await unit(p, "Tip weight", "gr");
    await fill(p, "Tip weight", "120,5");
    await fill(p, "Spine", "1234567890123");
    check(/spine can have up to 12/.test(await textOf(p)), "long spine");
    await fill(p, "Spine", " 45-50 lb ");
    await press(p, "Target point");
    await screenshot(p, "w1");
    await checkWidth(p, "form");
    await press(p, "Save arrows");
    let s = await stored(p);
    const a = s.arrows[0].arrow;
    check(
      s.version == 14 &&
        a.spine == "45-50 lb" &&
        JSON.stringify([a.weight, a.tipWeight]) ==
          '[{"amount":350,"unit":"gr"},{"amount":120.5,"unit":"gr"}]',
      "saved " + JSON.stringify(a),
    );
    check(
      /5\.5 mm, spine 45-50 lb, 350 gr, 120\.5 gr target point/.test(
        await textOf(p),
      ),
      "described " + (await textOf(p)),
    );
    await screenshot(p, "w2");
    await press(p, "Edit X10");
    check(
      (await field(p, "Spine").inputValue()) == "45-50 lb" &&
        (await field(p, "Total weight").inputValue()) == "350" &&
        (await field(p, "Tip weight").inputValue()) == "120.5",
      "edit",
    );
    await press(p, "Cancel");

    // what each arrow really weighs
    await p.getByRole("link", { name: "Numbers of X10" }).click();
    await p.waitForTimeout(200);
    await fill(p, "How many arrows do you have?", "4");
    await press(p, "Number them 1 to 4");
    const weigh = async (n, w, u) => {
      await press(p, "Edit arrow " + n);
      await fill(p, "Measured weight", w);
      if (u) await unit(p, "Measured weight", u);
      if (n == 1) {
        check(/meant to weigh 350 gr/.test(await textOf(p)), "target shown");
        await screenshot(p, "w3");
        await checkWidth(p, "single");
      }
      await press(p, "Save arrow");
    };
    await weigh(1, "351.2");
    await weigh(2, "348");
    await weigh(3, "22.68", "g");
    const t = await textOf(p);
    check(
      /351\.2 gr, 1\.2 gr over target/.test(t) &&
        /348 gr, 2 gr under target/.test(t) &&
        /22\.68 g, on target/.test(t),
      "compared " + t,
    );
    check(
      (t.match(/(over|under|on) target/g) || []).length == 3,
      "nothing for an arrow that was not weighed",
    );
    await screenshot(p, "w4");
    await checkWidth(p, "numbered");
    s = await stored(p);
    check(
      s.singleArrows
        .map((x) => x.weight && x.weight.amount + x.weight.unit)
        .join() == "351.2gr,348gr,22.68g,",
      "measured weights saved",
    );

    // a round keeps what the arrows were
    await url(p, "#new");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    await tapTarget(p, 0, 0);
    await press(p, "Save end");
    const before = JSON.stringify((await stored(p)).rounds[0].arrow);
    check(/"spine":"45-50 lb"/.test(before), "in the round");
    await url(p, "#arrows");
    await press(p, "Edit X10");
    await fill(p, "Total weight", "");
    await fill(p, "Spine", "500");
    await press(p, "Save arrows");
    s = await stored(p);
    check(
      s.arrows[0].arrow.weight === null &&
        JSON.stringify(s.rounds[0].arrow) == before,
      "round unchanged",
    );
    await p.getByRole("link", { name: "Numbers of X10" }).click();
    await p.waitForTimeout(200);
    check(
      /351\.2 gr/.test(await textOf(p)) &&
        !/(over|under|on) target/.test(await textOf(p)),
      "no target, no comparison",
    );

    // export and import
    const q = await openApp();
    fs.writeFileSync(temp("w.json"), JSON.stringify(s));
    await importFile(q, temp("w.json"));
    check(JSON.stringify(await stored(q)) == JSON.stringify(s), "import");
    for (const [what, change] of [
      ["tip", (x) => (x.tipWeight = { amount: 1, unit: "gr" })],
      ["unit", (x) => (x.weight = { amount: 300, unit: "oz" })],
      ["spine", (x) => (x.spine = "1234567890123")],
    ]) {
      const c = JSON.parse(JSON.stringify(s));
      change(c.arrows[0].arrow);
      fs.writeFileSync(temp("bad.json"), JSON.stringify(c));
      await importFile(q, temp("bad.json"));
      check(/could not be read/.test(await textOf(q)), "refused " + what);
    }

    // from before there were weights
    const old = JSON.parse(fs.readFileSync(fixture("version-12.json")));
    const o = await openApp({}, { archeryRounds: JSON.stringify(old) });
    await url(o, "#settings");
    await press(o, "Metric");
    const n = await stored(o);
    check(
      old.version == 12 &&
        n.version == 14 &&
        JSON.stringify(withoutEmpty(n.arrows)) == JSON.stringify(old.arrows) &&
        JSON.stringify(withoutEmpty(n.rounds)) == JSON.stringify(old.rounds) &&
        JSON.stringify(n.singleArrows) == JSON.stringify(old.singleArrows),
      "version 12 upgraded",
    );
    check(
      n.arrows.every(
        ({ arrow }) =>
          arrow.spine === "" &&
          arrow.weight === null &&
          arrow.tipWeight === null,
      ),
      "nothing made up",
    );
    await url(o, "#arrows");
    await press(o, "Add arrows");
    await fill(o, "Name", "G");
    await fill(o, "Diameter in mm", "6");
    await fill(o, "Total weight", "22");
    await fill(o, "Tip weight", "7");
    await press(o, "Save arrows");
    const g = (await stored(o)).arrows.find((x) => x.arrow.name == "G").arrow;
    check(g.weight.unit == "g" && g.tipWeight.unit == "g", "units setting");
  },
);
