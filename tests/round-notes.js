require("./lib")(
  "round-notes",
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
    const url = (p, u) =>
      p
        .goto("about:blank")
        .then(() => p.goto(address + u))
        .then(() => p.waitForTimeout(250));
    const button = (p, name) => p.getByRole("button", { name, exact: true });
    const count = (p, name) => button(p, name).count();
    const note = (p) => p.locator("textarea");
    const shot = (p, n) => press(p, `Name shot ${n} in the note`);
    const round = async (p) => (await stored(p)).rounds[0];

    const p = await openApp({ viewport: { width: 320, height: 700 } });
    await url(p, "#new");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);

    // details
    const details = () => button(p, "Details").getAttribute("aria-expanded");
    check(
      !/Arrows: /.test(await textOf(p)) && (await details()) == "false",
      "details closed at first",
    );
    await screenshot(p, "a1");
    await press(p, "Details");
    check(
      /Arrows: Standard, 6\.5 mm/.test(await textOf(p)) &&
        (await details()) == "true",
      "details open",
    );

    // a name
    await press(p, "Rename round");
    const name = p.getByLabel("Name of this round", { exact: true });
    await name.fill("x".repeat(41));
    check(
      /up to 40/.test(await textOf(p)) && !(await count(p, "Save name")),
      "long name",
    );
    await name.fill(" Club night ");
    await screenshot(p, "a2");
    await checkWidth(p, "rename");
    await press(p, "Save name");
    check(
      (await round(p)).name == "Club night" && (await round(p)).format === null,
      "renamed",
    );
    check(
      /^Club night$/m.test(await textOf(p)) &&
        /^Free shoot\s+·\s+\d/m.test(await textOf(p)),
      "what it was started as",
    );

    // a note while shooting
    check(!(await note(p).count()), "no note field in the way");
    await press(p, "Add a note");
    check(
      await note(p).evaluate((e) => e == document.activeElement),
      "ready to type",
    );
    check(!(await count(p, "Name shot 1 in the note")), "no shots yet");
    await tapTarget(p, 0, 0);
    await tapTarget(p, 9, 0);
    await tapTarget(p, 18, 0);
    await shot(p, 1);
    check(
      (await note(p).inputValue()) == "@1 " &&
        (await note(p).evaluate((e) => e == document.activeElement)),
      "first shot named",
    );
    await p.keyboard.type("held for too long");
    await shot(p, 2);
    await shot(p, 3);
    await p.keyboard.type("windy");
    await p.waitForTimeout(150); // the app saves just after showing it
    check(
      (await note(p).inputValue()) == "@1 held for too long\n@2 @3 windy",
      "a line for each remark " + JSON.stringify(await note(p).inputValue()),
    );
    check(
      (await round(p)).currentEnd.note == "@1 held for too long\n@2 @3 windy",
      "kept while shooting",
    );
    check((await details()) == "true", "details stay open");
    await screenshot(p, "a3");
    await checkWidth(p, "note");
    await p.reload();
    await p.waitForTimeout(250);
    check(
      (await note(p).inputValue()) == "@1 held for too long\n@2 @3 windy",
      "after a reload",
    );

    // taking an arrow away
    await press(p, "Remove arrow");
    check(
      (await note(p).inputValue()) == "@1 held for too long\n@2 @3 windy",
      "last arrow removed",
    );
    await tapTarget(p, 18, 0);
    await press(p, "Save end");
    check(
      !(await note(p).count()) &&
        (await round(p)).currentEnd.note === undefined,
      "next end starts without",
    );
    check(
      (await round(p)).ends[0].note == "@1 held for too long\n@2 @3 windy",
      "saved with the end",
    );
    let t = await textOf(p);
    check(
      /Notes\n/.test(t) &&
        /@1 \(X\) held for too long/.test(t) &&
        /@2 \(\d+\) @3 \(\d+\) windy/.test(t),
      "shown with scores " + t,
    );
    check(/Has a note/.test(t), "scorecard tells");
    await tapTarget(p, 0, 9);
    await press(p, "Save end");

    // in an end that is changed
    await p.getByRole("button", { name: /^Change end 2/ }).click();
    await p.waitForTimeout(100);
    check(!(await note(p).count()), "other end has none");
    await press(p, "Add a note");
    await note(p).fill("Not kept");
    await press(p, "Cancel");
    check(
      !(await round(p)).ends[1].note && !(await note(p).count()),
      "cancelled",
    );
    await p.getByRole("button", { name: /^Change end 2/ }).click();
    await p.waitForTimeout(100);
    await press(p, "Add a note");
    // not shots: an address, a number no shot has, a word
    await note(p).fill("me@1.nl @7 @1st @ @1, good\n\n<b>@1</b>");
    await press(p, "Save changes");
    t = await textOf(p);
    check(
      t.includes("me@1.nl @7 @1st @ @1 (") &&
        /\), good/.test(t) &&
        t.includes("<b>@1 ("),
      "only real shots " + t,
    );

    // notes of saved ends
    await press(p, "Edit the note of end 2");
    check(
      !(await p.getByRole("button", { name: /^Change end/ }).count()),
      "one form at a time",
    );
    await note(p).fill("Better");
    await shot(p, 1);
    check((await note(p).inputValue()) == "Better\n@1 ", "new line");
    await screenshot(p, "a4");
    await checkWidth(p, "notes");
    await press(p, "Save note");
    check((await round(p)).ends[1].note == "Better\n@1", "changed");

    // a note without an end
    await press(p, "Add a note");
    await note(p).fill("Loose");
    await press(p, "Finish round");
    check(
      /note for an end that is not saved/.test(await textOf(p)),
      "asks about it",
    );
    await p.getByRole("button", { name: "Finish round" }).last().click();
    await p.waitForTimeout(100);

    // finished rounds
    await press(p, "Add a note to an end");
    await press(p, "End 1");
    check(
      /held for too long/.test(await note(p).inputValue()),
      "has what was there",
    );
    await note(p).fill("");
    await press(p, "Save note");
    check((await round(p)).ends[0].note === undefined, "emptied");
    await press(p, "Edit the note of end 2");
    await note(p).fill("w".repeat(80));
    await press(p, "Save note");
    await checkWidth(p, "long word");
    await screenshot(p, "a5");
    await follow(p, "Home");
    check(
      /Club night\n+Free shoot\s+·/.test(await textOf(p)),
      "name on the home page",
    );
    await screenshot(p, "a6");
    await checkWidth(p, "home");

    // about the whole round, before anything is shot
    const r = await openApp({ viewport: { width: 320, height: 700 } });
    await url(r, "#new");
    await press(r, "Start free shoot");
    await r.waitForTimeout(200);
    check(
      !/Notes\n/.test(await textOf(r)) &&
        !(await count(r, "Add a note to an end")),
      "only a button",
    );
    await press(r, "Add a note to the round");
    check(
      await note(r).evaluate((e) => e == document.activeElement),
      "round note: ready to type",
    );
    await r.keyboard.type("Windy, @1 new string");
    check(
      !(await count(r, "Name shot 1 in the note")),
      "a round has no shots to name",
    );
    await tapTarget(r, 0, 0);
    await press(r, "Save end");
    check(
      (await note(r).inputValue()) == "Windy, @1 new string",
      "still being written after an end",
    );
    await screenshot(r, "b1");
    await checkWidth(r, "round note");
    await press(r, "Save note");
    check(
      (await round(r)).note == "Windy, @1 new string" &&
        (await round(r)).ends[0].note === undefined,
      "round note saved",
    );
    check(
      /Whole round\n+Windy, @1 new string/.test(await textOf(r)) &&
        !(await count(r, "Add a note to the round")),
      "round note shown",
    );
    await press(r, "Add a note to an end");
    await press(r, "End 1");
    await note(r).fill("@1 good");
    await press(r, "Save note");
    check(
      /Whole round[\s\S]*Windy[\s\S]*End 1\n+@1 \(X\) good/.test(
        await textOf(r),
      ),
      "together, the round first",
    );
    await screenshot(r, "b2");
    await press(r, "Finish round");
    await r.waitForTimeout(100);
    const kept = await stored(r);
    const t2 = await openApp();
    fs.writeFileSync(temp("r.json"), JSON.stringify(kept));
    await importFile(t2, temp("r.json"));
    check(
      JSON.stringify(await stored(t2)) == JSON.stringify(kept),
      "round note imported",
    );
    await press(r, "Edit the note of the round");
    await note(r).fill(" ");
    await press(r, "Save note");
    check(
      (await round(r)).note === undefined &&
        (await count(r, "Add a note to the round")) == 1,
      "round note emptied",
    );

    // back to the first name
    await url(p, "#round/" + (await round(p)).id);
    await press(p, "Details");
    await press(p, "Rename round");
    await name.fill("Free shoot");
    await press(p, "Save name");
    check((await round(p)).name === undefined, "its own name again");

    // export and import
    await press(p, "Rename round");
    await name.fill("Again");
    await press(p, "Save name");
    const s = await stored(p);
    const q = await openApp();
    fs.writeFileSync(temp("n.json"), JSON.stringify(s));
    await importFile(q, temp("n.json"));
    check(JSON.stringify(await stored(q)) == JSON.stringify(s), "import");
    for (const [what, change] of [
      ["name", (r) => (r.name = "x".repeat(41))],
      ["note", (r) => (r.ends[0].note = 7)],
    ]) {
      const c = JSON.parse(JSON.stringify(s));
      change(c.rounds[0]);
      fs.writeFileSync(temp("bad.json"), JSON.stringify(c));
      await importFile(q, temp("bad.json"));
      check(/could not be read/.test(await textOf(q)), "refused " + what);
    }

    // an arrow in the middle is removed, in a prescribed round with numbered arrows
    const old = JSON.parse(fs.readFileSync(fixture("version-13.json")));
    const o = await openApp({}, { archeryRounds: JSON.stringify(old) });
    await url(o, "#settings");
    await press(o, "Metric");
    const n = await stored(o);
    check(
      old.version == 13 &&
        n.version == 15 &&
        JSON.stringify(n.rounds) == JSON.stringify(old.rounds),
      "version 13 upgraded",
    );
    const v14 = JSON.parse(fs.readFileSync(fixture("version-14.json")));
    const u = await openApp({}, { archeryRounds: JSON.stringify(v14) });
    await url(u, "#settings");
    await press(u, "Metric");
    await u.waitForTimeout(100);
    const w = await stored(u);
    check(
      v14.version == 14 &&
        w.version == 15 &&
        JSON.stringify(w.rounds) == JSON.stringify(v14.rounds),
      "version 14 upgraded",
    );
    await url(o, "#new");
    await press(o, "Start WA 720 Outdoor");
    await o.waitForTimeout(200);
    await press(o, "Add a note");
    check(
      (await count(o, "Name shot 6 in the note")) == 1,
      "all shots of the end",
    );
    for (const x of [0, 5, 10, 15, 20, 25]) await tapTarget(o, x, 0);
    await note(o).fill("@1 a\n@2 b\n@3 c\n@6 f");
    await o.getByRole("button", { name: /^Arrow 2:/ }).click();
    await o.waitForTimeout(80);
    await press(o, "Remove arrow");
    check(
      (await note(o).inputValue()) == "@1 a\n@6 b\n@2 c\n@5 f",
      "the note follows the shots " +
        JSON.stringify(await note(o).inputValue()),
    );
    await tapTarget(o, 5, 0);
    await press(o, "Save end");
    check(
      /@1 \(X, arrow \w+\) a/.test(await textOf(o)),
      "tells the numbered arrow " + (await textOf(o)),
    );
    await screenshot(o, "a7");
  },
);
