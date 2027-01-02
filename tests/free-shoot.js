require("./lib")(
  "free-shoot",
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
    face,
  }) => {
    const p = await openApp();
    await follow(p, "Start a new round");
    await screenshot(p, "n1");
    await checkWidth(p, "new");
    await p.evaluate(() => {
      const x = [...document.querySelectorAll("[role=button]")].find(
        (e) => e.innerText == "Start free shoot",
      );
      x.click();
      x.click();
    });
    await p.waitForTimeout(300);
    let s = await stored(p);
    check(
      s.version == 16 && s.rounds.length == 1 && s.rounds[0].format === null,
      "one free round",
    );
    check(
      !(await p.getByRole("button", { name: "Save end", exact: true }).count()),
      "empty end not saveable",
    );
    await tapTarget(p, 0, 0);
    check(
      await p.getByRole("button", { name: "Save end", exact: true }).count(),
      "one arrow is enough",
    );
    await press(p, "Save end");
    for (const a of [
      [0, 0],
      [0, -10],
      [6, 0],
      [14, 0],
    ])
      await tapTarget(p, ...a);
    await press(p, "Remove arrow");
    s = await stored(p);
    check(s.rounds[0].currentEnd.positions.length == 3, "removed last");
    // select the 2nd with the mouse, remove it
    await tapTarget(p, 0, -10);
    await press(p, "Remove arrow");
    s = await stored(p);
    check(
      s.rounds[0].currentEnd.positions.length == 2 &&
        !s.rounds[0].currentEnd.positions.some((a) => a.y < -5),
      "removed selected " + JSON.stringify(s.rounds[0].currentEnd),
    );
    await face(p, "Field");
    check(
      (await p.locator("#FieldTarget").count()) == 1 &&
        (await stored(p)).rounds[0].currentEnd.target == "field" &&
        /\n5\n/.test(await textOf(p)),
      "face changed, rescored",
    );
    await p.reload();
    await p.waitForTimeout(250);
    check((await p.locator("#FieldTarget").count()) == 1, "face kept");
    await press(p, "Save end");
    for (let i = 0; i < 14; i++) await tapTarget(p, -26 + i * 4, 12);
    await screenshot(p, "n2");
    await checkWidth(p, "many");
    await press(p, "Save end");
    s = await stored(p);
    const E = s.rounds[0].ends;
    check(
      E.map((e) => e.shots.length) == "1,2,14" &&
        E.map((e) => e.target) == "tenRing,field,field",
      "ends mixed " + JSON.stringify(E.map((e) => [e.target, e.shots.length])),
    );
    await tapTarget(p, 0, 20);
    await p.getByRole("button", { name: /Change end 1:/ }).click();
    await p.waitForTimeout(150);
    check(
      (await p.locator("#TenRingTarget").count()) == 1,
      "edit shows own face",
    );
    await tapTarget(p, 20, 0);
    await face(p, "Field");
    await screenshot(p, "n3");
    check(
      (await stored(p)).rounds[0].ends[0].target == "tenRing",
      "edit not stored yet",
    );
    await press(p, "Cancel");
    check(
      (await p.locator("#FieldTarget").count()) == 1 &&
        /End 4/.test(await textOf(p)),
      "cancel restores",
    );
    await p.getByRole("button", { name: /Change end 1:/ }).click();
    await p.waitForTimeout(150);
    await tapTarget(p, 0, 6);
    await press(p, "Save changes");
    s = await stored(p);
    check(
      s.rounds[0].ends[0].shots.length == 2 &&
        s.rounds[0].currentEnd.positions.length == 1,
      "arrow added to saved end",
    );
    await press(p, "Finish round");
    check(/There is 1 arrow on the target/.test(await textOf(p)), "asks");
    await press(p, "Finish round");
    await screenshot(p, "n4");
    await follow(p, "Home");
    check(
      /Free shoot[\s\S]*3 ends, 18 arrows/.test(await textOf(p)),
      "home text " + (await textOf(p)),
    );
    // next free shoot starts with last rules
    await follow(p, "Start a new round");
    await press(p, "Start free shoot");
    await p.waitForTimeout(150);
    check((await p.locator("#FieldTarget").count()) == 1, "last face");
    await press(p, "Change setup");
    await p.getByRole("button", { name: "Scores up" }).first().click();
    await press(p, "Done");
    check(
      (await stored(p)).rounds.some(
        (r) => !r.finished && r.currentEnd.innerX === false,
      ),
      "x rule",
    );
  },
);
