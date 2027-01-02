require("./lib")(
  "prescribed-rounds",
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
    temp,
    address,
  }) => {
    const p = await openApp();
    await follow(p, "Start a new round");
    await follow(p, "Create a prescribed round");
    check(
      !(await p.getByRole("button", { name: "Save prescribed round" }).count()),
      "name needed",
    );
    await p.getByLabel("Name").fill("  Club 2x4 ");
    await press(p, "Field");
    await p.getByLabel("Ends", { exact: true }).fill("99");
    await p.waitForTimeout(80);
    check(
      /From 1 to 60/.test(await textOf(p)) &&
        !(await p
          .getByRole("button", { name: "Save prescribed round" })
          .count()),
      "limits",
    );
    await p.getByLabel("Ends", { exact: true }).fill("3");
    await press(p, "Fewer: Ends");
    await press(p, "More: Arrows per end");
    await p.waitForTimeout(80);
    check(/Maximum score 40/.test(await textOf(p)), "max " + (await textOf(p)));
    await screenshot(p, "m1");
    await checkWidth(p, "build");
    await p.evaluate(() => {
      const x = [...document.querySelectorAll("[role=button]")].find(
        (e) => e.innerText == "Save prescribed round",
      );
      x.click();
      x.click();
    });
    await p.waitForTimeout(250);
    let s = await stored(p);
    check(
      s.formats.length == 1 &&
        s.formats[0].format.name == "Club 2x4" &&
        s.formats[0].format.stages[0].ends == 2,
      "saved once",
    );
    await screenshot(p, "m2");
    await press(p, "Start Club 2x4");
    await p.waitForTimeout(200);
    let t = await textOf(p);
    check(
      /Club 2x4/.test(t) &&
        /End 1 of 2/.test(t) &&
        !/X line/.test(t) &&
        !(await p.getByRole("button", { name: "Ten ring" }).count()),
      "fixed rules",
    );
    for (let i = 0; i < 5; i++) await tapTarget(p, i * 5, 0);
    s = await stored(p);
    check(s.rounds[0].currentEnd.positions.length == 4, "4 arrows at most");
    await press(p, "Remove arrow");
    check(/Place 1 more/.test(await textOf(p)), "place more");
    await tapTarget(p, 0, 10);
    await press(p, "Save end");
    await press(p, "Finish round");
    check(
      /There is 1 end still to shoot\. Finish anyway/.test(await textOf(p)),
      "early finish asks",
    );
    await press(p, "Cancel");
    for (let i = 0; i < 4; i++) await tapTarget(p, 0, i);
    await screenshot(p, "m3");
    await press(p, "Save end");
    t = await textOf(p);
    check(
      /All ends are shot/.test(t) && /of 40/.test(t) && !/End 3/.test(t),
      "complete " + t,
    );
    await screenshot(p, "m4");
    await tapTarget(p, 20, 20);
    check(
      (await stored(p)).rounds[0].currentEnd.positions.length == 0,
      "no extra end",
    );
    await p.getByRole("button", { name: /Change end 2:/ }).click();
    await p.waitForTimeout(150);
    check(/Editing end 2/.test(await textOf(p)), "edit when complete");
    await press(p, "Remove arrow");
    check(
      !(await p.getByRole("button", { name: "Save changes" }).count()),
      "incomplete not saveable",
    );
    await tapTarget(p, 0, 12);
    await press(p, "Save changes");
    check(/All ends are shot/.test(await textOf(p)), "back to complete");
    await press(p, "Finish round");
    check(/Reopen round/.test(await textOf(p)), "finished");
    await follow(p, "Home");
    check(/Club 2x4[\s\S]*2 of 2 ends/.test(await textOf(p)), "home");
    // edit format leaves the round alone
    await follow(p, "Start a new round");
    await follow(p, "Edit Club 2x4");
    await p.getByLabel("Name").fill("Renamed");
    await p.getByLabel("Ends", { exact: true }).fill("7");
    await p.waitForTimeout(60);
    await press(p, "Save prescribed round");
    s = await stored(p);
    check(
      s.formats.length == 1 &&
        s.formats[0].format.stages[0].ends == 7 &&
        s.rounds[0].format.name == "Club 2x4" &&
        s.rounds[0].format.stages[0].ends == 2,
      "copy kept",
    );
    // export, import elsewhere
    await p
      .evaluate(() => {
        location.hash = "#settings";
      })
      .then(() => p.waitForTimeout(150));
    const [d] = await Promise.all([
      p.waitForEvent("download"),
      press(p, "Export all rounds"),
    ]);
    await d.saveAs(temp("v4.json"));
    const q = await openApp();
    await q.evaluate(() => {
      location.hash = "#settings";
    });
    await q.waitForTimeout(150);
    const [c] = await Promise.all([
      q.waitForEvent("filechooser"),
      press(q, "Import rounds"),
    ]);
    await c.setFiles(temp("v4.json"));
    await q.waitForTimeout(250);
    check(
      /1 round added, 1 prescribed round added/.test(await textOf(q)),
      "import both",
    );
    check(
      JSON.stringify(await stored(q)) == JSON.stringify(await stored(p)),
      "same",
    );
    await p.goto(address + "#new");
    await p.waitForTimeout(150);
    await follow(p, "Edit Renamed");
    const u = p.url();
    await press(p, "Delete prescribed round");
    await press(p, "Delete");
    await p.waitForTimeout(200);
    s = await stored(p);
    check(
      s.formats.length == 0 &&
        s.rounds.length == 1 &&
        /New round/.test(await textOf(p)),
      "format deleted",
    );
    await p.goto(u);
    await p.waitForTimeout(150);
    check(/Start a new round/.test(await textOf(p)), "deleted url");
    // standard
    await follow(p, "Start a new round");
    await press(p, "Start WA 720 Outdoor");
    await p.waitForTimeout(200);
    t = await detailsOf(p);
    check(/12 ends of 6, maximum 720/.test(t) && /End 1 of 12/.test(t), "720");
  },
);
