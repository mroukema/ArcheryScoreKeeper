require("./lib")(
  "app-name",
  async ({ check, openApp, textOf, importFile, stored, fs, fixture, temp }) => {
    const p = await openApp({ deviceScaleFactor: 2 });
    check(
      (await p.title()) == "Iocheaira" &&
        /^Iocheaira/.test((await textOf(p)).trim()),
      "name",
    );
    await p.screenshot({
      path: temp("r1.png"),
      clip: { x: 0, y: 0, width: 390, height: 260 },
    });
    const v = JSON.parse(fs.readFileSync(fixture("version-8.json")));
    await importFile(p, fixture("version-8.json"));
    const s = await stored(p);
    check(
      s.rounds.length == v.rounds.length && s.app == "ArcheryScoreKeeper",
      "old export still works",
    );
  },
);
