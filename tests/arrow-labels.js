require("./lib")(
  "arrow-labels",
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
    const single = (i, color, label) => ({
      id: "1-" + i,
      updated: 1,
      arrow: "1",
      label: label || "" + i,
      weight: null,
      description: "",
      notes: "",
      inUse: true,
      ...(color ? { color } : {}),
    });
    const rd = (target, size, pts, d, x = {}) => ({
      id: "1",
      started: 1,
      updated: 1,
      finished: false,
      format: null,
      arrow: A("In", d),
      otherArrows: [],
      ends: [],
      currentEnd: {
        target,
        innerX: false,
        distance: null,
        size,
        positions: pts.map(([x, y], i) => ({
          x,
          y,
          single: { id: "1-" + (i + 1), label: "" + (i + 1) },
        })),
      },
      ...x,
    });
    const st = (rounds, d = 9.3, colors = [], x = {}) => ({
      archeryRounds: JSON.stringify({
        app: "ArcheryScoreKeeper",
        version: 8,
        formats: [],
        arrowParts: [],
        rounds,
        arrows: [{ id: "1", updated: 1, arrow: A("In", d) }],
        defaultArrow: "1",
        singleArrows: [...Array(12)].map((_, i) => single(i + 1, colors[i])),
        ...x,
      }),
    });
    // boxes measured in the browser: no label on another, on an arrow, or off the target
    const clash = (p) =>
      p.evaluate(() => {
        const s = document
          .querySelector(
            "#FieldTarget,#TenRingTarget,#BearTarget,#SquirrelTarget",
          )
          .getBoundingClientRect();
        const b = [...document.querySelectorAll(".arrowLabel > rect")].map(
          (x) => x.getBoundingClientRect(),
        );
        const c = [...document.querySelectorAll("#arrowCircle")].map((x) =>
          x.getBoundingClientRect(),
        );
        let n = [];
        b.forEach((r, i) => {
          if (
            r.left < s.left - 1 ||
            r.right > s.right + 1 ||
            r.top < s.top - 1 ||
            r.bottom > s.bottom + 1
          )
            n.push("off");
          b.forEach((q, j) => {
            if (
              j > i &&
              r.left < q.right &&
              q.left < r.right &&
              r.top < q.bottom &&
              q.top < r.bottom
            )
              n.push("labels");
          });
          c.forEach((a) => {
            const x = (a.left + a.right) / 2,
              y = (a.top + a.bottom) / 2,
              dx = Math.max(r.left - x, 0, x - r.right),
              dy = Math.max(r.top - y, 0, y - r.bottom);
            if (Math.hypot(dx, dy) < a.width / 2) n.push("arrow");
          });
        });
        return [b.length, n.join()];
      });
    let seed = 7;
    const rnd = () => (seed = (seed * 16807) % 2147483647) / 2147483647;
    const group = (n, s, cx = 0, cy = 0) => {
      const o = [];
      while (o.length < n) {
        const q = [cx + (rnd() - 0.5) * s, cy + (rnd() - 0.5) * s];
        if (o.every((z) => Math.hypot(z[0] - q[0], z[1] - q[1]) > 1.9))
          o.push(q);
      }
      return o;
    };
    await Promise.all(
      [
        ["tenRing", 40, group(6, 6), 9.3],
        ["tenRing", 40, group(12, 11), 9.3],
        ["tenRing", 122, group(6, 9), 3.2],
        ["tenRing", 40, group(6, 8, 40, -10), 9.3],
        ["field", 40, group(6, 8, -34, 30), 9.3],
        ["bear", 84.1, group(3, 5), 9.3],
      ].map(async ([t, z, g, d]) => {
        const q = await openApp(
          { viewport: { width: 320, height: 700 } },
          st([rd(t, z, g, d)], d),
        );
        await url(q, "#round/1");
        const [n, c] = await clash(q);
        check(n == g.length && !c, "clear " + t + z + " " + n + " " + c);
        if (g.length == 12) await screenshot(q, "l1");
        await q.close();
      }),
    );
    // colors
    const p = await openApp({}, st([]));
    await url(p, "#arrows/1");
    await press(p, "Edit arrow 1");
    await press(p, "Blue");
    await screenshot(p, "l2");
    await checkWidth(p, "form");
    await press(p, "Save arrow");
    await press(p, "Edit arrow 2");
    await press(p, "Yellow");
    await press(p, "Save arrow");
    let s = await stored(p);
    check(
      s.version == 14 &&
        s.singleArrows.find((x) => x.label == "1").color == "blue" &&
        s.singleArrows.find((x) => x.label == "3").color === null,
      "chosen",
    );
    await url(p, "#new");
    await press(p, "Start free shoot");
    await p.waitForTimeout(200);
    await tapTarget(p, 0, 0);
    await tapTarget(p, 3, 0);
    await tapTarget(p, 0, 3);
    const fills = () =>
      p.evaluate(() =>
        [...document.querySelectorAll("g:has(> #arrowCircle)")]
          .map(
            (x) =>
              x.querySelector("#arrowCircle").getAttribute("fill") +
              (x.querySelector("#Center") ? "+" : ""),
          )
          .sort()
          .join(" "),
      );
    check(
      (await fills()) == "rgb(24,90,219)+ rgb(255,224,50)+ rgb(255,255,255)+",
      "fills " + (await fills()),
    );
    s = await stored(p);
    check(
      s.rounds[0].currentEnd.positions[0].single.color == "blue" &&
        !("color" in s.rounds[0].currentEnd.positions[2].single),
      "kept in shot",
    );
    await screenshot(p, "l3");
    // labels of other arrows stay while one is dragged, and nothing overlaps after
    const pos = () =>
      p.evaluate(() =>
        Object.fromEntries(
          [...document.querySelectorAll(".arrowLabel")].map((x) => [
            x.textContent,
            x.getAttribute("transform"),
          ]),
        ),
      );
    const bx = await p.locator("#TenRingTarget").boundingBox(),
      k = bx.width / 90,
      cx = bx.x + bx.width / 2,
      cy = bx.y + bx.height / 2;
    await p.mouse.move(cx, cy);
    await p.mouse.down();
    await p.mouse.move(cx + 20 * k, cy - 10 * k, { steps: 3 });
    await p.waitForTimeout(60);
    const a1 = await pos();
    await p.mouse.move(cx + 2 * k, cy + 8 * k, { steps: 3 });
    await p.waitForTimeout(60);
    const a2 = await pos();
    check(a1[2] == a2[2] && a1[3] == a2[3] && a1[1] != a2[1], "steady");
    await p.mouse.up();
    await p.waitForTimeout(60);
    check(!(await clash(p))[1], "after drag");
    // the switch
    await press(p, "Change setup");
    await screenshot(p, "l4");
    await press(p, "Hide");
    await press(p, "Done");
    check(
      (await p.locator(".arrowLabel").count()) == 0 &&
        /rgb\(24,90,219\)/.test(await fills()),
      "hidden, colors stay",
    );
    await screenshot(p, "l5");
    check((await stored(p)).showArrowLabels === false, "saved");
    await p.reload();
    await p.waitForTimeout(250);
    check((await p.locator(".arrowLabel").count()) == 0, "remembered");
    await tapTarget(p, -10, -10);
    s = await stored(p);
    check(
      s.rounds[0].currentEnd.positions[3].single.label == "4",
      "still tracked",
    );
    await press(p, "Save end");
    await p.getByRole("button", { name: "Finish round" }).click();
    await p.waitForTimeout(100);
    check(
      (await p.locator(".arrowLabel").count()) == 0 &&
        (await p.locator("#arrowCircle").count()) == 4,
      "finished hidden",
    );
    await url(p, "");
    await p
      .evaluate(() => {
        location.hash = "#settings";
      })
      .then(() => p.waitForTimeout(150));
    await screenshot(p, "u1");
    await checkWidth(p, "settings");
    await press(p, "Show");
    const id = (await stored(p)).rounds[0].id;
    await url(p, "#round/" + id);
    check((await p.locator(".arrowLabel").count()) == 4, "shown again");
    await screenshot(p, "l6");
    // recolor and uncolor reach rounds
    await url(p, "#arrows/1");
    await press(p, "Edit arrow 1");
    await press(p, "None");
    await press(p, "Save arrow");
    check(
      !("color" in (await stored(p)).rounds[0].ends[0].shots[0].single),
      "uncolored",
    );
    // more than twelve in the overview
    const shots = group(13, 40).map(([x, y], i) => ({
      label: "1",
      value: 1,
      x,
      y,
      single: {
        id: "1-" + ((i % 12) + 1),
        label: "" + ((i % 12) + 1),
        color: "green",
      },
    }));
    const r = rd("tenRing", 40, [], 9.3, {
      finished: true,
      ends: [
        { target: "tenRing", innerX: false, distance: null, size: 40, shots },
      ],
    });
    const q = await openApp({}, st([r], 9.3, Array(12).fill("green")));
    await url(q, "#round/1");
    check(
      (await q.locator(".arrowLabel").count()) == 0 &&
        (await q.locator('#arrowCircle[fill="rgb(20,128,60)"]').count()) == 13,
      "many",
    );
    // hidden in the magnifier too
    const w = await openApp(
      { hasTouch: true },
      st([rd("tenRing", 40, [[0, 0]], 9.3)], 9.3, [], {
        showArrowLabels: false,
      }),
    );
    await url(w, "#round/1");
    const c = await w.context().newCDPSession(w);
    const hold = async (f) => {
      const r = await w.locator("#TenRingTarget").boundingBox();
      await c.send("Input.dispatchTouchEvent", {
        type: "touchStart",
        touchPoints: [{ x: r.x + 220, y: r.y + 250 }],
      });
      await w.waitForTimeout(600);
      if (f) await w.screenshot({ path: temp(f + ".png") });
      const n =
        (await w.locator("#Lens").count()) +
        "/" +
        (await w.locator("#Lens .arrowLabel").count());
      await c.send("Input.dispatchTouchEvent", {
        type: "touchEnd",
        touchPoints: [],
      });
      await w.waitForTimeout(80);
      return n;
    };
    check((await hold()) == "1/0", "lens hidden");
    await press(w, "Change setup");
    await press(w, "Show");
    await press(w, "Done");
    check((await hold("l7")) == "1/1", "lens shown");
    // files
    s = await stored(p);
    fs.writeFileSync(temp("la.json"), JSON.stringify(s));
    const q1 = await openApp();
    await importFile(q1, temp("la.json"));
    check(
      JSON.stringify((await stored(q1)).singleArrows) ==
        JSON.stringify(s.singleArrows),
      "import",
    );
    s.singleArrows[0].color = "beige";
    fs.writeFileSync(temp("lb.json"), JSON.stringify(s));
    const q2 = await openApp();
    await importFile(q2, temp("lb.json"));
    check(/could not be read/.test(await textOf(q2)), "bad color");
    const v = JSON.parse(fs.readFileSync(fixture("version-7.json"))),
      q3 = await openApp();
    await importFile(q3, fixture("version-7.json"));
    const m = await stored(q3);
    check(
      v.version == 7 &&
        m.version == 14 &&
        m.showArrowLabels &&
        JSON.stringify(m.rounds.map((r) => r.ends)) ==
          JSON.stringify(v.rounds.map((r) => r.ends)),
      "version 7",
    );
  },
);
