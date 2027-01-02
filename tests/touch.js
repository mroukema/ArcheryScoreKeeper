require("./lib")(
  "touch",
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
    address,
    temp,
  }) => {
    const touch = async (p, x, y, hold, to) => {
      const c = await p.context().newCDPSession(p);
      const d = (type, pts) =>
        c.send("Input.dispatchTouchEvent", { type, touchPoints: pts });
      await d("touchStart", [{ x, y }]);
      await p.waitForTimeout(hold);
      if (to)
        for (let i = 1; i <= 5; i++) {
          await d("touchMove", [
            { x: x + ((to[0] - x) * i) / 5, y: y + ((to[1] - y) * i) / 5 },
          ]);
          await p.waitForTimeout(20);
        }
      const l = await p.locator("#Lens").count();
      await d("touchEnd", []);
      await p.waitForTimeout(150);
      return l;
    };
    await Promise.all(
      [320, 390].map(async (w) => {
        const q = await openApp({
          viewport: { width: w, height: 700 },
          hasTouch: true,
          isMobile: true,
          deviceScaleFactor: 2,
        });
        await follow(q, "Start a new round");
        await checkWidth(q, "new" + w);
        await screenshot(q, "t" + w + "n");
        for (const kind of ["Start free shoot", "Start WA 720 Outdoor"]) {
          await q.goto(address + "#new");
          await q.waitForTimeout(150);
          await press(q, kind);
          await q.waitForTimeout(200);
          for (let e = 0; e < 2; e++) {
            await q.evaluate(() => scrollTo(0, 0));
            await q.waitForTimeout(60);
            const r = await q.locator("#TenRingTarget").boundingBox();
            for (let i = 0; i < 6; i++) {
              const l = await touch(
                q,
                r.x + w / 2 + (i * (e ? 6 : 25) * w) / 390,
                r.y + r.height / 2,
                i % 2 ? 400 : 30,
              );
              check(!!(i % 2) == !!l, "lens " + w + kind + e + i);
            }
            const pos = async () =>
              (await stored(q)).rounds.find(
                (x) =>
                  !x.finished &&
                  (x.format === null) == (kind == "Start free shoot"),
              ).currentEnd.positions;
            let ps = await pos();
            check(ps.length == 6, "six " + w + kind + ps.length);
            await touch(q, r.x + w / 2, r.y + r.height / 2, 20, [
              r.x + w / 2 - 60,
              r.y + r.height / 2 - 60,
            ]);
            ps = await pos();
            check(
              ps.length == 6 && ps.some((a) => a.x < -8 && a.y < -8),
              "drag " + w + kind + JSON.stringify(ps),
            );
            await press(q, "Save end");
          }
          await checkWidth(q, w + kind);
          await screenshot(q, "t" + w + (kind[6] == "f" ? "f" : "p"));
        }
      }),
    );
    const q = await openApp({ viewport: { width: 1280, height: 800 } });
    await follow(q, "Start a new round");
    await press(q, "Start free shoot");
    await q.waitForTimeout(150);
    await tapTarget(q, 0, 0);
    await tapTarget(q, 10, 0);
    await press(q, "Save end");
    await tapTarget(q, 5, 5);
    await checkWidth(q, "wide");
    await q.screenshot({ path: temp("tw.png") });
  },
);
