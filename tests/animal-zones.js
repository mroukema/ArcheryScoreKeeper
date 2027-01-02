// Compare the app's animal scores with the lines in the drawings themselves.
require("./lib")(
  "animal-zones",
  async ({ check, openApp, press, stored, fs, path, root, address }) => {
    for (const [face, c, side, sel, down] of [
      ["bear", [431, 580], 820, ["rect", "path"], false],
      ["squirrel", [216, 178], 432, ["circle", "ellipse", "path"], false],
      ["bear", [431, 580], 820, ["rect", "path"], true],
      ["squirrel", [216, 178], 432, ["circle", "ellipse", "path"], true],
    ]) {
      const p = await openApp();
      const svg = fs
        .readFileSync(path.join(root, face + "-target-face.svg"), "utf8")
        .replace(/<\?xml.*?\?>/, "");
      const S = 90 / side,
        R = 0.65 / S;
      const pts = [];
      for (let x = -44; x <= 44; x += 2.3)
        for (let y = -44; y <= 44; y += 2.3) pts.push([x, y]);
      const want = await p.evaluate(
        ({ svg, pts, sel, c, S, R, down }) => {
          const d = document.createElement("div");
          d.innerHTML = svg;
          document.body.appendChild(d);
          const root = d.querySelector("svg"),
            g = root.querySelector("#scoring-zones");
          const sh = sel.map((s) => g.querySelector(s)),
            vals = sel.length == 3 ? ["21", "20", "18"] : ["20", "18"];
          return pts.map(([x, y]) => {
            const X = x / S + c[0],
              Y = y / S + c[1];
            for (let i = 0; i < sh.length; i++) {
              const e = sh[i];
              const m = e
                .getCTM()
                .inverse()
                .multiply(root.getCTM ? root.createSVGMatrix() : 0);
              const t = (a, b) => {
                const q = root.createSVGPoint();
                q.x = a;
                q.y = b;
                const M = root
                  .getScreenCTM()
                  .inverse()
                  .multiply(e.getScreenCTM())
                  .inverse();
                return q.matrixTransform(M);
              };
              let hit = e.isPointInFill(t(X, Y));
              // Scoring down, all of the arrow has to be in.
              for (let k = 0; k < 32 && hit == down; k++)
                hit = e.isPointInFill(
                  t(
                    X + R * Math.cos((k * Math.PI) / 16),
                    Y + R * Math.sin((k * Math.PI) / 16),
                  ),
                );
              if (hit) return vals[i];
            }
            return "M";
          });
        },
        { svg, pts, sel, c, S, R, down },
      );
      // Let the app score them: an unfinished free shoot holds the positions, and saving the end scores them.
      const store0 = {
        app: "ArcheryScoreKeeper",
        version: 3,
        formats: [],
        rounds: [
          {
            id: "1",
            started: 1,
            updated: 1,
            finished: false,
            format: null,
            ends: [],
            currentEnd: {
              target: face,
              innerX: true,
              linesDown: down,
              distance: null,
              positions: pts.map(([x, y]) => ({ x, y })),
            },
          },
        ],
      };
      const q = await openApp({}, { archeryRounds: JSON.stringify(store0) });
      await q.goto(address + "#round/1");
      await q.reload();
      await q.waitForTimeout(600);
      await press(q, "Save end");
      await q.waitForTimeout(300);
      const got = (await stored(q)).rounds[0].ends[0].shots.map((s) => s.label);
      const diff = got.filter((g, i) => g != want[i]).length;
      const n = (l) => got.filter((g) => g == l).length;
      console.log(
        face,
        down ? "down" : "up",
        pts.length,
        "points, different:",
        diff,
        {
          20: n("20"),
          18: n("18"),
          21: n("21"),
          M: n("M"),
        },
      );
      check(
        diff <= 3 && n("20") > (down ? 5 : 20) && n("18") > 50,
        "zones " + face + (down ? " down" : ""),
      );
    }
  },
);
