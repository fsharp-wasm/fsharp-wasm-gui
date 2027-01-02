// tree.mjs — the six faces of the tree (gui#21) in Chromium at a phone (390 px) and a desk (1400 px): what a person sees is read back as the semantic tree of the page's last frame.
//   bash build/faces.sh && node tests/e2e/tree.mjs        SHOTS=<dir> keeps a picture of each face
import assert from "node:assert/strict";
import { createReadStream } from "node:fs";
import { mkdir, stat } from "node:fs/promises";
import { createServer } from "node:http";
import { createRequire } from "node:module";
import { extname, join } from "node:path";
import { fileURLToPath } from "node:url";

const { chromium } = createRequire(import.meta.url)("playwright");
const root = join(fileURLToPath(new URL("../../", import.meta.url)), "dist/faces");
const shots = process.env.SHOTS;
if (shots) await mkdir(shots, { recursive: true });
const types = { ".html": "text/html", ".js": "text/javascript", ".wasm": "application/wasm" };
const server = createServer(async (req, res) => {
  const path = join(root, req.url === "/" ? "index.html" : req.url.split("?")[0]);
  try { await stat(path); res.writeHead(200, { "content-type": types[extname(path)] ?? "application/octet-stream" }); createReadStream(path).pipe(res); }
  catch { res.writeHead(404); res.end(); }
});
await new Promise((ok) => server.listen(0, ok));
const url = `http://localhost:${server.address().port}/`;
const browser = await chromium.launch();

const FACES = ["outline", "drill", "crumbs", "find", "columns", "menu"];
const PHONE = { width: 390, height: 844 }, DESK = { width: 1400, height: 900 };
const failures = [];
const check = (name, ok, detail = "") => { console.log(`${ok ? "ok" : "NOT OK"} - ${name}${ok ? "" : " " + detail}`); if (!ok) failures.push(name); };

const open = async (viewport, face) => {
  const context = await browser.newContext({ viewport, hasTouch: viewport.width < 600, deviceScaleFactor: 2 });
  const page = await context.newPage();
  const errors = [];
  page.on("pageerror", (e) => errors.push(String(e)));
  await page.goto(url);
  await page.waitForFunction(() => window.__module);
  const x = (name, ...args) => page.evaluate(([name, args]) => window.__module.exports[name](...args), [name, args]);
  const settle = () => page.waitForTimeout(200);
  await settle();
  await x("setMode", FACES.indexOf(face));
  await settle();
  // the semantic tree of the last frame: role (1 row, 2 button, 3 combo box, 4 tree), the place, the name
  const sem = async () => {
    const n = await x("semCount");
    const out = [];
    for (let i = 0; i < n; i++) {
      let name = "";
      for (let j = 0; ; j++) { const c = await x("semNameAt", i, j); if (!c) break; name += String.fromCharCode(c); }
      out.push({ i, role: await x("semRole", i), x: await x("semX", i), y: await x("semY", i), w: await x("semW", i), h: await x("semH", i), level: await x("semLevel", i),
                 selected: await x("semSelected", i), focused: await x("semFocused", i), name });
    }
    return out;
  };
  const rows = async () => (await sem()).filter((s) => s.role === 1);
  const find = async (name, role) => { const s = (await sem()).find((n) => n.name === name && (role === undefined || n.role === role)); assert.ok(s, `nothing named ${name}`); return s; };
  const tap = async (name, role) => { const s = await find(name, role); await page.mouse.click(s.x + s.w / 2, s.y + s.h / 2); await settle(); };
  const press = async (...keys) => { for (const k of keys) await page.keyboard.press(k); await settle(); };
  const focused = async () => (await sem()).find((s) => s.focused)?.name;
  const shot = async (name) => shots && page.screenshot({ path: `${shots}/${name}.png` });
  return { page, context, x, sem, rows, find, tap, press, focused, settle, shot, errors, close: () => context.close() };
};

// ---- the phone: every control that a finger has to hit is drawn 44 px high at least, in every face ----
for (const face of FACES) {
  const d = await open(PHONE, face);
  if (face === "drill" || face === "crumbs" || face === "columns") { await d.tap("Students", 1); if (face !== "columns") await d.tap("Form 1", 1); }
  if (face === "menu") await d.tap("School", 3);
  await d.shot(`phone-${face}`);
  const hit = (await d.sem()).filter((s) => s.role === 1 || s.role === 2 || s.role === 3);
  const small = hit.filter((s) => s.h < 44);
  check(`phone ${face}: ${hit.length} controls, the smallest drawn ${Math.min(...hit.map((s) => s.h))} px high`, hit.length > 0 && small.length === 0, small.map((s) => `${s.name}=${s.h}`).join(" "));
  const narrow = hit.filter((s) => s.role === 2 && s.w < 44);
  check(`phone ${face}: buttons are 44 px wide at least`, narrow.length === 0, narrow.map((s) => `${s.name}=${s.w}`).join(" "));
  const out = hit.filter((s) => s.x < 0 || s.x + s.w > PHONE.width + 1);
  check(`phone ${face}: nothing runs off the screen`, out.length === 0, out.map((s) => `${s.name} ${s.x}+${s.w}`).join(" "));
  check(`phone ${face}: no error on the page`, d.errors.length === 0, d.errors.join("; "));
  await d.close();
}

// ---- drill-down: a way in, a way back, the keys ----
{
  const d = await open(PHONE, "drill");
  check("drill: the roots are the rows", (await d.rows()).map((r) => r.name).join() === "Students,Staff,Fees,Timetable");
  await d.tap("Students", 1);
  check("drill: a tap on a node with children enters it", await d.x("depth") === 1 && (await d.rows()).map((r) => r.name).join() === "Form 1,Form 2,Form 3");
  check("drill: a header names where one is and leaves", (await d.find("Back from Students", 2)).h >= 44);
  await d.tap("Form 1", 1);
  await d.tap("Amina Banda", 1);
  check("drill: a tap on a leaf chooses it, and stays", await d.x("chosenAt", 0) === "amina".charCodeAt(0) && await d.x("depth") === 2);
  await d.tap("Back from Form 1", 2);
  check("drill: the header leaves one level", await d.x("depth") === 1);
  check("drill: leaving puts the focus on the node that was left, not on a row that is gone", await d.focused() === "Form 1", String(await d.focused()));
  await d.press("ArrowDown");
  check("drill: ArrowDown is the next row", await d.focused() === "Form 2", String(await d.focused()));
  await d.press("End");
  check("drill: End is the last row", await d.focused() === "Form 3", String(await d.focused()));
  await d.press("Home");
  check("drill: Home is the first", await d.focused() === "Form 1", String(await d.focused()));
  await d.press("ArrowRight");
  check("drill: ArrowRight enters, and the focus is on the first row of what was entered", await d.x("depth") === 2 && await d.focused() === "Amina Banda", `${await d.x("depth")} ${await d.focused()}`);
  await d.press("ArrowLeft");
  check("drill: ArrowLeft leaves, to the node that was left", await d.x("depth") === 1 && await d.focused() === "Form 1", `${await d.x("depth")} ${await d.focused()}`);
  await d.press("Shift+Tab");
  check("drill: Shift+Tab goes to the way back", await d.focused() === "Back from Students", String(await d.focused()));
  await d.close();
}

// ---- breadcrumbs ----
{
  const d = await open(PHONE, "crumbs");
  await d.tap("Students", 1);
  await d.tap("Form 1", 1);
  check("crumbs: the path is buttons for the levels above", (await d.sem()).filter((s) => s.role === 2).map((s) => s.name).join() === "Go to School,Go to Students");
  await d.tap("Go to Students", 2);
  check("crumbs: a crumb leaves to its level", await d.x("depth") === 1);
  await d.tap("Go to School", 2);
  check("crumbs: the first is the top", await d.x("depth") === 0);
  await d.close();
}

// ---- search ----
{
  const d = await open(PHONE, "find");
  check("find: the rows are what holds the text, each one a row", (await d.rows()).map((r) => r.name).join() === "Amina Banda,Brian Phiri,Chanda Mwale,Ms Banda");
  await d.tap("Brian Phiri", 1);
  check("find: a tap chooses", await d.x("chosenAt", 0) === "brian".charCodeAt(0));
  await d.close();
}

// ---- columns: the desk shows the whole path, the phone the last column ----
{
  const desk = await open(DESK, "columns");
  await desk.tap("Students", 1);
  await desk.tap("Form 1", 1);
  const levels = new Set((await desk.rows()).map((r) => r.level));
  await desk.shot("desk-columns");
  check("columns (desk): one column for each level of the path", [...levels].sort().join() === "1,2,3");
  await desk.press("ArrowLeft");
  await desk.close();
  const phone = await open(PHONE, "columns");
  await phone.tap("Students", 1);
  await phone.tap("Form 1", 1);
  check("columns (phone): only the last column that fits", [...new Set((await phone.rows()).map((r) => r.level))].join() === "3", [...new Set((await phone.rows()).map((r) => r.level))].join());
  await phone.close();
}

// ---- the drop-down ----
{
  const d = await open(PHONE, "menu");
  check("menu: a field, the list closed", (await d.sem()).some((s) => s.role === 3) && (await d.rows()).length === 0 && !(await d.x("dropped")));
  await d.tap("School", 3);
  check("menu: a tap drops the list", await d.x("dropped") && (await d.rows()).length === 4);
  await d.tap("Timetable", 1);
  check("menu: a leaf is chosen and the list closes", await d.x("chosenAt", 0) === "timetable".charCodeAt(0) && !(await d.x("dropped")));
  await d.close();
}

// ---- the desk: the outline keeps its rows and its keys ----
{
  const d = await open(DESK, "outline");
  await d.tap("Close Students", 2).catch(() => {});
  const rows0 = await d.rows();
  check("outline (desk): the roots are rows, drawn 24 px high at least (WCAG 2.5.8, a pointer)", rows0.length === 4 && rows0.every((r) => r.h >= 24), rows0.map((r) => r.h).join());
  await d.shot("desk-outline");
  await d.close();
}

await browser.close();
server.close();
if (failures.length) { console.error(`\n${failures.length} failed:\n  ${failures.join("\n  ")}`); process.exit(1); }
console.log("\nall faces ok");
