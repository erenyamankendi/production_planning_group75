// Browser checks for findings B26 to B55 and for the main flows of a user. They use the real page, real files and
// real downloads in Chromium. Run with: node tests/browser/findings.test.js [part of a check name]
// The R part of the same findings is in tests/run_findings_*.R.
const { spawn } = require("node:child_process");
const fs = require("node:fs");
const os = require("node:os");
const path = require("node:path");
const { root, startApp } = require("./app.js");
const { User, readCsv, readXlsx } = require("./user.js");

const fixtures = path.join(root, "tests", "fixtures");
const findings = path.join(fixtures, "findings");
const excel = path.join(fixtures, "excel_findings");
// Files that the checks write and download.
const work = fs.mkdtempSync(path.join(os.tmpdir(), "pp-browser-"));
let browser, app;
const open = (options) => User.open(browser, app.url, options);
const file = (name, lines) => { const target = path.join(fs.mkdtempSync(path.join(work, "f-")), name); fs.writeFileSync(target, `${lines.join("\n")}\n`); return target; };
const same = (got, want, what = "value") => {
  if (JSON.stringify(got) !== JSON.stringify(want)) throw new Error(`${what}: expected ${JSON.stringify(want)} but got ${JSON.stringify(got)}`);
};
const near = (got, want, room, what = "value") => { if (!(Math.abs(got - want) <= room)) throw new Error(`${what}: expected ${want} but got ${got}`); };
const yes = (condition, text) => { if (!condition) throw new Error(text); };
const checks = [];
const check = (name, run) => checks.push({ name, run });

// ---------------------------------------------------------------- B54
const geometry = (user) => user.page.evaluate(() => {
  const place = (node) => { const box = node.getBoundingClientRect(); return { left: box.left, right: box.right, width: box.width, x: (box.left + box.right) / 2, y: (box.top + box.bottom) / 2 }; };
  const page = document.querySelector('.tab-pane.active[data-value="data"]');
  return { document: document.documentElement.scrollWidth, rows: [...page.querySelectorAll(".pp-files tbody tr")].map((row) => ({
    name: row.querySelector("th").innerText.trim(), file: place(row.querySelector("th")), nameBox: row.querySelector("th").scrollWidth - row.querySelector("th").clientWidth,
    select: place(row.querySelector("select")), button: place(row.querySelector("button")) })) };
});
check("B54 name, section and Remove of every file fit at 320, 375, 390, 768 and 1440 pixels", async () => {
  const user = await open({ width: 390, height: 844 });
  await user.go("data");
  await user.shows('.tab-pane.active[data-value="data"]', "No files yet.");
  const rows = ["Period,Demand", "1,10", "2,12", "3,11"];
  const long = file("production_forecast_for_the_second_assembly_line_2026_final_revision.csv", rows);
  const turkish = file("Çelik şase üretim miktarı ığüşöç İĞÜŞÖÇ.csv", rows);
  await user.upload("library-files", [path.join(fixtures, "seasonal_demand.csv"), path.join(fixtures, "inventory_items.xlsx"), long, turkish]);
  await user.shows(".tab-pane.active .pp-files", "Çelik şase üretim miktarı ığüşöç İĞÜŞÖÇ.csv");
  for (const width of [320, 375, 390, 768, 1440]) {
    await user.page.setViewportSize({ width, height: 844 });
    const seen = await geometry(user);
    yes(seen.document <= width, `${width}: the page is ${seen.document} pixels wide`);
    same(seen.rows.length, 4, `${width}: number of files`);
    for (const row of seen.rows) {
      for (const part of ["file", "select", "button"]) yes(row[part].left >= 0 && row[part].right <= width, `${width}: ${part} of ${row.name} ends at ${row[part].right}`);
      yes(row.nameBox <= 0 && row.file.width >= 150, `${width}: the name ${row.name} has ${row.file.width} pixels`);
      yes(row.select.width >= 120, `${width}: the section box has ${row.select.width} pixels`);
    }
  }
  await user.page.setViewportSize({ width: 1440, height: 844 });
  const wide = (await geometry(user)).rows[0];
  yes(Math.abs(wide.select.y - wide.button.y) < 12 && Math.abs(wide.file.y - wide.button.y) < 12, "1440: the row is one line of the table");
  user.healthy(); await user.close();
});
check("B54 on a phone the right one of two files with the same name leaves, by touch and by keyboard", async () => {
  const user = await open({ width: 390, height: 844 });
  await user.go("data");
  const first = file("demand.csv", ["Period,Demand", "1,10", "2,12", "3,11"]);
  const second = file("demand.csv", ["Period,Demand", "1,500", "2,510", "3,520"]);
  await user.upload("library-files", [first]);
  await user.shows(".tab-pane.active .pp-files", "demand.csv");
  await user.upload("library-files", [second, path.join(fixtures, "inventory_items.xlsx")]);
  await user.shows(".tab-pane.active .pp-files", "inventory_items.xlsx");
  const names = async () => (await geometry(user)).rows.map((row) => row.name);
  const before = await names();
  same(before.length, 3);
  const other = before[1];
  yes(other !== "demand.csv" && other.startsWith("demand"), "the second file has a name of its own");
  const button = user.page.getByRole("button", { name: `Remove ${other}`, exact: true });
  // A finger reaches the middle of the button without scrolling sideways.
  await button.scrollIntoViewIfNeeded();
  same(await user.page.evaluate(() => window.scrollX), 0, "sideways scroll");
  const box = await button.boundingBox();
  await user.page.mouse.click(box.x + box.width / 2, box.y + box.height / 2);
  await user.shows(".tab-pane.active .pp-files", other, false);
  same(await names(), ["demand.csv", "inventory_items.xlsx"]);
  // The file that stayed is the first one.
  await user.go("forecasting");
  await user.shows("#data-status", "3 observations ready");
  await user.page.locator("#data-table").evaluate((node) => { node.closest("details").open = true; });
  await user.shows("#data-table", "11");
  await user.shows("#data-table", "500", false);
  await user.go("data");
  const list = user.page.locator(".tab-pane.active .pp-files select").nth(1);
  await list.focus();
  await user.page.keyboard.press("Tab");
  same(await user.page.evaluate(() => document.activeElement.getAttribute("aria-label")), "Remove inventory_items.xlsx", "focus after the section box");
  await user.page.keyboard.press("Enter");
  await user.shows(".tab-pane.active .pp-files", "inventory_items.xlsx", false);
  same(await names(), ["demand.csv"]);
  user.healthy(); await user.close();
});

// ---------------------------------------------------------------- B55
const count = "#inventory-guide .inv-guide-head";
const steps = async (user, n) => { await user.shows(count, `${n} / 9`); };
const wholeRound = async (user) => {
  await user.tab("inventory-method", "abc"); await user.tab("inventory-method", "eoq"); await steps(user, 1);
  await user.type("inventory-demand", 4); await user.choose("inventory-demand_unit", "day"); await steps(user, 2);
  await user.shows("#inventory-eoq_summary", "Order 100 units when the inventory position falls to 253 units");
  await user.tab("inventory-method", "epq");
  await user.type("inventory-production", 900); await steps(user, 3); await user.shows("#inventory-epq_summary", "P <= lambda");
  await user.type("inventory-production", 2000); await steps(user, 4); await user.shows("#inventory-epq_summary", "142"); await user.shows("#inventory-epq_summary", "71");
  await user.tab("inventory-method", "discount");
  await user.setCell("inventory-breaks", 3, 0, 100); await steps(user, 5); await user.shows("#inventory-discount_summary", "3");
  await user.setCell("inventory-breaks", 3, 0, 500); await steps(user, 6); await user.shows("#inventory-discount_summary", "150"); await user.shows("#inventory-discount_summary", "9.9");
  await user.tab("inventory-method", "newsvendor");
  await user.mark("inventory-nv_dist", "discrete");
  await user.type("inventory-nv_penalty", 0); await user.shows("#inventory-nv_summary", "Order 80");
  await user.type("inventory-nv_penalty", 6); await user.shows("#inventory-nv_summary", "Order 130"); await steps(user, 7);
  await user.tab("inventory-method", "abc");
  await user.type("inventory-a_limit", 95); await user.type("inventory-b_limit", 99); await steps(user, 8);
};
// Start over keeps every value of the page, so a second round first leaves the states that are already reached.
const leaveStates = async (user) => {
  await user.type("inventory-a_limit", 80); await user.type("inventory-b_limit", 95);
  await user.tab("inventory-method", "newsvendor"); await user.type("inventory-nv_penalty", 3);
  await user.tab("inventory-method", "epq"); await user.choose("inventory-demand_unit", "year"); await user.type("inventory-demand", 1000);
};
check("B55 the guide counts 0, 9, 0, 9 and the second round needs a new download", async () => {
  const user = await open({ query: "?check=1" });
  await user.go("inventory");
  await user.tab("inventory-method", "abc"); await steps(user, 0);
  await wholeRound(user);
  const first = await user.download("inventory-abc_csv", work); await steps(user, 9);
  // The downloaded table says what the page says: Y is in class A.
  const table = readCsv(first); const item = table[0].findIndex((name) => /item/i.test(name)); const group = table[0].findIndex((name) => /class/i.test(name));
  same(table.find((row) => row[item] === "Y")[group], "A", "class of Y in the file");
  await user.press("inventory-guide_reset"); await steps(user, 0);
  // Values, files and the old download stay and tick nothing, also after a redraw and a change of section.
  same(await user.page.inputValue("#inventory-a_limit"), "95", "the limits stay");
  await user.go("learning"); await user.go("inventory"); await steps(user, 0);
  await user.press("inventory-guide_reset"); await steps(user, 0);
  await leaveStates(user); await steps(user, 0);
  await wholeRound(user); await steps(user, 8);
  await user.download("inventory-abc_xlsx", work); await steps(user, 9);
  user.healthy(); await user.close();
});
check("B55 starting over half way gives 0 and says how to check a reached step again", async () => {
  const user = await open({ query: "?check=1" });
  await user.go("inventory"); await user.tab("inventory-method", "eoq"); await steps(user, 1);
  await user.press("inventory-guide_reset"); await steps(user, 0);
  await user.shows("#inventory-guide .inv-step.current", "Open another tab and then");
  await user.tab("inventory-method", "abc"); await user.tab("inventory-method", "eoq"); await steps(user, 1);
  user.healthy(); await user.close();
});
check("B55 without ?check=1 there is no guide and Reset works as usual", async () => {
  const user = await open();
  await user.go("inventory"); await user.tab("inventory-method", "eoq");
  await user.type("inventory-demand", 4000);
  same(await user.page.locator("#inventory-guide").evaluate((node) => node.innerText.trim()), "", "guide");
  await user.press("reset_section"); await user.page.locator("#reset_yes").click();
  await user.holds("inventory-demand", 1000);
  user.healthy(); await user.close();
});

// ---------------------------------------------------------------- B32
const tripsPage = ["facility_layout-trips", "facility_layout-distances", "facility_layout-centroids"];
const layoutTables = async (user) => { const all = {}; for (const id of tripsPage) all[id] = await user.cells(id); return all; };
// The cells of the page as the workbook should hold them.
const asNumbers = (rows) => rows.map((row, i) => row.map((value, j) => i > 0 && j > 0 && value !== "" ? Number(value) : value));
check("B32 a partial file deletes nothing: keep, load and Undo, compared cell by cell on the page and in the downloads", async () => {
  const user = await open();
  await user.go("facility_layout");
  await user.setCell("facility_layout-trips", 1, 2, 123);
  await user.shows("#facility_layout-from_result", "5,110"); // 2,620 + (123 - 40) x 30
  const typed = await layoutTables(user);
  same(typed["facility_layout-trips"][1], ["Receiving", "0", "123", "2", "0"]);
  const before = readXlsx(await user.download("facility_layout-tables_file", work));
  same(before.Trips, asNumbers(typed["facility_layout-trips"]), "trips in the download");
  const partial = file("Trips.csv", ["Department,A,B", "A,0,5", "B,3,0"]);
  await user.upload("facility_layout-file", partial);
  await user.shows("#facility_layout-file_status", "Keep the values on the page");
  for (const word of ["Receiving", "Machining", "Assembly", "Shipping"]) await user.shows("#facility_layout-file_status", word);
  same(await layoutTables(user), typed, "tables while the question is open");
  // Refusing leaves everything.
  await user.press("facility_layout-file_keep");
  await user.page.locator("#facility_layout-file_apply").waitFor({ state: "detached" });
  same(await layoutTables(user), typed, "tables after Keep");
  same(readXlsx(await user.download("facility_layout-tables_file", work)), before, "download after Keep");
  // Agreeing replaces the three linked tables together.
  await user.choose("facility_layout-library_file", "");
  await user.upload("facility_layout-file", partial);
  await user.shows("#facility_layout-file_status", "Keep the values on the page");
  await user.press("facility_layout-file_apply");
  await user.page.waitForFunction(() => document.querySelector("#facility_layout-trips").value.includes('"B"'));
  const loaded = await layoutTables(user);
  same(loaded["facility_layout-trips"], [["Department", "A", "B"], ["A", "0", "5"], ["B", "3", "0"]]);
  for (const id of tripsPage) same(loaded[id].slice(1).map((row) => row[0]), ["A", "B"], `names in ${id}`);
  // One Undo brings back every table.
  await user.editor("facility_layout-trips").getByRole("button", { name: "Undo", exact: true }).click(); await user.idle();
  same(await layoutTables(user), typed, "tables after one Undo");
  await user.shows("#facility_layout-from_result", "5,110");
  same(readXlsx(await user.download("facility_layout-tables_file", work)), before, "download after Undo");
  user.healthy(); await user.close();
});
check("B32 a complete file is loaded without a question, and the downloaded workbook can be loaded again", async () => {
  const user = await open();
  await user.go("facility_layout");
  await user.upload("facility_layout-file", path.join(excel, "layout.xlsx"));
  await user.shows("#facility_layout-from_result", "70");
  const first = await user.download("facility_layout-tables_file", work);
  const tables = readXlsx(first);
  same(tables.Trips, [["Department", "001", "002"], ["001", 0, 3], ["002", 4, 0]]);
  const again = path.join(fs.mkdtempSync(path.join(work, "r-")), "second.xlsx"); fs.copyFileSync(first, again);
  await user.press("reset_section"); await user.page.locator("#reset_yes").click();
  await user.upload("facility_layout-file", again);
  await user.shows("#facility_layout-from_result", "70");
  same(readXlsx(await user.download("facility_layout-tables_file", work)), tables, "second download");
  user.healthy(); await user.close();
});

// ---------------------------------------------------------------- facility location: B38 to B40, and B41 on the drawing
check("B38-B40 files of Facility Location find their table, and a wrong one changes nothing", async () => {
  const user = await open();
  await user.go("facility_location"); await user.tab("facility_location-method", "break_even");
  const start = await user.cells("facility_location-costs");
  await user.upload("facility_location-file", file("costs_by_site.csv", ["Variable,Site,Fixed", "2,A,5", "4,B,0"]));
  await user.page.waitForFunction(() => /"?A"?,5,2/.test(document.querySelector("#facility_location-costs").value.replace(/"/g, "")));
  same((await user.cells("facility_location-costs")).slice(1), [["A", "5", "2"], ["B", "0", "4"]]);
  await user.tab("facility_location-method", "load");
  const points = await user.cells("facility_location-points");
  await user.upload("facility_location-file", file("points.csv", ["Point,X,Y", "P1,1,2", "P2,3,4"]));
  await user.shows("#facility_location-file_status", "Load");
  same(await user.cells("facility_location-points"), points, "points after a file without Load");
  yes(start.length > 2, "the page starts with an example");
  user.healthy(); await user.close();
});
check("B41 a click inside a large CORELAP block chooses that block", async () => {
  const user = await open();
  await user.go("facility_layout"); await user.tab("facility_layout-method", "corelap");
  await user.writeTable("facility_layout-relations", "Department,A,B,Area\nA,,E,100\nB,,,1");
  const plot = "facility_layout-corelap_swap";
  const shape = () => user.page.evaluate((id) => { const values = Shiny.shinyapp.$values[id]; return values && values.coordmap && values.coordmap.panels[0]; }, plot);
  await user.page.locator(`#${plot} img`).waitFor();
  // The drawing of two blocks of 100 and 1: wait until it is the new one.
  await user.page.waitForFunction((id) => { const values = Shiny.shinyapp.$values[id]; return values && values.coordmap && values.coordmap.panels[0].domain.right < 2; }, plot);
  const panel = await shape();
  const click = async (x, y) => {
    await user.page.locator(`#${plot} img`).evaluate((image) => image.scrollIntoView({ block: "center" }));
    const box = await user.page.locator(`#${plot} img`).boundingBox();
    const scale = (value, from, to) => to[0] + (value - from[0]) / (from[1] - from[0]) * (to[1] - to[0]);
    await user.page.mouse.click(box.x + scale(x, [panel.domain.left, panel.domain.right], [panel.range.left, panel.range.right]),
      box.y + scale(y, [panel.domain.bottom, panel.domain.top], [panel.range.bottom, panel.range.top]));
  };
  const text = "#facility_layout-corelap_swap_text";
  // A reaches from -0.70 to 0.70 in both directions and B stands on top of it, with its centre at (0.63, 0.77). The
  // first point is inside A although the centre of B is closer.
  await click(0.63324, 0.63324); await user.shows(text, "A is chosen");
  await user.press("facility_layout-corelap_swap_back"); await user.shows(text, "is chosen", false);
  await click(0.63324, 0.77396); await user.shows(text, "B is chosen");
  await user.press("facility_layout-corelap_swap_back"); await user.shows(text, "is chosen", false);
  user.healthy(); await user.close();
});

// ---------------------------------------------------------------- files and periods: B26, B34 to B37, B46, B47
const forecastPage = '.tab-pane.active[data-value="forecasting"]';
const openData = (user) => user.page.locator("#data-table").evaluate((node) => { node.closest("details").open = true; });
const series = async (user, lines, name = "series.csv") => {
  await user.go("forecasting");
  await user.upload("forecasting-file", file(name, lines));
  await user.shows("#data-status", "observations ready");
};
const numbered = (values) => ["Period,Demand", ...values.map((value, i) => `${i + 1},${value}`)];
const runMethod = async (user, method) => {
  await user.press(`forecasting-method_${method}-run`);
  await user.shows(`#forecasting-method_${method}-next_forecast`, "Next-period forecast");
  return Number(/Next-period forecast: (-?[\d,.]+)/.exec(await user.text(`#forecasting-method_${method}-next_forecast`))[1].replace(/,/g, ""));
};
check("B26 a first record such as Jan, 2000 is read from Excel and CSV, in Data Management and in the section", async () => {
  const user = await open();
  const csv = file("headerless.csv", ["Jan,2000", "Feb,2101", "Mar,2200"]);
  for (const [where, source] of [["section", path.join(findings, "first_row.xlsx")], ["library", csv]]) {
    if (where === "library") { await user.go("data"); await user.upload("library-files", source); await user.shows(".tab-pane.active .pp-files", "headerless.csv"); await user.go("forecasting");
      await user.page.waitForFunction(() => [...document.querySelectorAll("#forecasting-library_file option")].some((option) => option.textContent === "headerless.csv"));
      await user.page.locator("#forecasting-library_file").selectOption({ label: "headerless.csv" }); await user.idle(); }
    else { await user.go("forecasting"); await user.upload("forecasting-file", source); await user.shows("#data-left_out", "Use row 1 as column names"); await user.choose("data-sheet", "n2000"); }
    await user.shows("#data-left_out", "Use row 1 as column names");
    await user.choose("data-target", "Column B"); await user.choose("data-period_column", "Column A");
    await user.shows("#data-status", "3 observations ready");
    await user.type("forecasting-method_moving_average-n", 3);
    near(await runMethod(user, "moving_average"), (2000 + 2101 + 2200) / 3, 0.01, `${where}: mean of three records`);
  }
  // The choice is open in both directions.
  await user.press("data-left_out_first_row"); await user.shows("#data-left_out", "Read it as data");
  await user.press("data-left_out_first_row"); await user.shows("#data-left_out", "Use row 1 as column names");
  user.healthy(); await user.close();
});
check("B36 B46 B47 a wrong period is named, corrected in the table, and the next period follows the calendar", async () => {
  const user = await open();
  await user.go("forecasting");
  await user.upload("forecasting-file", file("months.csv", ["Month,Demand", "2026-01,10", "2026-02,12", "2026-02,14", "2026-04,16"]));
  await user.shows("#data-status", "2026-02");
  await openData(user);
  const cell = user.page.locator("#data-table tbody tr").nth(2).locator("td").filter({ hasText: "2026-02" }).first();
  await cell.dblclick(); await user.page.keyboard.press("Control+A"); await user.page.keyboard.type("2026-03"); await user.page.keyboard.press("Enter");
  await user.shows("#data-status", "4 observations ready");
  await user.type("forecasting-method_moving_average-n", 2);
  near(await runMethod(user, "moving_average"), 15, 1e-9);
  await user.shows("#forecasting-method_moving_average-forecast_table", "2026-05");
  user.healthy(); await user.close();
});

check("B36 one wrong hour is named with its cell, and the other hours stay", async () => {
  const user = await open();
  await user.go("forecasting"); await user.upload("forecasting-file", path.join(findings, "hours.xlsx"));
  await user.choose("data-sheet", "Middle"); await user.choose("data-period_column", "Date"); await user.choose("data-time_unit", "hour");
  await user.shows("#data-status", "cell A3");
  await openData(user);
  await user.shows("#data-table", "2024-02-28 23:00");
  const cell = user.page.locator("#data-table td", { hasText: /^bad$/ }).first();
  await cell.dblclick(); await user.page.keyboard.press("Control+A"); await user.page.keyboard.type("2024-02-28 22:00"); await user.page.keyboard.press("Enter");
  await user.shows("#data-status", "4 observations ready");
  user.healthy(); await user.close();
});

// ---------------------------------------------------------------- forecasting: B33, B43, B44, B45, B48, B49
const falling = [30, 28, 27, 23, 24, 21, 18, 17, 15, 12];
const details = async (user, method, tab) => user.page.locator(`[data-value="${method}"].tab-pane.active .nav a`, { hasText: tab }).click().then(() => user.idle());
check("B33 B45 the equation, the forecast and the explanation on the page agree", async () => {
  const user = await open();
  await series(user, numbered(falling));
  await user.choose("forecasting-method", "arima");
  const arima = "forecasting-method_arima";
  for (const [name, value] of [["p", 0], ["d", 1], ["q", 0]]) await user.type(`${arima}-${name}`, value);
  near(await runMethod(user, "arima"), 10, 1e-6);
  await details(user, "arima", "Parameter estimates");
  await user.shows(`#${arima}-course_equation`, "U(t) = -2 + e(t), where U(t) = D(t) - D(t-1)");
  await user.type(`${arima}-d`, 0);
  near(await runMethod(user, "arima"), 21.5, 1e-6);
  await user.shows(`#${arima}-model_summary`, "every forecast is the average of the series, 21.5");
  await user.tick(`${arima}-include_constant`, false);
  near(await runMethod(user, "arima"), 0, 1e-9);
  await user.shows(`#${arima}-model_summary`, "every forecast is 0");
  await user.shows(`#${arima}-course_equation`, "D(t) = e(t)");
  user.healthy(); await user.close();
});
check("B43 the Stepwise search shows a model within the limit and the search that found it", async () => {
  const user = await open();
  await user.go("forecasting"); await user.upload("forecasting-file", path.join(findings, "order_series.csv"));
  await user.shows("#data-status", "160 observations ready");
  await user.choose("forecasting-method", "auto_arima");
  await user.choose("forecasting-method_auto_arima-search_mode", "fast");
  await runMethod(user, "auto_arima");
  await details(user, "auto_arima", "Parameter estimates");
  await user.shows("#forecasting-method_auto_arima-model_summary", "Model:");
  const orders = /p = (\d+) past values?, d = \d+ differences?, q = (\d+)/.exec(await user.text("#forecasting-method_auto_arima-model_summary"));
  yes(Number(orders[1]) + Number(orders[2]) <= 5, `p = ${orders[1]} and q = ${orders[2]}`);
  await user.page.locator('details.pp-more:has(#forecasting-method_auto_arima-parameters)').evaluate((node) => { node.open = true; });
  await user.shows("#forecasting-method_auto_arima-parameters", "Thorough, after Stepwise left the limits");
  user.healthy(); await user.close();
});
check("B48 the weights on the page can be typed back", async () => {
  const user = await open();
  await series(user, numbered([33, 31, 17, 40, 43, 41, 21, 30, 48, 35, 47, 50]));
  await user.choose("forecasting-method", "weighted_average");
  const id = "forecasting-method_weighted_average";
  await user.mark(`${id}-parameter_mode`, "auto");
  const found = await runMethod(user, "weighted_average");
  await details(user, "weighted_average", "Method details");
  await user.shows(`#${id}-parameters`, "Weights most recent first");
  const weights = /Weights most recent first ([\d.]+, [\d.]+, [\d.]+)/.exec(await user.text(`#${id}-parameters`))[1];
  await user.mark(`${id}-parameter_mode`, "manual"); await user.type(`${id}-weights`, weights);
  near(await runMethod(user, "weighted_average"), found, 0.001, `forecast with ${weights}`);
  user.healthy(); await user.close();
});
const shared = [80, 77, 90, 84, 74, 82, 62, 59, 71, 63, 62, 62, 94, 79, 61, 98];
const ranking = (user) => user.page.locator("#forecasting-compare-table tbody tr").evaluateAll((rows) => rows.map((row) => [...row.querySelectorAll("td")].map((cell) => cell.innerText)));
check("B44 hidden values change the ranking but not the suggested season or the compared methods", async () => {
  const user = await open();
  const seen = [];
  for (const [name, end] of [["first.csv", [86, 82, 57, 69]], ["second.csv", [86, 64, 88, 95]]]) {
    await series(user, numbered([...shared, ...end]), name);
    await user.tab("forecasting-step", "compare");
    await user.press("forecasting-compare-run");
    await user.shows("#forecasting-compare-answer", "on the last 4 periods");
    const rows = await ranking(user);
    seen.push({ season: await user.page.inputValue("#forecasting-compare-period"), methods: rows.map((row) => `${row[1]}: ${row[2]}`).sort(), errors: rows.map((row) => row[3]).sort() });
  }
  same(seen[0].season, seen[1].season, "season"); same(seen[0].methods, seen[1].methods, "methods and settings");
  yes(JSON.stringify(seen[0].errors) !== JSON.stringify(seen[1].errors), "the errors differ");
  user.healthy(); await user.close();
});
check("B49 at most 60 periods can be hidden and an invalid number hides the old ranking", async () => {
  const user = await open();
  await series(user, numbered(Array.from({ length: 183 }, (_, i) => 100 + i % 7)));
  await user.tab("forecasting-step", "compare");
  await user.page.waitForFunction(() => document.querySelector("#forecasting-compare-holdout").max === "60");
  await user.press("forecasting-compare-run");
  await user.shows("#forecasting-compare-answer", "on the last 4 periods");
  await user.type("forecasting-compare-holdout", 61);
  await user.shows("#forecasting-compare-answer", "must be a whole number from 1 to 60");
  same(await user.page.locator("#forecasting-compare-open").count(), 0, "the button that opens the method");
  await user.page.locator("#forecasting-compare-table").waitFor({ state: "hidden" });
  await user.press("forecasting-compare-run");
  await user.shows("#forecasting-compare-answer", "must be a whole number from 1 to 60");
  await user.type("forecasting-compare-holdout", 5); await user.press("forecasting-compare-run");
  await user.shows("#forecasting-compare-answer", "on the last 5 periods");
  await user.press("forecasting-compare-open");
  await user.page.locator('#forecasting-step li.active a[data-value="forecast"]').waitFor();
  user.healthy(); await user.close();
});
check("all nine methods run on one series, and a change of the data clears the old forecast", async () => {
  const user = await open();
  await user.go("forecasting"); await user.upload("forecasting-file", path.join(fixtures, "seasonal_demand.csv"));
  await user.shows("#data-status", "48 observations ready");
  const values = readCsv(path.join(fixtures, "seasonal_demand.csv")).slice(1).map((row) => Number(row[row.length - 1]));
  const methods = await user.page.locator("#forecasting-method option").evaluateAll((options) => options.map((option) => option.value));
  same(methods.length, 9);
  for (const method of methods) {
    await user.choose("forecasting-method", method);
    const value = await runMethod(user, method);
    yes(value > 50 && value < 400, `${method} gives ${value}`);
    if (method === "moving_average") near(value, (values[45] + values[46] + values[47]) / 3, 1e-4, "moving average worked out by hand");
    if (method === "weighted_average") near(value, 0.5 * values[47] + 0.3 * values[46] + 0.2 * values[45], 1e-3, "weighted average worked out by hand");
  }
  await user.choose("forecasting-method", "moving_average");
  await openData(user);
  await user.page.locator("#data-table tbody tr").first().locator("td").last().dblclick();
  await user.page.keyboard.press("Control+A"); await user.page.keyboard.type("500"); await user.page.keyboard.press("Enter");
  await user.shows("#forecasting-method_moving_average-next_forecast", "Next-period forecast", false);
  user.healthy(); await user.close();
});
check("a forecast goes to the plan and to the inventory with its periods", async () => {
  const user = await open();
  await series(user, ["Month,Demand", "2026-01,1000", "2026-02,1200", "2026-03,1100"]);
  await user.type("forecasting-method_moving_average-n", 3); await user.type("forecasting-method_moving_average-horizon", 4);
  near(await runMethod(user, "moving_average"), 1100, 1e-9);
  await user.press("forecasting-method_moving_average-send_forecast");
  await user.go("aggregate");
  await user.shows("#aggregate-forecast_source", "Moving Average");
  for (const words of ["2026-04", "2026-07", "1,100"]) await user.shows("#aggregate-forecast_table", words);
  await user.go("forecasting");
  await user.press("forecasting-method_moving_average-send_inventory");
  await user.go("inventory"); await user.tab("inventory-method", "eoq");
  await user.shows("#inventory-forecast_note", "Moving Average");
  user.healthy(); await user.close();
});

// ---------------------------------------------------------------- aggregate planning: B30, B42, B51
const money = (text) => Number(text.replace(/[^\d.-]/g, ""));
const planTotal = async (user) => {
  await user.page.locator("#aggregate-methods-plan_results .nav a", { hasText: "Costs" }).click(); await user.idle();
  await user.shows("#aggregate-methods-plan_results", "Total");
  return user.page.locator("#aggregate-methods-plan_results .tab-pane.active tr").evaluateAll((rows) => rows.map((row) => [...row.children].map((cell) => cell.innerText.trim())));
};
check("B30 B42 Run plan and Compare plans agree on the linear program when overtime is switched on and off again", async () => {
  const user = await open();
  await user.go("aggregate"); await user.mark("aggregate-source", "manual");
  await user.writeTable("aggregate-manual_periods", "Period,Demand,Working_days\nP1,20,1");
  await user.shows("#aggregate-demand_status", "ready");
  await user.press("aggregate-to_costs");
  for (const [name, value] of Object.entries({ starting_workforce: 1, starting_inventory: 0, ending_inventory: 0, productivity: 10, hiring: 100, firing: 100, holding: 2, regular: 1, overtime: 1, subcontract: 2 }))
    await user.type(`aggregate-${name}`, value);
  await user.press("aggregate-to_plan"); await user.choose("aggregate-methods-method", "lp");
  await user.tick("aggregate-methods-allow_idle", true); await user.type("aggregate-methods-idle_cost", 0);
  await user.tick("aggregate-methods-allow_overtime", true); await user.type("aggregate-methods-overtime_ratio", 1); await user.type("aggregate-methods-overtime_limit", 10);
  // One worker makes 10 of the 20 units. Overtime gives the other 10 for 30 in all; without it one worker is hired: 120.
  // The limit of 10 stays in the closed box.
  for (const [overtime, cost] of [[true, 30], [false, 120], [true, 30], [false, 120]]) {
    await user.tick("aggregate-methods-allow_overtime", overtime);
    await user.press("aggregate-methods-run_plan"); await user.shows("#aggregate-methods-plan_results", "Plan table");
    const total = (await planTotal(user)).filter((row) => /^Total/.test(row[0])).pop();
    yes(total && total.slice(1).map(money).some((value) => Math.abs(value - cost) < 1e-6), `overtime ${overtime}: the plan shows ${total}`);
    await user.tab("aggregate-step", "compare"); await user.press("aggregate-compare-run"); await user.shows("#aggregate-compare-table", "Chase");
    const rows = await user.page.locator("#aggregate-compare-table tr").evaluateAll((lines) => lines.map((line) => [...line.children].map((cell) => cell.innerText.trim())));
    const lp = rows.filter((row) => row[0] === "Linear programming");
    same(lp.map((row) => row.slice(2, 4).map(money)), [[cost, cost]], `overtime ${overtime}: cost of step 3 in the comparison`);
    await user.tab("aggregate-step", "plan");
  }
  user.healthy(); await user.close();
});
check("course example: the Level plan costs 1,086,790", async () => {
  const user = await open();
  await user.go("aggregate");
  await user.upload("aggregate-file", file("course.csv", ["Month,Demand,Working days", "Jan,1200,20", "Feb,1800,22", "Mar,1000,18", "Apr,1400,21"]));
  await user.shows("#aggregate-demand_status", "4 periods are ready");
  await user.press("aggregate-to_costs");
  for (const [name, value] of Object.entries({ starting_workforce: 120, starting_inventory: 300, ending_inventory: 400, productivity: 0.4, hiring: 800, firing: 1200, holding: 10, regular: 75, overtime: 0, subcontract: 0 }))
    await user.type(`aggregate-${name}`, value);
  await user.mark("aggregate-regular_basis", "worker_day"); await user.shows("#aggregate-regular_note", "187.5");
  await user.press("aggregate-to_plan"); await user.choose("aggregate-methods-method", "level"); await user.press("aggregate-methods-run_plan");
  await user.shows("#aggregate-methods-plan_results", "Plan table"); await planTotal(user);
  await user.shows("#aggregate-methods-plan_results", "1,086,790");
  user.healthy(); await user.close();
});
check("B51 the number of changes follows the plan until the user enters one", async () => {
  const user = await open();
  await user.go("aggregate");
  await user.mark("aggregate-source", "manual");
  const periods = (n) => ["Period,Demand,Working_days", ...Array.from({ length: n }, (_, i) => `M${i + 1},${100 + 10 * i},20`)].join("\n");
  const most = () => user.page.inputValue("#aggregate-methods-max_changes");
  await user.writeTable("aggregate-manual_periods", periods(2));
  await user.shows("#aggregate-demand_status", "2 periods are ready");
  await user.press("aggregate-to_costs"); await user.press("aggregate-to_plan"); await user.choose("aggregate-methods-method", "mixed");
  await user.page.waitForFunction(() => document.querySelector("#aggregate-methods-max_changes").value === "2");
  await user.tab("aggregate-step", "demand"); await user.type("aggregate-manual_periods", periods(6)); await user.tab("aggregate-step", "plan");
  await user.page.waitForFunction(() => document.querySelector("#aggregate-methods-max_changes").value === "3");
  await user.type("aggregate-methods-max_changes", 1);
  await user.tab("aggregate-step", "demand"); await user.type("aggregate-manual_periods", periods(4)); await user.shows("#aggregate-demand_status", "4 periods are ready");
  await user.tab("aggregate-step", "plan");
  same(await most(), "1", "a value of the user");
  user.healthy(); await user.close();
});

// ---------------------------------------------------------------- inventory: B27, B28, B29, B37
check("B27 B37 wrong cost columns are not used as S, and codes keep their zeros on the page and in both downloads", async () => {
  const user = await open();
  await user.go("inventory");
  await user.upload("inventory-file", file("backorder.csv", ["Item_code,Demand,Unit_cost,Backorder_cost", "007,1000,10,75", "SUM-123,500,4,150", ",300,2,20"]));
  await user.shows("#inventory-file_status", "items");
  await user.tab("inventory-method", "eoq");
  same(await user.page.inputValue("#inventory-col_order_cost"), "", "suggested column of S");
  await user.shows("#inventory-eoq_all_ui", "SUM-123");
  const fromCsv = readCsv(await user.download("inventory-eoq_all_csv", work));
  const book = readXlsx(await user.download("inventory-eoq_all_xlsx", work));
  const fromExcel = Object.values(book)[0];
  for (const table of [fromCsv, fromExcel]) {
    const at = (name) => table[0].findIndex((cell) => String(cell).toLowerCase() === name);
    const row = (code) => table.find((line) => line[at("item")] === code);
    yes(row("007") && row("SUM-123"), `items in the download: ${table.map((line) => line[at("item")])}`);
    same(Number(row("007")[at("s")]), 10, "S of 007"); same(Number(row("007")[at("q")]), 100, "Q of 007");
    const broken = table.find((line) => /code/i.test(String(line[at("status")])));
    yes(broken && String(broken[at("q")]) === "", "the row without a code has an error and no quantity");
  }
  same(typeof fromExcel[1][fromExcel[0].findIndex((cell) => cell === "Q")], "number", "numbers stay numbers in Excel");
  user.healthy(); await user.close();
});
check("column names: two costs ask for a choice, an unknown name is listed, and a monthly demand needs its unit", async () => {
  const user = await open();
  await user.go("inventory");
  await user.upload("inventory-file", file("two-costs.csv", ["Item_code,Demand,Unit_cost,Ordering_cost,Setup_cost", "A1,1000,10,40,10"]));
  await user.tab("inventory-method", "eoq"); await user.mark("inventory-holding_mode", "direct"); await user.type("inventory-holding", 2);
  await user.shows("#inventory-file_status", "can come from the columns Ordering_cost, Setup_cost"); await user.shows("#inventory-eoq_summary", "Order", false);
  yes(await user.page.locator("#inventory-columns").evaluate((box) => box.open), "the column boxes open while there is a question");
  await user.choose("inventory-col_order_cost", "Ordering_cost"); await user.shows("#inventory-eoq_summary", "Order 200 units"); await user.shows("#inventory-file_status", "Not used from the file: Setup_cost");
  await user.choose("inventory-col_order_cost", "Setup_cost"); await user.shows("#inventory-eoq_summary", "Order 100 units");
  await user.upload("inventory-file", file("monthly.csv", ["\u00dcr\u00fcn kodu;Ayl\u0131k talep;Birim maliyet;Sipari\u015f \u0130ptal Bedeli;S\u0130PAR\u0130\u015e MAL\u0130YET\u0130 (TL)", "A1;100;10;75;40"]));
  await user.shows("#inventory-file_status", "Not used from the file: Sipari\u015f \u0130ptal Bedeli"); await user.shows("#inventory-inputs_status", "states the time unit month"); await user.shows("#inventory-eoq_summary", "Order", false);
  yes(!await user.page.locator("#inventory-columns").evaluate((box) => box.open), "the column boxes close when nothing is asked");
  await user.choose("inventory-demand_unit", "month"); await user.shows("#inventory-eoq_summary", "Order 220 units"); // sqrt(2 x 1200 x 40 / 2) = 219.1
  user.healthy(); await user.close();
});
check("B28 B29 a discount is not a weight, and two distributions with other order quantities need a choice", async () => {
  const user = await open();
  await user.go("inventory"); await user.tab("inventory-method", "newsvendor"); await user.mark("inventory-nv_dist", "discrete");
  await user.mark("inventory-nv_table_source", "file");
  for (const [name, value] of Object.entries({ cost: 10, price: 16, salvage: 6, penalty: 0, start: 20 })) await user.type(`inventory-nv_${name}`, value);
  await user.upload("inventory-nv_file", file("discount.csv", ["Demand,Discount", "50,0.01", "150,0.09"]));
  await user.shows("#inventory-nv_summary", "needs a Probability (or Frequency) column");
  const none = async (when) => {
    yes(!/Order \d/.test(await user.text("#inventory-nv_summary")), `${when}: an order is shown`);
    same(await user.page.locator("#inventory-nv_csv").count(), 0, `${when}: download`);
  };
  await none("Demand and Discount");
  await user.upload("inventory-nv_file", file("close.csv", ["Demand,Probability,Frequency", "50,0.601,596", "150,0.399,404"]));
  await user.shows("#inventory-nv_weight_ui", "different distributions"); await none("before the choice");
  const pick = async (name) => { await user.page.locator("#inventory-nv_weight_ui label.radio-inline", { hasText: name }).click(); await user.idle(); };
  for (const [name, target, units] of [["Probability", 50, 30], ["Frequency", 150, 130]]) {
    await pick(name); await user.shows("#inventory-nv_summary", `Order ${units} more units`); await user.shows("#inventory-nv_summary", `The distribution comes from the ${name} column`);
    const table = readCsv(await user.download("inventory-nv_csv", work)).map((row) => row.join(" "));
    yes(table.some((row) => new RegExp(`\\b${units}\\b`).test(row)) && table.some((row) => new RegExp(`\\b${target}\\b`).test(row)), `${name}: ${table.join("; ")}`);
  }
  // The choice belongs to this file. The same numbers in two columns need no choice.
  await user.upload("inventory-nv_file", file("equal.csv", ["Demand,Probability,Frequency", "50,0.6,600", "150,0.4,400"]));
  await user.shows("#inventory-nv_summary", "start with 50 units"); await user.shows("#inventory-nv_weight_ui", "different distributions", false);
  user.healthy(); await user.close();
});

// ---------------------------------------------------------------- two people at the same time
check("two sessions with a file of the same name do not touch each other", async () => {
  const [one, two] = await Promise.all([open(), open()]);
  await series(one, numbered([10, 20, 30, 40]), "same.csv"); await series(two, numbered([110, 120, 130, 140]), "same.csv");
  for (const user of [one, two]) await user.type("forecasting-method_moving_average-n", 2);
  near(await runMethod(one, "moving_average"), 35, 1e-9); near(await runMethod(two, "moving_average"), 135, 1e-9);
  // One person edits, resets and removes. The other one keeps file, result and download.
  await openData(one);
  await one.page.locator("#data-table tbody tr").last().locator("td").last().dblclick();
  await one.page.keyboard.press("Control+A"); await one.page.keyboard.type("60"); await one.page.keyboard.press("Enter");
  await one.shows("#forecasting-method_moving_average-next_forecast", "Next-period forecast", false);
  near(await runMethod(one, "moving_average"), 45, 1e-9);
  await one.press("reset_section"); await one.page.locator("#reset_yes").click(); await one.idle();
  await one.go("data"); await one.press("library-clear"); await one.page.locator("#library-clear_yes").click();
  await one.shows('.tab-pane.active[data-value="data"]', "No files yet.");
  await two.shows("#forecasting-method_moving_average-next_forecast", "Next-period forecast: 135");
  await two.go("data"); await two.shows(".tab-pane.active .pp-files", "same.csv");
  one.healthy(); two.healthy(); await one.close(); await two.close();
});

// ---------------------------------------------------------------- every section, charts and tables
const sections = ["data", "forecasting", "aggregate", "learning", "facility_layout", "facility_location", "inventory"];
check("home, the menu and the seven sections open without an error, and Home names what the group added", async () => {
  const user = await open();
  await user.press("show_extras"); await user.shows(".modal", "Added by"); await user.page.locator(".modal-footer button").click();
  await user.page.locator(".modal-backdrop").waitFor({ state: "detached" });
  for (const section of [...sections, "home"]) {
    await user.go(section);
    same(await user.page.locator(".shiny-output-error:visible").evaluateAll((all) => all.map((node) => node.innerText.trim()).filter(Boolean)), [], `errors in ${section}`);
  }
  user.healthy(); await user.close();
});

// Moves the pointer over a chart and returns the values that appear below it.
const pointAt = async (user, id, x = 0.5, y = 0.5) => {
  const image = user.page.locator(`#${id} img`);
  await image.waitFor(); await image.scrollIntoViewIfNeeded();
  const box = await image.boundingBox();
  await user.page.mouse.move(box.x + box.width * x - 3, box.y + box.height * y);
  await user.page.mouse.move(box.x + box.width * x, box.y + box.height * y);
  await user.page.waitForFunction((name) => document.getElementById(`${name}_tip`).innerText.trim().length > 0, id);
  return user.text(`#${id}_tip`);
};
check("charts show the values under the pointer and open large", async () => {
  const user = await open({ width: 1440, height: 1000 });
  await user.go("learning"); await user.type("learning-unit", 4);
  await user.shows("#learning-summary", "Unit 4 takes 64");
  yes((await pointAt(user, "learning-curve")).includes("Time per unit"), "learning curve: values under the pointer");
  await user.press("learning-curve_expand");
  const large = user.page.locator("#learning-curve_large img");
  await large.waitFor();
  yes((await large.boundingBox()).width > (await user.page.locator("#learning-curve img").boundingBox()).width, "the large chart is wider");
  await user.page.keyboard.press("Escape"); await user.page.locator(".modal").waitFor({ state: "hidden" });
  await user.go("inventory");
  const seen = { abc: "Class", eoq: "On-hand stock", epq: "On-hand units", discount: "Order quantity", newsvendor: "Demand" };
  for (const [method, words] of Object.entries(seen)) {
    await user.tab("inventory-method", method);
    const tip = await pointAt(user, `inventory-${method === "newsvendor" ? "nv" : method}_plot`, 0.32, 0.53);
    yes(tip.includes(words), `${method}: ${tip}`);
  }
  await user.go("facility_location"); await user.tab("facility_location-method", "break_even");
  // Fixed cost + variable cost x volume for the volume under the pointer.
  const tip = await pointAt(user, "facility_location-cost_plot");
  yes(tip.includes("Volume") && /[0-9]/.test(tip), `break-even: ${tip}`);
  await user.tab("facility_location-method", "single");
  yes((await user.page.locator("#facility_location-map img").count()) === 1, "one map");
  user.healthy(); await user.close();
});

const paste = async (user, id, row, column, text) => {
  await user.cell(id, row, column).evaluate((cell, data) => {
    const board = new DataTransfer(); board.setData("text/plain", data);
    cell.dispatchEvent(new ClipboardEvent("paste", { clipboardData: board, bubbles: true, cancelable: true }));
  }, text);
  await user.idle();
};
const undo = async (user, id) => { await user.editor(id).getByRole("button", { name: "Undo" }).click(); await user.idle(); };
check("tables: add, rename, remove, Undo, arrow keys and text mode keep the linked tables together", async () => {
  const user = await open({ width: 1440, height: 1000 });
  await user.go("facility_layout");
  const trips = "facility_layout-trips", linked = [trips, "facility_layout-distances", "facility_layout-centroids"];
  const all = async () => Promise.all(linked.map((id) => user.cells(id)));
  const before = await all();
  const names = (table) => table.slice(1).map((line) => line[0]);
  await user.editor(trips).getByRole("button", { name: "Add department" }).click(); await user.idle();
  for (const [i, table] of (await all()).entries()) same(table.length, before[i].length + 1, `rows of ${linked[i]} after Add`);
  await undo(user, trips); same(await all(), before, "after Undo of Add");
  await user.setCell(trips, 1, 0, "Alpha");
  for (const table of await all()) yes(names(table).includes("Alpha") && !names(table).includes(before[0][1][0]), "the new name is in every table");
  await undo(user, trips); same(await all(), before, "after Undo of the name");
  await user.editor(trips).locator("button[data-remove]").last().click(); await user.idle();
  for (const [i, table] of (await all()).entries()) same(table.length, before[i].length - 1, `rows of ${linked[i]} after Remove`);
  await undo(user, trips); same(await all(), before, "after Undo of Remove");
  await user.cell(trips, 1, 2).click();
  const at = () => user.page.evaluate(() => [document.activeElement.dataset.i, document.activeElement.dataset.j].join());
  await user.page.keyboard.press("ArrowDown"); same(await at(), "2,2", "arrow down");
  await user.page.keyboard.press("ArrowUp"); same(await at(), "1,2", "arrow up");
  // The same names in text mode: one amount changes and so does the cost.
  const cost = async () => Number(/cost = ([0-9.,]+)/.exec(await user.text("#facility_layout-from_result"))[1].replace(/,/g, ""));
  const old = await cost(), text = await user.page.locator(`#${trips}`).inputValue();
  const lines = text.split("\n"), first = lines[1].split(",");
  const distance = Number((await user.cells(linked[1]))[1][2]);
  first[2] = String(Number(first[2]) + 7); lines[1] = first.join(",");
  await user.writeTable(trips, lines.join("\n"));
  near(await cost(), old + 7 * distance, 1e-6, "cost after 7 more trips");
  user.healthy(); await user.close();
});
check("tables: a copied block is pasted with or without its header, adds rows, and a wrong width changes nothing", async () => {
  const user = await open({ width: 1440, height: 1000 });
  await user.go("inventory"); await user.tab("inventory-method", "abc");
  const items = "inventory-abc_table", before = await user.cells(items);
  await paste(user, items, 1, 0, "Unit_cost;Item;Demand\n10;AA;50\n20;BB;100");
  same((await user.cells(items)).slice(1), [["AA", "50", "10"], ["BB", "100", "20"]], "columns follow the copied header");
  await undo(user, items); same(await user.cells(items), before, "after Undo");
  await paste(user, items, 1, 0, "AA\t3\t12,5\nBB\t4\t13,5");
  same((await user.cells(items)).slice(1, 3), [["AA", "3", "12.5"], ["BB", "4", "13.5"]], "block without a header");
  await undo(user, items);
  await paste(user, items, 1, 0, "Item;Extra\nA;2\nB;3");
  yes((await user.editor(items).locator(".facility-editor-status").innerText()).includes("but the copied block needs 2"), "the width is explained");
  same(await user.cells(items), before, "after a wrong width");
  await user.go("facility_layout");
  const trips = "facility_layout-trips", old = await user.cells(trips), last = old.length - 1;
  await paste(user, trips, 1, 0, "Department\tD1\tD2\nD1\t0\t3\nD2\t4\t0");
  same((await user.cells(trips)).slice(1), [["D1", "0", "3"], ["D2", "4", "0"]], "a whole table");
  await undo(user, trips); same(await user.cells(trips), old, "after Undo of the table");
  await paste(user, trips, last, last, "0\t5\n4\t0");
  same((await user.cells(trips)).length, old.length + 1, "the table grows by one department");
  await undo(user, trips); same(await user.cells(trips), old, "after Undo of the larger table");
  user.healthy(); await user.close();
});

// ---------------------------------------------------------------- run
async function runPart(wanted, part, parts) {
  const chosen = checks.filter((item) => item.name.toLowerCase().includes(wanted)).filter((_, i) => i % parts === part);
  const { chromium } = require("playwright");
  app = await startApp();
  // Without a UTF-8 locale Chromium cannot read files with names such as "\u015fase.csv" from the disk.
  browser = await chromium.launch({ env: { ...process.env, LC_ALL: process.env.LC_ALL || "C.UTF-8" } });
  if (part === 0) console.log(`Chromium ${browser.version()}, app ${app.appDir}`);
  let failed = 0;
  for (const item of chosen) {
    const started = Date.now();
    try {
      await Promise.race([item.run(), new Promise((_, reject) => setTimeout(() => reject(new Error("stopped after 120 seconds")), 120000).unref())]);
      console.log(`PASS ${item.name} (${((Date.now() - started) / 1000).toFixed(1)} s)`);
    } catch (error) {
      failed += 1;
      console.log(`FAIL ${item.name} | ${String(error.message).replace(/\u001b\[\d+m/g, "").split("\n").slice(0, 3).join(" ").slice(0, 700)}`);
      for (const context of browser.contexts()) await context.close();
    }
  }
  // An error in the R console is a failure even when the page looked right.
  const errors = app.log().split("\n").filter((line) => /^(Warning: )?Error/.test(line));
  if (errors.length) { failed += 1; console.log(`FAIL no error in the R console | ${errors.slice(0, 5).join(" | ")}`); }
  await browser.close(); await app.stop();
  fs.rmSync(work, { recursive: true, force: true });
  return failed;
}

// Three apps share the checks, so they finish sooner. Each app has its own R process, browser and port.
async function runAll(wanted) {
  const count = checks.filter((item) => item.name.toLowerCase().includes(wanted)).length;
  if (!count) throw new Error(`No browser check has "${wanted}" in its name.`);
  const parts = Math.min(count, Number(process.env.PP_BROWSER_APPS || 3));
  const results = await Promise.all(Array.from({ length: parts }, (_, part) => new Promise((resolve) => {
    const child = spawn(process.execPath, [__filename, wanted, `--part=${part}/${parts}`], { stdio: ["ignore", "pipe", "inherit"] });
    let text = ""; child.stdout.on("data", (data) => { text += data; process.stdout.write(data); });
    child.on("close", (code) => resolve({ code, text }));
  })));
  const lines = results.flatMap((result) => result.text.split("\n"));
  const passed = lines.filter((line) => line.startsWith("PASS ")).length;
  const failed = lines.filter((line) => line.startsWith("FAIL ")).length;
  console.log(`\n${passed} browser checks passed, ${failed} failed.`);
  fs.rmSync(work, { recursive: true, force: true });
  // A part that stopped before its checks is a failure as well.
  return failed === 0 && passed === count && results.every((result) => result.code === 0) ? 0 : 1;
}

(async () => {
  const words = process.argv.slice(2);
  const part = words.map((word) => /^--part=(\d+)\/(\d+)$/.exec(word)).find(Boolean);
  const wanted = (words.find((word) => !word.startsWith("--")) || "").toLowerCase();
  process.exit(part ? Math.min(1, await runPart(wanted, Number(part[1]), Number(part[2]))) : await runAll(wanted));
})().catch((error) => { console.error(error.message); process.exit(1); });
