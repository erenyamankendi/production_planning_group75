// What a person does in the app, as short steps: open a section, type, choose, upload, download.
// Every step waits for a visible condition. No step sleeps for a fixed time or hides a wrong value by trying again.
const fs = require("node:fs");
const path = require("node:path");
const zlib = require("node:zlib");

const wait = 20000;

class User {
  constructor(page) { this.page = page; this.problems = []; this.expected = []; }

  static async open(browser, url, { query = "", width = 1280, height = 900 } = {}) {
    const context = await browser.newContext({ viewport: { width, height }, acceptDownloads: true });
    const page = await context.newPage();
    page.setDefaultTimeout(wait);
    const user = new User(page);
    page.on("pageerror", (error) => user.problems.push(`page error: ${error.message}`));
    page.on("console", (message) => {
      // The browser asks for an icon that the app does not have. Nothing else may fail.
      if (message.type() === "error" && !/favicon\.ico/.test(message.location().url || "")) user.problems.push(`console: ${message.text()}`);
    });
    await page.goto(url + query);
    await page.waitForFunction(() => window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected());
    await user.idle();
    return user;
  }
  close() { return this.page.context().close(); }

  // The server has answered everything that the page sent. The page asks for a method that does not exist: the server
  // handles messages in order, so its refusal arrives after the answers to all earlier input. The second round covers
  // inputs that the first answers added to the page.
  async idle() {
    for (let round = 0; round < 2; round++) {
      await this.page.evaluate(() => new Promise((resolve) => {
        setTimeout(() => setTimeout(() => Shiny.shinyapp.makeRequest("pp-nothing", [], resolve, () => resolve())));
      }));
      await this.page.waitForFunction(() => !document.documentElement.classList.contains("shiny-busy"));
    }
  }

  // Opens a section: one of the buttons of Home or of the menu.
  async go(section) {
    await this.page.locator(`[data-pp-go="${section}"]:visible`).first().click();
    await this.page.locator(`.tab-pane.active[data-value="${section}"]`).waitFor();
    await this.idle();
  }
  async tab(list, value) {
    await this.page.locator(`#${list} a[data-value="${value}"]`).click();
    await this.idle();
  }
  // A text or number box. The value has arrived when the server list of inputs holds it.
  async type(id, value) {
    const box = this.page.locator(`#${id}`);
    await box.fill(String(value));
    await box.dispatchEvent("change");
    await this.holds(id, value);
  }
  async holds(id, value) {
    await this.page.waitForFunction(([name, want]) => {
      const values = Shiny.shinyapp.$inputValues;
      const found = Object.keys(values).find((key) => key.split(":")[0] === name);
      return found !== undefined && String(values[found]) === String(want);
    }, [id, value]);
    await this.idle();
  }
  // A list box, with or without the search field that Shiny adds.
  async choose(id, value) {
    await this.page.locator(`#${id}`).evaluate((select, wanted) => {
      if (select.selectize) select.selectize.setValue(wanted);
      else { select.value = wanted; select.dispatchEvent(new Event("change", { bubbles: true })); }
      if (select.value !== wanted) throw new Error(`"${wanted}" is not in the list ${select.id}`);
    }, value);
    await this.holds(id, value);
  }
  async mark(id, value) { // one of several round buttons
    await this.page.locator(`#${id} input[value="${value}"]`).evaluate((button) => button.click());
    await this.holds(id, value);
  }
  async tick(id, on) { await this.page.locator(`#${id}`).evaluate((box, want) => { if (box.checked !== want) box.click(); }, on); await this.holds(id, on); }
  async press(id) { await this.page.locator(`#${id}`).evaluate((button) => button.scrollIntoView({ block: "center" })); await this.page.locator(`#${id}`).click(); await this.idle(); }

  async upload(id, files) {
    await this.page.setInputFiles(`#${id}`, files);
    await this.page.waitForFunction((name) => {
      const bar = document.getElementById(`${name}_progress`);
      return bar && /Upload complete/i.test(bar.textContent);
    }, id);
    await this.idle();
  }
  // Presses a download link and keeps the file under its own name.
  async download(id, folder) {
    const link = this.page.locator(`#${id}`);
    await link.waitFor({ state: "attached" });
    await this.page.waitForFunction((name) => {
      const a = document.getElementById(name);
      return a && a.getAttribute("href") && !a.classList.contains("disabled");
    }, id);
    const [file] = await Promise.all([this.page.waitForEvent("download"), link.evaluate((a) => a.click())]);
    const target = path.join(folder, file.suggestedFilename());
    await file.saveAs(target);
    await this.idle();
    return target;
  }
  async text(selector) { return (await this.page.locator(selector).first().innerText()).replace(/\s+/g, " ").trim(); }
  // Waits until the text of an element holds (or no longer holds) the words.
  async shows(selector, words, present = true) {
    const clean = (text) => text.replace(/\s+/g, " ");
    try {
      await this.page.waitForFunction(([target, want, yes]) => {
        const node = document.querySelector(target);
        const found = Boolean(node) && node.innerText.replace(/\s+/g, " ").includes(want);
        return found === yes;
      }, [selector, clean(words), present]);
    } catch (error) {
      const node = this.page.locator(selector).first();
      const now = await node.count() ? clean(await node.innerText()).slice(0, 400) : "(not on the page)";
      throw new Error(`${selector} should ${present ? "" : "not "}show "${words}", but it shows "${now}"`);
    }
    await this.idle();
  }

  // ---- the editable tables of Facility and Inventory
  editor(id) { return this.page.locator(`.facility-editor:has(#${id})`); }
  cell(id, row, column) { return this.editor(id).locator(`input[data-i="${row}"][data-j="${column}"]`); }
  async cells(id) {
    return this.editor(id).evaluate((root) => {
      const rows = [];
      root.querySelectorAll(".facility-editor-grid table tr").forEach((line) => {
        const cells = [...line.querySelectorAll("th, td:not(.facility-end)")].map((cell) => {
          const input = cell.querySelector("input");
          return input ? input.value : cell.textContent.trim();
        });
        if (cells.length > 1) rows.push(cells);
      });
      return rows;
    });
  }
  async setCell(id, row, column, value) {
    const box = this.cell(id, row, column);
    await box.fill(String(value));
    await box.blur();
    await this.idle();
  }

  // The whole table as text, with the "Edit as text" button of the table.
  async writeTable(id, text) {
    await this.editor(id).getByRole("button", { name: "Edit as text" }).click();
    await this.type(id, text);
  }

  // The list of a session may only hold what this user did.
  healthy() { if (this.problems.length) throw new Error(this.problems.join("; ")); }
}

// ---- independent readers of the downloaded files
function readCsv(file) {
  const text = fs.readFileSync(file, "utf8").replace(/^\uFEFF/, "").replace(/\r\n?/g, "\n");
  const rows = []; let row = [], field = "", quoted = false;
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (c === '"') { if (quoted && text[i + 1] === '"') { field += '"'; i++; } else quoted = !quoted; }
    else if (!quoted && c === ",") { row.push(field); field = ""; }
    else if (!quoted && c === "\n") { rows.push([...row, field]); row = []; field = ""; }
    else field += c;
  }
  if (field || row.length) rows.push([...row, field]);
  return rows;
}

// An .xlsx file is a zip of XML files. Returns { sheet name: rows }, numbers as numbers and text as text.
function readXlsx(file) {
  const data = fs.readFileSync(file);
  const parts = {};
  let end = data.length - 22;
  while (end >= 0 && data.readUInt32LE(end) !== 0x06054b50) end--;
  let at = data.readUInt32LE(end + 16);
  for (let left = data.readUInt16LE(end + 10); left > 0; left--) {
    const nameSize = data.readUInt16LE(at + 28);
    const name = data.toString("utf8", at + 46, at + 46 + nameSize);
    const start = data.readUInt32LE(at + 42);
    const from = start + 30 + data.readUInt16LE(start + 26) + data.readUInt16LE(start + 28);
    const packed = data.subarray(from, from + data.readUInt32LE(at + 20));
    parts[name] = (data.readUInt16LE(at + 10) === 8 ? zlib.inflateRawSync(packed) : packed).toString("utf8");
    at += 46 + nameSize + data.readUInt16LE(at + 30) + data.readUInt16LE(at + 32);
  }
  const plain = (xml) => xml.replace(/<[^>]*>/g, "").replace(/&lt;/g, "<").replace(/&gt;/g, ">").replace(/&quot;/g, '"').replace(/&apos;/g, "'").replace(/&amp;/g, "&");
  const shared = ((parts["xl/sharedStrings.xml"] || "").match(/<si[ >][\s\S]*?<\/si>|<si\/>/g) || []).map(plain);
  const targets = {};
  for (const link of parts["xl/_rels/workbook.xml.rels"].match(/<Relationship [^>]*>/g)) targets[/Id="([^"]*)"/.exec(link)[1]] = /Target="([^"]*)"/.exec(link)[1];
  const sheets = {};
  for (const sheet of parts["xl/workbook.xml"].match(/<sheet [^>]*>/g)) {
    const target = targets[/r:id="([^"]*)"/.exec(sheet)[1]].replace(/^\/?(xl\/)?/, "xl/");
    sheets[plain(/name="([^"]*)"/.exec(sheet)[1])] = (parts[target].match(/<row[ >][\s\S]*?<\/row>/g) || []).map((row) => {
      const cells = [];
      for (const cell of row.match(/<c [^>]*?\/>|<c [\s\S]*?<\/c>/g) || []) {
        const letters = /r="([A-Z]+)/.exec(cell);
        const column = letters ? [...letters[1]].reduce((sum, letter) => sum * 26 + letter.charCodeAt(0) - 64, 0) - 1 : cells.length;
        const type = (/^<c [^>]*t="([^"]*)"/.exec(cell) || [])[1] || "n";
        const value = (/<v[^>]*>([\s\S]*?)<\/v>/.exec(cell) || [])[1];
        cells[column] = type === "s" ? shared[Number(value)] : type === "inlineStr" ? plain(cell) : value === undefined ? "" : type === "n" ? Number(value) : plain(value);
      }
      return Array.from(cells, (value) => value === undefined ? "" : value);
    });
  }
  return sheets;
}

module.exports = { User, readCsv, readXlsx };
