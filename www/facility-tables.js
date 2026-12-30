// Editable input tables. A Shiny textarea holds each complete table, so R reads one value per table.
// Tables with the same data-group (trips, distances and coordinates) always list the same names.
(() => {
  "use strict";

  const editors = [];
  const histories = new Map();
  const reloads = new Map();

  function parseTable(text) {
    text = text.replace(/^\uFEFF/, "").replace(/\r\n?/g, "\n");
    const delimiters = text.split("\n", 1)[0].replace(/"(?:[^"]|"")*"/g, "");
    const rows = parseRows(text, delimiters.includes("\t") ? "\t" : ",");
    if (!rows || rows.length < 2 || rows[0].length < 2 ||
        rows.some(r => r.length !== rows[0].length || r.some(v => v.includes("\n")))) return null;
    return rows;
  }

  function parseRows(text, sep) {
    const rows = [];
    let row = [], field = "", quoted = false;
    for (let i = 0; i < text.length; i++) {
      const c = text[i];
      if (c === '"' && (quoted || field === "")) {
        if (quoted && text[i + 1] === '"') { field += '"'; i++; }
        else quoted = !quoted;
      } else if (!quoted && c === sep) {
        row.push(field); field = "";
      } else if (!quoted && c === "\n") {
        if (row.length || field.trim()) rows.push([...row, field]);
        row = []; field = "";
      } else {
        field += c;
      }
    }
    if (row.length || field.trim()) rows.push([...row, field]);
    return quoted ? null : rows;
  }

  function csvField(value) {
    return /[",\r\n\t]/.test(value) ? '"' + value.replace(/"/g, '""') + '"' : value;
  }

  const isNumber = value => value.trim() !== "" && Number.isFinite(Number(value));
  const key = value => value.trim().toLowerCase().replace(/[_\s]+/g, " ");

  // 0,4 and 12,75 can only be decimals. 1,500 could be a thousands separator, so it stays and is marked.
  function decimalPoint(value) {
    const v = value.trim();
    return /^-?\d+,\d+$/.test(v) && !/^-?[1-9]\d{0,2},\d{3}$/.test(v) ? v.replace(",", ".") : v;
  }

  // "Month 3" is followed by "Month 4". Otherwise the name of the entry is used, such as "Department 5".
  function unusedName(noun, taken) {
    const used = new Set(taken.map(key));
    const last = /^(|.*[A-Za-z\u00c0-\u024f_ ])(\d{1,3})$/.exec((taken[taken.length - 1] || "").trim());
    if (last && !used.has(key(last[1] + (Number(last[2]) + 1)))) return last[1] + (Number(last[2]) + 1);
    const base = noun.charAt(0).toUpperCase() + noun.slice(1) + " ";
    let n = used.size + 1;
    while (used.has(key(base + n))) n++;
    return base + n;
  }

  function el(tag, className, text) {
    const node = document.createElement(tag);
    if (className) node.className = className;
    if (text) node.textContent = text;
    return node;
  }

  function button(caption, action, className) {
    const node = el("button", className || "btn btn-default btn-sm", caption);
    node.type = "button";
    node.addEventListener("click", action);
    return node;
  }

  class Editor {
    constructor(root) {
      const data = root.dataset;
      this.raw = root.querySelector(".facility-editor-raw");
      this.text = this.raw.querySelector("textarea");
      this.grid = root.querySelector(".facility-editor-grid");
      this.actions = root.querySelector(".facility-editor-actions");
      this.status = root.querySelector(".facility-editor-status");
      this.label = root.querySelector(".facility-editor-title").textContent;
      this.rowNoun = data.row;
      this.columnNoun = data.column || "";
      this.square = data.square === "yes";
      this.named = data.named === "yes";
      this.fill = data.fill || "";
      this.allow = data.allow ? data.allow.split(" ") : [];
      this.numbers = data.numbers !== "no";
      this.blank = data.blank || ""; // "all" or "diagonal": empty cells that R can read.
      this.extra = data.extra || ""; // An optional column of a square table that is not one of its names.
      this.locked = JSON.parse(data.locked);
      this.group = data.group || this.text.id;
      this.rows = parseTable(this.text.value);
      if (!histories.has(this.group)) histories.set(this.group, []);
      editors.push(this);
      this.grid.addEventListener("paste", event => this.paste(event));
      this.grid.addEventListener("keydown", event => this.keydown(event));
      // A file or Reset replaces the text, so the cells are drawn again.
      window.jQuery(this.text).on("change", () => this.reload());
    }

    get members() { return editors.filter(e => e.group === this.group); }
    get linked() { return this.members.length > 1 || this.square; }
    isExtra(j) { return this.extra !== "" && j > 0 && key(this.rows[0][j]) === key(this.extra); }
    isLocked(j) { return !this.columnNoun || j === 0 || this.isExtra(j) || this.locked.some(h => key(h) === key(this.rows[0][j])); }
    isName(i, j) { return i === 0 || (j === 0 && this.named); }
    // Files may bring further columns that the method does not use.
    isUnused(j) { return !this.columnNoun && !this.locked.some(h => key(h) === key(this.rows[0][j])); }
    isNumeric(j) { return this.numbers || this.isExtra(j); }
    isValue(value, j) { return this.isNumeric(j) && isNumber(value) || !this.isExtra(j) && this.allow.includes(value.trim().toUpperCase()); }
    isValid(i, j) {
      const value = this.rows[i][j].trim();
      if (value === "" || value === "-") {
        if (this.blank === "all" && !this.isExtra(j)) return true;
        if (this.blank === "diagonal" && key(this.rows[i][0]) === key(this.rows[0][j])) return true;
      }
      return this.isUnused(j) || this.isValue(value, j);
    }
    names() { return this.rows.slice(1).map(row => row[0].trim()); }
    heads() { return this.rows[0].filter((_, j) => j > 0 && !this.isExtra(j)).map(h => h.trim()); }
    get everywhere() { return this.members.length > 1 ? " from every table of " + this.rowNoun + "s" : ""; }

    // ---- history: one entry restores every table in the group
    snapshot() { return this.members.map(e => e.text.value); }
    remember(state) {
      const history = histories.get(this.group);
      history.push(state || this.snapshot());
      if (history.length > 50) history.shift();
    }
    undo() {
      const state = histories.get(this.group).pop();
      if (!state) return;
      this.members.forEach((e, k) => {
        e.text.value = state[k];
        e.text.dispatchEvent(new Event("input", { bubbles: true }));
        if (e.grid.hidden) return;
        e.rows = parseTable(state[k]);
        if (e.rows) e.draw(); else e.showText();
      });
      this.say("Last change undone.");
      const target = this.actions.querySelector(".facility-undo:not([hidden])") || this.actions.querySelector("button");
      if (target) target.focus();
    }

    sync() {
      this.text.value = this.rows.map(row => row.map(csvField).join(",")).join("\n");
      this.text.dispatchEvent(new Event("input", { bubbles: true }));
    }
    commit() {
      this.sync();
      if (!this.grid.hidden) this.draw();
    }

    // ---- names shared by a group
    // Rebuild a table for the given names. Known names keep their values and new ones start with the fill value.
    arrange(names) {
      if (this.grid.hidden) this.rows = parseTable(this.text.value); // The text may have been edited.
      if (!this.rows) return;
      const old = this.rows, find = name => old.findIndex((row, i) => i > 0 && key(row[0]) === key(name));
      const others = old[0].map((_, j) => j).filter(j => j > 0 && (!this.square || this.isExtra(j)));
      const columns = this.square ? [...names.map(name => old[0].findIndex((h, j) => j > 0 && key(h) === key(name))), ...others] : others;
      const header = [old[0][0], ...(this.square ? names : []), ...others.map(j => old[0][j])];
      this.rows = [header, ...names.map((name, r) => {
        const i = find(name);
        return [name, ...columns.map((j, c) => i > 0 && j > 0 ? old[i][j] : this.square && this.numbers && r === c ? "0" : this.fill)];
      })];
      this.commit();
    }
    shareNames() {
      const own = this.names();
      const names = this.square ? this.heads() : [];
      own.forEach(name => { if (!names.some(n => key(n) === key(name))) names.push(name); });
      if (names.some(name => !name) || new Set(names.map(key)).size < names.length ||
          new Set(own.map(key)).size < own.length) return this.commit();
      this.members.forEach(e => e.arrange(names));
    }
    rename(before, after) {
      this.members.forEach(e => {
        if (e.grid.hidden) e.rows = parseTable(e.text.value);
        if (!e.rows) return;
        e.rows.forEach((row, i) => { if (i > 0 && key(row[0]) === key(before)) row[0] = after; });
        if (e.square) e.rows[0] = e.rows[0].map((h, j) => j > 0 && !e.isExtra(j) && key(h) === key(before) ? after : h);
        e.sync();
        // The cell being left is redrawn in place so that the next click or Tab keeps its target.
        if (!e.grid.hidden) e.refresh();
      });
    }

    // ---- changes of size
    addRow() {
      this.remember();
      if (this.linked) {
        const name = unusedName(this.rowNoun, [...(this.square ? this.heads() : []), ...this.names()]);
        const names = [...this.names(), name];
        this.members.forEach(e => e.arrange(names));
        this.say(this.members.length > 1 ? name + " added to every table of " + this.rowNoun + "s. Type its name." : name + " added. Type its name.");
      } else {
        const row = Array(this.rows[0].length).fill(this.fill);
        if (this.named) row[0] = unusedName(this.rowNoun, this.names());
        this.rows.push(row);
        this.message = "";
        this.warn = false;
        this.commit();
      }
      this.focus(this.rows.length - 1, 0);
    }
    addColumn() {
      this.remember();
      const name = unusedName(this.columnNoun, this.rows[0].slice(this.locked.length));
      this.message = "";
      this.warn = false;
      this.rows.forEach((row, i) => row.push(i === 0 ? name : this.fill));
      this.commit();
      this.focus(0, this.rows[0].length - 1);
    }
    addExtra() {
      this.remember();
      this.rows.forEach((row, i) => row.push(i === 0 ? this.extra : ""));
      this.say("");
      this.commit();
      this.focus(1, this.rows[0].length - 1);
    }
    removeRow(i) {
      const name = this.named ? this.rows[i][0].trim() : "";
      this.remember();
      if (this.linked) this.removeName(name, i);
      else { this.rows.splice(i, 1); this.commit(); }
      this.say((name || "Row " + i) + " removed" + this.everywhere + ".");
      this.focus(Math.min(i, this.rows.length - 1), 0);
    }
    removeColumn(j) {
      const name = this.rows[0][j].trim();
      this.remember();
      if (this.square && !this.isExtra(j)) this.removeName(name);
      else { this.rows.forEach(row => row.splice(j, 1)); this.commit(); }
      this.say((name || "Column " + (j + 1)) + " removed" + this.everywhere + ".");
      this.focus(0, Math.min(j, this.rows[0].length - 1));
    }
    removeName(name, i) {
      const names = this.names().filter((n, k) => i ? k !== i - 1 : key(n) !== key(name));
      this.members.forEach(e => e.arrange(names));
    }

    // ---- paste
    paste(event) {
      const cell = event.target.closest("[data-i]");
      const clip = event.clipboardData && event.clipboardData.getData("text/plain");
      if (!cell || !clip) return;
      const text = clip.replace(/\r\n?/g, "\n");
      if (!/[\t\n]/.test(text.trim())) return; // One value: ordinary paste.
      event.preventDefault();
      // Excel separates columns with tabs. Commas or semicolons separate columns only when every line has them.
      const lines = text.split("\n").filter(line => line.trim());
      const separates = s => lines.length > 1 && lines.every(line => line.split(s).length > 1);
      const sep = text.includes("\t") ? "\t" : separates(";") ? ";" : separates(",") ? "," : "\t";
      const block = (parseRows(text, sep) || []).map(row => row.map(v => v.replace(/\s+/g, " ").trim()));
      const width = Math.max(0, ...block.map(row => row.length));
      if (!width) return this.say("The copied cells could not be read. Copy a rectangular block of cells.", true);
      block.forEach(row => { while (row.length < width) row.push(""); });
      const before = this.snapshot();
      const old = this.rows.map(row => row.slice());
      const problem = this.hasHeader(block, +cell.dataset.i, +cell.dataset.j) ? this.replaceWith(block)
        : this.fillFrom(block, +cell.dataset.i, +cell.dataset.j);
      if (problem) {
        this.rows = old;
        return this.say(problem, true);
      }
      this.rows.forEach((row, i) => row.forEach((v, j) => { if (!this.isName(i, j)) row[j] = this.tidy(v, j); }));
      this.remember(before);
      if (this.linked) this.shareNames(); else this.commit();
      this.say("Pasted. The table now has " + (this.rows.length - 1) + " " + (this.rows.length === 2 ? "row" : "rows") +
        (this.columnNoun ? " and " + this.rows[0].length + " columns." : "."));
      this.focus(Math.min(+cell.dataset.i, this.rows.length - 1), Math.min(+cell.dataset.j, this.rows[0].length - 1));
    }
    hasHeader(block, i, j) {
      if (block.length < 2 || block[0].length < 2) return false;
      const labels = block[0].slice(1).filter(v => !this.extra || key(v) !== key(this.extra));
      if (labels.every(v => v !== "" && !this.allow.includes(v.toUpperCase()) && !isNumber(v) && !isNumber(decimalPoint(v)) && !/^[-\d.,\s]+$/.test(v))) return true;
      // Numbered departments or locations: an empty corner, or the same labels across and down.
      if (j !== 0 || i > 1 || !this.columnNoun && !this.square) return false;
      return block[0][0] === "" || (this.square && labels.length === block.length - 1 &&
        labels.every((v, k) => v === block[k + 1][0]));
    }
    replaceWith(block) {
      const header = block[0], own = this.rows[0];
      if (this.columnNoun || this.square) {
        // Required columns are recognised by name first, then taken from left to right.
        const order = this.match(this.locked, header);
        if (order.includes(-1) || header.length <= this.locked.length) {
          return "Copy at least " + (this.locked.length + 1) + " columns: " + this.locked.join(", ") + " and one more.";
        }
        const rest = header.map((_, j) => j).filter(j => !order.includes(j));
        this.rows = block.map(row => [...order, ...rest].map(j => row[j]));
        this.rows[0].splice(0, this.locked.length, ...this.locked);
        return null;
      }
      const order = this.match(own, header);
      const byName = own.every(h => header.some(v => key(v) === key(h)));
      if (header.length !== own.length && !byName) return this.widthProblem(header.length);
      this.rows = [own.slice(), ...block.slice(1).map(row => order.map(j => row[j]))];
      return null;
    }
    tidy(value, j) {
      const v = value.trim(), upper = v.toUpperCase();
      return !this.isExtra(j) && this.allow.includes(upper) ? upper : this.isNumeric(j) ? decimalPoint(v) : v;
    }
    match(wanted, header) {
      const order = wanted.map(h => header.findIndex(v => key(v) === key(h)));
      return order.map(j => {
        if (j >= 0) return j;
        const free = header.findIndex((_, k) => !order.includes(k));
        if (free >= 0) order[order.indexOf(-1)] = free;
        return free;
      });
    }
    widthProblem(width) {
      return "This table has " + this.rows[0].length + " columns (" + this.rows[0].join(", ").replace(/_/g, " ") +
        "), but the copied block needs " + width + ". Copy only these columns.";
    }
    fillFrom(block, i, j) {
      const width = j + block[0].length;
      const extra = this.rows[0].findIndex((_, k) => this.isExtra(k));
      if (extra > 0 && width > extra + 1) return "Paste the letters and the " + this.extra + " column separately, or include the column names.";
      if (width > this.rows[0].length && !this.columnNoun && !this.square) return this.widthProblem(width);
      if (i === 0 && block[0].some((_, k) => this.isLocked(j + k) && !this.square)) return "Select a cell below the column names, then paste.";
      while (this.rows[0].length < width) {
        const name = unusedName(this.columnNoun, [...(this.square ? this.names() : []), ...this.rows[0].slice(this.locked.length)]);
        this.rows.forEach((row, r) => row.push(r === 0 ? name : this.fill));
      }
      while (this.rows.length < i + block.length) {
        const row = Array(this.rows[0].length).fill(this.fill);
        if (this.named) {
          // A square table reuses the names of its new columns before inventing others.
          const extra = this.square && this.heads().find(h => !this.names().some(n => key(n) === key(h)));
          row[0] = extra || unusedName(this.rowNoun, [...(this.square ? this.heads() : []), ...this.names()]);
        }
        this.rows.push(row);
      }
      block.forEach((row, r) => row.forEach((v, c) => { this.rows[i + r][j + c] = v; }));
      if (this.square) {
        // Names pasted down the first column also rename the matching columns, and the other way round.
        if (j === 0 && i > 0) block.forEach((row, r) => { if (i + r < this.rows[0].length && !this.isExtra(i + r)) this.rows[0][i + r] = row[0]; });
        if (i === 0) block[0].forEach((v, c) => { if (j + c > 0 && j + c < this.rows.length) this.rows[j + c][0] = v; });
      }
      return null;
    }

    // ---- keyboard
    keydown(event) {
      const input = event.target.closest("input[data-i]");
      if (!input) return;
      const i = +input.dataset.i, j = +input.dataset.j;
      const go = (r, c) => { if (this.focus(r, c)) event.preventDefault(); };
      const whole = input.selectionStart === 0 && input.selectionEnd === input.value.length;
      if (event.key === "Enter") {
        event.preventDefault();
        if (event.shiftKey) this.focus(i - 1, j);
        else if (!this.focus(i + 1, j) && !this.focus(i, j + 1)) input.blur();
      } else if (event.key === "ArrowDown") go(i + 1, j);
      else if (event.key === "ArrowUp") go(i - 1, j);
      else if (event.key === "ArrowLeft" && (whole || input.selectionEnd === 0)) go(i, j - 1);
      else if (event.key === "ArrowRight" && (whole || input.selectionStart === input.value.length)) go(i, j + 1);
      else if (event.key === "Escape") { input.value = this.before; input.dispatchEvent(new Event("input")); input.select(); }
      else if ((event.ctrlKey || event.metaKey) && !event.shiftKey && event.key.toLowerCase() === "z" && input.value === this.before) {
        event.preventDefault();
        this.undo();
      }
    }
    focus(i, j) {
      const input = this.grid.querySelector('input[data-i="' + i + '"][data-j="' + j + '"]');
      if (input) input.focus();
      return Boolean(input);
    }

    // ---- display
    say(message, warn) {
      this.message = message || "";
      this.warn = Boolean(warn);
      this.showStatus();
    }
    showStatus() {
      let open = 0, blank = true;
      this.grid.querySelectorAll("tbody input").forEach(input => {
        const i = +input.dataset.i, j = +input.dataset.j;
        const bad = this.isName(i, j) ? !this.rows[i][j].trim() : !this.isValid(i, j);
        input.parentNode.classList.toggle("is-open", bad);
        input.setAttribute("aria-invalid", bad ? "true" : "false");
        if (!bad) return;
        open++;
        if (input.value.trim()) blank = false;
      });
      const need = open ? (open === 1 ? "1 highlighted cell needs" : open + " highlighted cells need") + " a value" +
        (this.allow.length ? " (" + (this.numbers ? "a number or " : "") + this.allow.join(", ") + ")." : ".") +
        (blank || !this.numbers ? "" : " Use a decimal point and no thousands separator.") : "";
      this.status.textContent = [this.message, need].filter(Boolean).join(" ") ||
        "Copied Excel cells can be pasted into the table. It grows to fit.";
      this.status.classList.toggle("is-warning", this.warn);
      const undo = this.actions.querySelector(".facility-undo");
      if (undo) undo.hidden = !histories.get(this.group).length;
      const extra = this.actions.querySelector(".facility-add-extra");
      if (extra) extra.hidden = this.rows[0].some((_, j) => this.isExtra(j));
    }
    // Values and column widths of the existing cells, without rebuilding them.
    refresh() {
      this.grid.querySelectorAll("input[data-i]").forEach(input => {
        const value = this.rows[input.dataset.i][input.dataset.j];
        if (input.value !== value) input.value = value;
      });
      this.grid.querySelectorAll("button[data-remove]").forEach(node => this.nameRemove(node));
      this.fit();
      this.showStatus();
    }
    // Each column is as wide as its longest text, so more departments fit side by side.
    fit() {
      const pen = document.createElement("canvas").getContext("2d");
      const style = getComputedStyle(this.grid);
      this.rows[0].forEach((_, j) => {
        const cell = this.grid.querySelector("thead tr").cells[j];
        const widths = this.rows.map((row, i) => {
          pen.font = (i ? "400 " : "700 ") + style.fontSize + " " + style.fontFamily;
          return pen.measureText(row[j]).width;
        });
        const room = cell.querySelector("button") && !cell.classList.contains("facility-quiet") ? 36 : 18;
        cell.style.minWidth = Math.ceil(Math.min(Math.max(28, ...widths), 240) + room) + "px";
      });
    }
    nameRemove(node) {
      const [i, j] = node.dataset.remove.split(",").map(Number);
      const name = this.rows[i][j].trim() || (i ? "row " + i : "column " + (j + 1));
      node.title = "Delete " + (i && !this.named ? "row " + i : name) + (this.isExtra(j) ? "" : this.everywhere);
      node.setAttribute("aria-label", node.title);
    }
    removeButton(i, j, action, blocked) {
      const node = button("\u00d7", action, "facility-remove");
      node.dataset.remove = i + "," + j;
      node.tabIndex = -1; // Tab stays on the cells, as in a spreadsheet.
      node.disabled = blocked;
      this.nameRemove(node);
      return node;
    }
    cell(i, j) {
      const cell = el(i === 0 || (j === 0 && this.named) ? "th" : "td");
      if (cell.tagName === "TH") cell.scope = i === 0 ? "col" : "row";
      if (i === 0 && this.isLocked(j)) {
        cell.appendChild(el("span", "facility-locked", this.rows[0][j].replace(/_/g, " ")));
        return cell;
      }
      const input = el("input");
      input.type = "text";
      input.autocomplete = "off";
      if (!this.isName(i, j)) input.inputMode = this.isNumeric(j) && !this.allow.length ? "decimal" : "text";
      input.value = this.rows[i][j];
      input.dataset.i = i;
      input.dataset.j = j;
      input.setAttribute("aria-label", i === 0 ? "Column " + (j + 1) + " name" : "Row " + i + ", column " + (j + 1));
      const shared = this.linked && this.isName(i, j);
      let state;
      input.addEventListener("focus", () => {
        this.before = input.value;
        state = this.snapshot();
        input.select();
      });
      input.addEventListener("input", () => {
        if (shared) return; // A shared name changes everywhere at once, when the cell is left.
        this.rows[i][j] = input.value;
        this.sync();
        this.showStatus();
      });
      input.addEventListener("blur", () => {
        const before = this.before;
        if (!input.isConnected) return;
        const value = this.isName(i, j) ? input.value.trim() : this.tidy(input.value, j);
        if (value === before) { input.value = value; return; }
        if (shared) {
          const others = this.names().concat(this.square ? this.heads() : []).filter(n => key(n) !== key(before));
          if (!value || others.some(n => key(n) === key(value))) {
            input.value = before;
            return this.say(value ? "Another " + this.rowNoun + " is already called " + value + "." : "Every " + this.rowNoun + " needs a name.", true);
          }
        }
        this.remember(state);
        this.message = "";
        this.warn = false;
        if (shared && before.trim()) this.rename(before, value);
        else { this.rows[i][j] = value; input.value = value; this.sync(); this.refresh(); }
      });
      cell.appendChild(input);
      return cell;
    }
    draw() {
      const { rows } = this;
      const table = el("table");
      table.setAttribute("aria-label", this.label);
      const head = table.createTHead(), body = table.createTBody();
      const least = this.linked ? 2 : 1;
      rows.forEach((row, i) => {
        const tr = (i === 0 ? head : body).insertRow();
        row.forEach((_, j) => {
          const cell = this.cell(i, j);
          if (i === 0 && (!this.isLocked(j) || this.isExtra(j))) {
            const last = !this.isExtra(j) && this.heads().filter((_, k) => this.square || !this.isLocked(k + 1)).length <= (this.square ? 2 : 1);
            cell.classList.add("facility-column");
            // The x of the row deletes the same name, so here the one above the column appears under the pointer.
            if (this.square && !this.isExtra(j)) cell.classList.add("facility-quiet");
            cell.appendChild(this.removeButton(0, j, () => this.removeColumn(j), last));
          }
          tr.appendChild(cell);
        });
        const gutter = el("td", "facility-end");
        if (i > 0) gutter.appendChild(this.removeButton(i, 0, () => this.removeRow(i), rows.length - 1 <= least));
        tr.appendChild(gutter);
      });
      this.grid.replaceChildren(table);
      this.fit();
      this.showStatus();
    }
    reload() {
      if (this.grid.hidden || this.text.value === this.rows.map(row => row.map(csvField).join(",")).join("\n")) return;
      histories.get(this.group).length = 0;
      if (!this.showGrid()) this.showText();
      this.members.forEach(e => { if (!e.grid.hidden) e.showStatus(); });
      // One file or Reset fills several tables, one after the other. The tables it leaves out get the same names.
      const loaded = reloads.get(this.group) || new Set();
      if (!loaded.size) setTimeout(() => {
        reloads.delete(this.group);
        const lists = [...loaded].map(e => e.rows ? e.names().map(key).sort().join("\n") : null);
        if (!this.linked || lists.some(list => list === null || list !== lists[0])) return;
        const source = [...loaded][0], names = source.names();
        if (names.some(n => !n) || new Set(names.map(key)).size < names.length) return;
        this.members.filter(e => !loaded.has(e)).forEach(e => {
          if (e.grid.hidden || e.names().map(key).sort().join("\n") === lists[0]) return;
          e.arrange(names);
          e.say("The " + e.rowNoun + "s now follow the loaded table.");
        });
      }, 100);
      reloads.set(this.group, loaded.add(this));
    }
    showGrid() {
      const parsed = parseTable(this.text.value);
      if (!parsed) return false;
      this.rows = parsed;
      this.grid.hidden = false;
      this.raw.hidden = true;
      const undo = button("Undo", () => this.undo(), "btn btn-default btn-sm facility-undo");
      this.actions.replaceChildren(button("Add " + this.rowNoun, () => this.addRow()));
      if (this.columnNoun && !this.square) this.actions.append(button("Add " + this.columnNoun, () => this.addColumn()));
      if (this.extra) this.actions.append(button("Add " + this.extra.toLowerCase() + " column", () => this.addExtra(), "btn btn-default btn-sm facility-add-extra"));
      this.actions.append(undo, button("Edit as text", () => { this.remember(); this.showText(); this.text.focus(); },
        "btn btn-link btn-sm facility-as-text"));
      this.message = "";
      this.warn = false;
      this.draw();
      return true;
    }
    showText() {
      this.raw.hidden = false;
      this.grid.hidden = true;
      this.status.textContent = "";
      this.actions.replaceChildren(button("Back to table", () => {
        if (this.showGrid()) {
          if (this.linked) this.shareNames();
          return;
        }
        this.status.textContent = "To edit cells, use a rectangular table with one header row and one line per record.";
        this.status.classList.add("is-warning");
      }));
    }
  }

  document.addEventListener("DOMContentLoaded", () => {
    document.querySelectorAll(".facility-editor").forEach(root => new Editor(root));
    editors.forEach(editor => { if (!editor.showGrid()) editor.showText(); });
  });
})();
