// A Shiny textarea holds the complete table, including while the grid is visible.
(() => {
  "use strict";

  function parseTable(text) {
    text = text.replace(/^\uFEFF/, "").replace(/\r\n?/g, "\n");
    const delimiters = text.split("\n", 1)[0].replace(/"(?:[^"]|"")*"/g, "");
    const sep = delimiters.includes("\t") ? "\t" : ",";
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
    if (quoted || rows.length < 2 || rows[0].length < 2 ||
        rows.some(r => r.length !== rows[0].length || r.some(v => v.includes("\n")))) return null;
    return rows;
  }

  function csvField(value) {
    return /[",\r\n\t]/.test(value) ? '"' + value.replace(/"/g, '""') + '"' : value;
  }

  function mount(editor) {
    const raw = editor.querySelector(".facility-editor-raw");
    const text = raw.querySelector("textarea");
    const grid = editor.querySelector(".facility-editor-grid");
    const actions = editor.querySelector(".facility-editor-actions");
    const label = editor.querySelector(".facility-editor-title").textContent;
    let rows, deleted = null;

    function button(caption, action) {
      const el = document.createElement("button");
      el.type = "button";
      el.className = "btn btn-default btn-sm";
      el.textContent = caption;
      el.addEventListener("click", action);
      return el;
    }

    // Delete buttons. The last row stays, and a table keeps its name column and one more column.
    function remover(kind, name, action) {
      const el = document.createElement("button");
      el.type = "button";
      el.className = "facility-remove";
      el.textContent = "\u00d7";
      el.title = "Delete this " + kind;
      el.setAttribute("aria-label", "Delete " + kind + " " + name);
      el.addEventListener("click", () => {
        deleted = rows.map(row => [...row]);
        action();
        sync(); draw(); drawActions();
        actions.querySelector(".facility-undo").focus();
      });
      return el;
    }

    function sync() {
      text.value = rows.map(row => row.map(csvField).join(",")).join("\n");
      text.dispatchEvent(new Event("input", { bubbles: true }));
    }

    function showRaw() {
      raw.hidden = false;
      grid.hidden = true;
      actions.replaceChildren(button("Edit cells", () => {
        if (!showGrid()) {
          const message = document.createElement("span");
          message.setAttribute("role", "status");
          message.textContent = "To edit cells, use a rectangular table with one header row and one line per record.";
          actions.replaceChildren(actions.firstChild, message);
        }
      }));
    }

    function draw() {
      const table = document.createElement("table");
      table.setAttribute("aria-label", label);
      const head = table.createTHead();
      const body = table.createTBody();
      rows.forEach((row, i) => {
        const tr = (i === 0 ? head : body).insertRow();
        row.forEach((value, j) => {
          const cell = document.createElement(i === 0 ? "th" : "td");
          if (i === 0) cell.scope = "col";
          const input = document.createElement("input");
          input.type = "text";
          input.value = value;
          input.setAttribute("aria-label", i === 0 ? "Column " + (j + 1) + " name" :
            "Row " + i + ", column " + (j + 1));
          input.addEventListener("input", () => {
            rows[i][j] = input.value;
            if (deleted) { deleted = null; drawActions(); }
            sync();
          });
          // Enter moves to the same column of the next row, as in a spreadsheet.
          input.addEventListener("keydown", event => {
            if (event.key !== "Enter") return;
            event.preventDefault();
            const next = grid.querySelectorAll("tr")[i + (event.shiftKey ? -1 : 1)];
            const target = next && next.querySelectorAll('input[type="text"]')[j];
            if (target) { target.focus(); target.select(); }
          });
          cell.appendChild(input);
          if (i === 0 && j > 0 && editor.dataset.columns === "yes" && row.length > 2) {
            cell.classList.add("facility-column");
            cell.appendChild(remover("column", value || String(j + 1), () => rows.forEach(r => r.splice(j, 1))));
          }
          tr.appendChild(cell);
        });
        const end = document.createElement("td");
        end.className = "facility-end";
        if (i > 0 && rows.length > 2) end.appendChild(remover("row", row[0] || String(i), () => rows.splice(i, 1)));
        tr.appendChild(end);
      });
      grid.replaceChildren(table);
    }

    function showGrid() {
      const parsed = parseTable(text.value);
      if (!parsed) return false;
      rows = parsed;
      draw();
      grid.hidden = false;
      raw.hidden = true;
      deleted = null;
      drawActions();
      return true;
    }

    function drawActions() {
      const addRow = button("Add row", () => {
        deleted = null; drawActions();
        rows.push(Array(rows[0].length).fill(""));
        sync(); draw();
        grid.querySelector("tbody tr:last-child input").focus();
      });
      actions.replaceChildren(addRow);
      if (editor.dataset.columns === "yes") {
        actions.appendChild(button("Add column", () => {
          deleted = null; drawActions();
          rows.forEach(row => row.push(""));
          sync(); draw();
          grid.querySelector("thead th:last-of-type input").focus();
        }));
      }
      actions.appendChild(button("Paste or resize table", () => { showRaw(); text.focus(); }));
      if (deleted) {
        const undo = button("Undo delete", () => {
          rows = deleted; deleted = null;
          sync(); draw(); drawActions();
          grid.querySelector("tbody input").focus();
        });
        undo.classList.add("facility-undo");
        actions.appendChild(undo);
      }
    }

    if (!showGrid()) showRaw();
    // A file or Reset replaces the text, so the cells are drawn again.
    window.jQuery(text).on("change", () => {
      if (!grid.hidden && text.value !== rows.map(row => row.map(csvField).join(",")).join("\n") && !showGrid()) showRaw();
    });
  }

  document.addEventListener("DOMContentLoaded", () => {
    document.querySelectorAll(".facility-editor").forEach(mount);
  });
})();
