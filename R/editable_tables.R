# Double-click tables: an edited cell is updated in place. Redrawing the whole table after an edit
# would close the cell the user has already opened next and lose what is being typed there.

# Goes in the callback of DT::datatable(); id is the namespaced output id.
pp_edit_callback <- function(id) {
  DT::JS(sprintf("
    window.ppEditTables = window.ppEditTables || {};
    window.ppEditTables['%s'] = table;
    // Keep the column widths while editing, so the next cell does not move away from the pointer.
    table.on('dblclick.pp', 'tbody td', function() {
      var body = jQuery(this).closest('table'), heads = body.find('thead th');
      if (body.css('table-layout') === 'fixed') return;
      var widths = heads.map(function() { return this.getBoundingClientRect().width; }).get();
      heads.each(function(i) { jQuery(this).css({ width: widths[i], boxSizing: 'border-box' }); });
      body.css({ tableLayout: 'fixed', overflowWrap: 'anywhere' });
    });
    // Enter finishes the edit, as a click outside the cell does.
    table.on('keydown.pp', 'tbody td input', function(event) {
      if (event.key === 'Enter') { event.preventDefault(); jQuery(this).trigger('blur'); }
    });
    if (!window.ppEditHandler) {
      window.ppEditHandler = function(message) {
        var target = window.ppEditTables[message.id];
        if (!target) return;
        var cell = target.cell(message.row, message.col);
        // Skip an answer that a later edit of the same cell has already replaced.
        if (!cell.any() || String(cell.data()) !== message.typed) return;
        var editor = jQuery(cell.node()).children('input');
        if (editor.length) {
          editor.one('blur', function() { setTimeout(function() { window.ppEditHandler(message); }, 0); });
          return;
        }
        cell.data(message.value);
      };
      Shiny.addCustomMessageHandler('pp-edit-cell', window.ppEditHandler);
      // A table redrawn while it is hidden, as by Reset, keeps the new rows aside. Show them once it is visible.
      jQuery(document).on('shiny:inputchanged', function(event) {
        var match = /^\\.clientdata_output_(.+)_hidden$/.exec(event.name);
        if (!match || event.value || !window.ppEditTables[match[1]]) return;
        var el = document.getElementById(match[1]), instance = el && HTMLWidgets.getInstance(el);
        if (!instance || !instance.data || !el.offsetWidth) return;
        HTMLWidgets.widgets.forEach(function(widget) {
          if (widget.name === 'datatables') widget.renderValue(el, instance.data, instance);
        });
      });
    }", id))
}

# Shows the stored value in the edited cell: the accepted entry, or the previous value after a rejected one.
pp_show_cell <- function(session, output_id, edit, value) {
  if (is.character(value) && !is.na(value)) value <- htmltools::htmlEscape(value)
  session$sendCustomMessage("pp-edit-cell", list(id = session$ns(output_id), row = edit$row - 1L, col = edit$col,
                                                 typed = as.character(edit$value), value = value))
}
