// Client-side switching between the start page and the sections. The hidden tabset "main_tab" holds the pages.
(function () {
  "use strict";
  function mark(id) {
    document.body.classList.toggle("pp-at-home", id === "home");
    document.body.classList.toggle("pp-no-reset", id === "home" || id === "data");
    document.querySelectorAll(".pp-nav-link").forEach(function (link) {
      if (link.getAttribute("data-pp-go") === id) link.setAttribute("aria-current", "page");
      else link.removeAttribute("aria-current");
    });
    window.scrollTo(0, 0);
  }
  document.addEventListener("click", function (event) {
    var link = event.target.closest && event.target.closest("[data-pp-go]");
    if (!link) return;
    window.jQuery('#main_tab a[data-value="' + link.getAttribute("data-pp-go") + '"]').tab("show");
  });
  window.jQuery(document).on("shiny:inputchanged", function (event) {
    if (event.name === "main_tab") mark(event.value);
  });
  // Number boxes without their own step accept decimals such as 0.14653 without a browser warning.
  ["focusin", "mouseover"].forEach(function (type) {
    document.addEventListener(type, function (event) {
      var box = event.target;
      if (box.matches && box.matches('input[type="number"]:not([step])')) box.setAttribute("step", "any");
    });
  });
  // Move the focus into an opened window so that the Escape key closes it.
  window.jQuery(document).on("shown.bs.modal", ".modal", function () {
    if (!this.contains(document.activeElement)) this.focus();
  });
  // Reset: the first value of every box is kept when the page opens and put back on request.
  // File boxes and the choice of file stay as they are.
  var first = [];
  window.jQuery(document).one("shiny:connected", function () {
    window.jQuery(".pp-content .shiny-bound-input").each(function () {
      var binding = window.jQuery(this).data("shiny-input-binding");
      if (this.id === "main_tab" || !binding || !binding.setValue || /library_file$/.test(this.id) ||
          this.type === "file" || this.classList.contains("action-button")) return;
      first.push({ el: this, binding: binding, value: binding.getValue(this) });
    });
  });
  window.Shiny.addCustomMessageHandler("pp-reset", function (section) {
    var page = document.querySelector('.tab-pane[data-value="' + section + '"]');
    first.forEach(function (item) {
      if (!page || !page.contains(item.el)) return;
      var options = item.el.tagName === "SELECT" && !item.el.selectize ? Array.from(item.el.options, function (o) { return o.value; }) : null;
      if (options && options.indexOf(item.value) < 0) return;
      item.binding.setValue(item.el, item.value === null || item.value === undefined ? "" : item.value);
      window.jQuery(item.el).trigger("change");
    });
    page.querySelectorAll("details.pp-more[open], details.pp-q[open]").forEach(function (box) { box.open = false; });
    window.scrollTo(0, 0);
  });
  // The server opens or closes a "Check or edit" box.
  window.Shiny.addCustomMessageHandler("pp-open", function (message) {
    var box = document.getElementById(message.id);
    if (box) box.open = message.open;
  });
  window.jQuery(function () { mark("home"); });
})();
