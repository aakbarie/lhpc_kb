// APL Search: the few things the page does without a round trip.
(function () {
  function send(name, value) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, { priority: "event" });
  }

  $(document).on("input", "#q", function () {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("q_typed", this.value);
  });
  $(document).on("keydown", "#q", function (e) {
    if (e.key === "Enter") { e.preventDefault(); send("q_submit", { value: this.value, at: Date.now() }); }
  });
  $(document).on("click", "button.example", function () {
    var q = this.getAttribute("data-q");
    $("#q").val(q).trigger("focus");
    send("q_submit", { value: q, at: Date.now() });
  });

  // Letters open beside the results. A modified click (new tab, new window)
  // is left to the browser, since every link is also a real link to the PDF.
  $(document).on("click", "a.apl-open", function (e) {
    if (e.metaKey || e.ctrlKey || e.shiftKey || e.altKey || e.button !== 0) return;
    e.preventDefault();
    send("open_letter", { id: this.getAttribute("data-id"), page: this.getAttribute("data-page"), at: Date.now() });
  });
  $(document).on("keydown", function (e) {
    if (e.key === "Escape" && $("#main").hasClass("has-viewer") && !$(".modal.show").length)
      send("close_viewer", Date.now());
  });

  $(document).on("shiny:connected", function () {
    Shiny.addCustomMessageHandler("set_query", function (q) { $("#q").val(q); });
    Shiny.addCustomMessageHandler("viewer_open", function (on) {
      $("#main").toggleClass("has-viewer", !!on);
    });
  });
})();
