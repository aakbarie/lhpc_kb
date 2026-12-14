// APL Search: the few things the page does without a round trip.
(function () {
  function send(name, value) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(name, value, { priority: "event" });
  }

  $(document).on("input", "#q", function () {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("q_typed", this.value);
  });
  // Escape in the search box closes an open letter (below) but never wipes
  // the question, as a type="search" box otherwise does.
  $(document).on("keydown", "#q", function (e) {
    if (e.key === "Escape") e.preventDefault();
  });
  // Links that act as buttons (Answer settings, Status, Details) answer to
  // Space as well as Enter.
  $(document).on("keydown", "a.action-button", function (e) {
    if (e.key === " ") { e.preventDefault(); this.click(); }
  });

  // Enter in the box and the Search button both submit the form.
  $(document).on("submit", "form.search", function (e) {
    e.preventDefault();
    send("q_submit", { value: $("#q").val(), at: Date.now() });
  });
  $(document).on("click", "button.example", function () {
    var q = this.getAttribute("data-q");
    $("#q").val(q).trigger("focus");
    send("q_submit", { value: q, at: Date.now() });
  });

  // Letters open beside the results. A modified click (new tab, new window)
  // is left to the browser, since every link is also a real link to the letter.
  // So is any click on a phone: its own PDF viewer, full screen, reads far
  // better than a frame a third of the width of a laptop's. A phone is a
  // small TOUCH screen, not any narrow window: a desktop side pane or a
  // half-width window is narrow too, and there a new tab is a stray window
  // in another app (an embedding app sends it to the system browser, one
  // tab per letter). Below 992px the viewer stacks above the results.
  var opener = null;
  var phone = window.matchMedia("(max-width: 767.98px) and (pointer: coarse)");
  $(document).on("click", "a.apl-open", function (e) {
    if (e.metaKey || e.ctrlKey || e.shiftKey || e.altKey || e.button !== 0 || phone.matches) return;
    e.preventDefault();
    opener = this;
    send("open_letter", { id: this.getAttribute("data-id"), page: this.getAttribute("data-page"), at: Date.now() });
  });
  function closeViewer() {
    setExpanded(false);
    send("close_viewer", Date.now());
    // Back to the link that opened it, if it is still on the page.
    if (opener && document.body.contains(opener)) opener.focus();
  }
  // Full screen keeps the letter in the page: the card covers the window and
  // its frame is not reloaded. Escape steps back out before it closes.
  function setExpanded(on) {
    var card = $(".viewer-card");
    card.toggleClass("expanded", on);
    $("body").toggleClass("viewer-expanded", on && card.length > 0);
    card.find(".viewer-expand").attr("aria-pressed", on ? "true" : "false")
      .text(on ? "Exit full screen" : "Full screen");
  }
  $(document).on("click", ".viewer-expand", function (e) {
    e.preventDefault();
    setExpanded(!$(".viewer-card").hasClass("expanded"));
  });
  $(document).on("keydown", function (e) {
    if (e.key !== "Escape" || $(".modal.show").length) return;
    if ($(".viewer-card.expanded").length) setExpanded(false);
    else if ($("#main").hasClass("has-viewer")) closeViewer();
  });
  $(document).on("click", ".viewer-card .btn-close", function (e) { e.preventDefault(); closeViewer(); });

  // When a letter opens, take the reader to it: focus its header (keyboard
  // and screen-reader users land there), and below the two-column width,
  // where it sits above the results, scroll it into view.
  $(document).on("shiny:value", function (e) {
    if (e.name !== "viewer") return;
    setTimeout(function () {
      // A new letter (or none) replaced the card: the page scrolls again.
      if (!document.querySelector(".viewer-card.expanded")) document.body.classList.remove("viewer-expanded");
      // A letter from DHCS takes a few seconds; say so until the frame loads.
      var frame = document.querySelector(".viewer-card .viewer-frame");
      if (frame) frame.addEventListener("load", function () {
        var card = frame.closest(".viewer-card");
        if (card) card.classList.add("loaded");
      }, { once: true });
      var head = document.querySelector(".viewer-card .viewer-title");
      if (!head) return;
      var narrow = window.matchMedia("(max-width: 991.98px)").matches;
      head.focus({ preventScroll: !narrow });
      if (narrow) document.querySelector(".viewer-card").scrollIntoView({ block: "start" });
    }, 0);
  });

  var reviewFocus = false;
  // The reader's verdict on a search (R/reviews.R). A choice goes to the
  // server; Cancel and Change send an empty one, which shows the choices again.
  $(document).on("click", "button.review-choice", function () {
    send("review_pick", { verdict: this.getAttribute("data-verdict"), at: Date.now() });
  });
  $(document).on("click", "button.review-cancel, button.review-again", function () {
    send("review_pick", { verdict: "", at: Date.now() });
  });
  // Record (or Enter in a field) sends the fields with it, read here, rather
  // than leaving the server to read inputs Shiny sends after a short pause.
  function saveReview() {
    send("review_save", { letter: $("#review_letter").val() || "", page: $("#review_page").val() || "", at: Date.now() });
  }
  $(document).on("click", "button.review-save", function () { reviewFocus = true; saveReview(); });
  $(document).on("keydown", ".review-form input", function (e) {
    if (e.key === "Enter") { e.preventDefault(); reviewFocus = true; saveReview(); }
  });
  // Keep the keyboard where the reader is: in the form's first field when it
  // opens, on the confirmation once recorded, on the first choice after Cancel.
  $(document).on("click", ".review button", function () { reviewFocus = true; });
  $(document).on("shiny:value", function (e) {
    if (e.name !== "review" || !reviewFocus) return;
    reviewFocus = false;
    setTimeout(function () {
      var el = document.querySelector(".review-form input, .review-done, .review .review-choice");
      if (el) el.focus();
    }, 0);
  });

  // Dialogs: named by their title, and focus returns to what opened them.
  var modalOpener = null;
  $(document).on("show.bs.modal", function (e) {
    modalOpener = document.activeElement;
    var title = $(e.target).find(".modal-title").first();
    if (title.length) {
      if (!title.attr("id")) title.attr("id", "modal-title-" + Date.now());
      $(e.target).find(".modal-dialog").attr("aria-labelledby", title.attr("id"));
      $(e.target).attr("aria-labelledby", title.attr("id"));
    }
  });
  $(document).on("hidden.bs.modal", function () {
    if (modalOpener && document.body.contains(modalOpener)) modalOpener.focus();
    modalOpener = null;
  });

  $(document).on("shiny:connected", function () {
    Shiny.addCustomMessageHandler("set_query", function (q) { $("#q").val(q); });
    Shiny.addCustomMessageHandler("forget_key", function (msg) {
      // Clear the field and the input cache Shiny keeps under its type.
      $("#llm_key").val("");
      Shiny.setInputValue("llm_key:shiny.password", "");
    });
    Shiny.addCustomMessageHandler("viewer_open", function (on) {
      $("#main").toggleClass("has-viewer", !!on);
    });
  });
})();
