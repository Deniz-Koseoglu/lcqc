/*
 * help_perf.js — make the blue "?" help icons open instantly.
 *
 * shinyhelper's client JS (assets/shinyhelper.js) is pathological: its global observe_helpers() runs
 * $(".shinyhelper-icon").on("click", ...) with NO .off(), and re-runs on EVERY shiny:value (every output
 * render). So each help icon accumulates another click handler on every render (about 200 after a few minutes
 * of use). One click then fires ALL of them (each doing Shiny.setInputValue), which is the real delay — the modal
 * only needs to open once. (Server side is ~2ms; this is purely the client handler pile-up.)
 *
 * Fix: observe_helpers() is replaced by a function that does nothing (shinyhelper.js is loaded before this file,
 * and its own calls look the function up by name each time), so no handlers pile up, and a single delegated
 * BUBBLE-phase handler opens the modal for all current and future icons. As a safety net, a CAPTURE-phase listener
 * runs BEFORE any direct handlers an icon may still carry (capture -> target -> bubble) and strips them, so the
 * modal never opens twice.
 *
 * The data-modal-* attributes are read live from the icon at click time. lcqc-core.js keeps
 * data-modal-content/title/label in sync with the current i18n language, so this reads current values.
 */
(function () {
  if (typeof window.observe_helpers === "function") {
    window.observe_helpers = function () {};
  }

  function fireModal(iconEl) {
    var d = iconEl.dataset;
    Shiny.setInputValue("shinyhelper-modal_params", {
      size: d.modalSize, type: d.modalType, title: d.modalTitle, content: d.modalContent,
      label: d.modalLabel, easyClose: d.modalEasyclose, fade: d.modalFade, nonce: Math.random()
    }, { priority: "event" });
  }

  function init() {
    // (again here, should shinyhelper.js ever be loaded after this file)
    if (typeof window.observe_helpers === "function") window.observe_helpers = function () {};

    // Capture phase (3rd arg true): fires before an icon's direct handlers. Strip them so that only our own
    // delegated handler (below) opens the modal.
    document.addEventListener("click", function (e) {
      var icon = e.target && e.target.closest ? e.target.closest(".shinyhelper-icon") : null;
      if (icon) { try { $(icon).off("click"); } catch (err) {} }
    }, true);

    // Bubble phase: one delegated handler for all current + future icons (never stacks).
    $(document).off("click.lcqchelp").on("click.lcqchelp", ".shinyhelper-icon", function () {
      fireModal(this);
    });
  }

  if (typeof $ !== "undefined") { $(document).ready(init); }
  else { document.addEventListener("DOMContentLoaded", init); }
})();
