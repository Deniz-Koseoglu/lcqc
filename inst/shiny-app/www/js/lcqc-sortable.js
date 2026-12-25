// www/js/lcqc-sortable.js
//
// Drag to reorder for the certificate template editor (design/phase3_certificates_spec.md 5.3, 6.4), with plain
// HTML5 drag and drop and no library.
//   .lcqc-sortable            a list whose children with data-id can be dragged into another order. On a drop, or on
//                             Alt+ArrowUp / Alt+ArrowDown on a focused item (the keyboard way), the list reports:
//                             data-input="<id>"   Shiny.setInputValue(<id>, [data-id, ...]) (the new order);
//                             data-change="1"     a 'change' event on the enclosing checkbox group (its value is the
//                                                 checked boxes in the order shown, so the order is the value).
//   data-add-input="<id>"     on a list: a palette item (.lcqc-tpl-palette-item, data-type) dropped on the list sends
//                             Shiny.setInputValue(<id>, {type, at}) with 'at' the position of the drop (1 = first).
//   .lcqc-tpl-editor          Ctrl+Z / Ctrl+Y (or Ctrl+Shift+Z) click the elements with data-key="undo" / "redo".
//   message 'lcqc-tpl-dirty'  {dirty: true/false}: leaving the page with unsaved changes asks first.
(function () {
  "use strict";
  var dragged = null;      // the item being moved inside a list
  var paletteType = null;  // the block type dragged from the palette

  function items(list) {
    var out = [];
    for (var i = 0; i < list.children.length; i++) {
      if (list.children[i].getAttribute("data-id") !== null) out.push(list.children[i]);
    }
    return out;
  }

  function report(list) {
    var inp = list.getAttribute("data-input");
    if (inp && window.Shiny && Shiny.setInputValue) {
      var ids = items(list).map(function (el) { return el.getAttribute("data-id"); });
      Shiny.setInputValue(inp, ids, { priority: "event" });
    }
    if (list.getAttribute("data-change") === "1" && window.jQuery) {
      var grp = jQuery(list).closest(".shiny-input-checkboxgroup");
      if (grp.length) grp.trigger("change");
    }
  }

  // The item of a list under the pointer, and whether the drop goes after it.
  function target(list, ev) {
    var its = items(list);
    for (var i = 0; i < its.length; i++) {
      var r = its[i].getBoundingClientRect();
      if (ev.clientY < r.top + r.height / 2) return { el: its[i], index: i };
    }
    return { el: null, index: its.length };
  }

  function listOf(el) {
    while (el && el !== document) {
      if (el.classList && el.classList.contains("lcqc-sortable")) return el;
      el = el.parentNode;
    }
    return null;
  }

  document.addEventListener("dragstart", function (ev) {
    var t = ev.target;
    if (!t || !t.getAttribute) return;
    if (t.classList && t.classList.contains("lcqc-tpl-palette-item")) {
      paletteType = t.getAttribute("data-type");
      dragged = null;
      try { ev.dataTransfer.setData("text/plain", paletteType); ev.dataTransfer.effectAllowed = "copy"; } catch (e) {}
      return;
    }
    if (t.getAttribute("data-id") !== null && listOf(t.parentNode) === t.parentNode) {
      dragged = t;
      paletteType = null;
      t.classList.add("lcqc-dragging");
      try { ev.dataTransfer.setData("text/plain", t.getAttribute("data-id")); ev.dataTransfer.effectAllowed = "move"; } catch (e) {}
    }
  });

  document.addEventListener("dragover", function (ev) {
    var list = listOf(ev.target);
    if (!list) return;
    if (dragged && dragged.parentNode === list) {
      ev.preventDefault();
      var tg = target(list, ev);
      if (tg.el !== dragged && tg.el !== dragged.nextSibling) list.insertBefore(dragged, tg.el);
    } else if (paletteType && list.getAttribute("data-add-input")) {
      ev.preventDefault();
      list.classList.add("lcqc-drop-here");
    }
  });

  document.addEventListener("dragleave", function (ev) {
    var list = listOf(ev.target);
    if (list) list.classList.remove("lcqc-drop-here");
  });

  document.addEventListener("drop", function (ev) {
    var list = listOf(ev.target);
    if (!list) return;
    if (dragged && dragged.parentNode === list) {
      ev.preventDefault();
      report(list);
    } else if (paletteType && list.getAttribute("data-add-input")) {
      ev.preventDefault();
      list.classList.remove("lcqc-drop-here");
      var at = target(list, ev).index + 1;
      if (window.Shiny && Shiny.setInputValue) {
        Shiny.setInputValue(list.getAttribute("data-add-input"), { type: paletteType, at: at }, { priority: "event" });
      }
    }
  });

  document.addEventListener("dragend", function () {
    if (dragged) dragged.classList.remove("lcqc-dragging");
    dragged = null;
    paletteType = null;
  });

  // The keyboard way: Alt+ArrowUp / Alt+ArrowDown move the focused item; Ctrl+Z / Ctrl+Y undo and redo.
  document.addEventListener("keydown", function (ev) {
    var t = ev.target;
    if (ev.altKey && (ev.key === "ArrowUp" || ev.key === "ArrowDown")) {
      var it = t;
      while (it && it !== document && !(it.getAttribute && it.getAttribute("data-id") !== null && listOf(it.parentNode) === it.parentNode)) {
        it = it.parentNode;
      }
      if (!it || it === document) return;
      var list = it.parentNode;
      var its = items(list);
      var i = its.indexOf(it);
      if (ev.key === "ArrowUp" && i > 0) list.insertBefore(it, its[i - 1]);
      else if (ev.key === "ArrowDown" && i >= 0 && i < its.length - 1) list.insertBefore(its[i + 1], it);
      else return;
      ev.preventDefault();
      if (it.focus) it.focus();
      report(list);
      return;
    }
    if ((ev.ctrlKey || ev.metaKey) && (ev.key === "z" || ev.key === "Z" || ev.key === "y" || ev.key === "Y")) {
      var tag = (t && t.tagName) ? t.tagName.toLowerCase() : "";
      if (tag === "input" || tag === "textarea" || tag === "select") return;
      var ed = t && t.closest ? t.closest(".lcqc-tpl-editor") : null;
      if (!ed) ed = document.querySelector(".lcqc-tpl-editor");
      if (!ed) return;
      var redo = ev.key === "y" || ev.key === "Y" || ev.shiftKey;
      var btn = ed.querySelector('[data-key="' + (redo ? "redo" : "undo") + '"]');
      if (btn && !btn.disabled) { ev.preventDefault(); btn.click(); }
    }
  });

  var dirty = false;
  window.addEventListener("beforeunload", function (ev) {
    if (!dirty) return undefined;
    ev.preventDefault();
    ev.returnValue = "";
    return "";
  });
  function register() {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler("lcqc-tpl-dirty", function (msg) { dirty = !!(msg && msg.dirty); });
      return true;
    }
    return false;
  }
  if (!register()) document.addEventListener("DOMContentLoaded", register);
})();
