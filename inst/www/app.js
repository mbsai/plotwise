// Native <input type="color"> as a Shiny input (avoids an extra R dependency)
(function () {
  var b = new Shiny.InputBinding();
  $.extend(b, {
    find: function (scope) { return $(scope).find("input.pw-color"); },
    getValue: function (el) { return el.value; },
    setValue: function (el, v) { el.value = v; },
    subscribe: function (el, cb) { $(el).on("input.pwc change.pwc", function () { cb(true); }); },
    unsubscribe: function (el) { $(el).off(".pwc"); },
    getRatePolicy: function () { return { policy: "debounce", delay: 250 }; }
  });
  Shiny.inputBindings.register(b, "plotwise.color");
})();

function pwCopy(id) {
  var el = document.getElementById(id);
  if (!el) return;
  var text = el.innerText || el.textContent;
  if (navigator.clipboard && window.isSecureContext) {
    navigator.clipboard.writeText(text);
  } else {
    var ta = document.createElement("textarea");
    ta.value = text; document.body.appendChild(ta); ta.select();
    try { document.execCommand("copy"); } catch (e) {}
    document.body.removeChild(ta);
  }
}

// Select a cell in a Handsontable widget once it has (re)rendered with the right column.
Shiny.addCustomMessageHandler("pw-select-cell", function (m) {
  var tries = 0;
  (function attempt() {
    var w = window.HTMLWidgets && HTMLWidgets.find("#" + m.id);
    var hot = w && w.hot;
    var ready = hot && hot.countRows() > m.row && hot.countCols() > m.col &&
                (m.header == null || hot.getColHeader(m.col) === m.header);
    if (ready) {
      hot.selectCell(m.row, m.col);
      hot.scrollViewportTo(m.row, m.col);
    } else if (tries++ < 40) {
      setTimeout(attempt, 100);
    }
  })();
});

// ---- Undo / redo shortcuts -------------------------------------------------------------
// Ctrl/Cmd+Z = undo, Ctrl/Cmd+Shift+Z or Ctrl+Y = redo.
// While the user is typing in a text box or a cell editor, the shortcut keeps its normal
// meaning (undo typing). Otherwise it undoes/redoes the last change to the data table.
function pwTypingInField() {
  var el = document.activeElement;
  if (!el) return false;
  // Handsontable's cell editor: a textarea that is visible only while a cell is being edited
  var holder = el.closest && el.closest(".handsontableInputHolder");
  if (holder) return holder.style.display !== "none" && holder.offsetParent !== null;
  if (el.closest && el.closest(".handsontable")) return false;   // grid focused, not editing
  if (el.isContentEditable) return true;
  if (el.tagName === "TEXTAREA") return true;
  if (el.tagName === "INPUT") {
    var t = (el.type || "text").toLowerCase();
    return ["text", "search", "email", "number", "url", "tel", "password"].indexOf(t) >= 0;
  }
  return false;
}

// Also called by the desktop app's Edit menu (macOS), where Cmd+Z goes to the menu first.
window.pwShortcut = function (action) {
  if (pwTypingInField()) { try { document.execCommand(action); } catch (e) {} return; }
  if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(action === "redo" ? "pw_redo" : "pw_undo", Date.now(), { priority: "event" });
};

document.addEventListener("keydown", function (e) {
  if (!(e.ctrlKey || e.metaKey) || e.altKey) return;
  var k = (e.key || "").toLowerCase();
  var action = (k === "z" && !e.shiftKey) ? "undo" : ((k === "z" && e.shiftKey) || (k === "y" && e.ctrlKey && !e.metaKey)) ? "redo" : null;
  if (!action || pwTypingInField()) return;
  e.preventDefault(); e.stopPropagation();
  window.pwShortcut(action);
}, true);

// Pages inside the "Modules" menu can be opened from buttons (e.g. "Open sample-size calculator").
// Bootstrap then shows the page but leaves the dropdown open; close it.
$(document).on("shown.bs.tab", ".navbar .dropdown-item", function () {
  setTimeout(function () {
    document.querySelectorAll(".navbar .dropdown-menu.show, .navbar .dropdown-toggle.show").forEach(function (e) {
      e.classList.remove("show"); if (e.setAttribute) e.setAttribute("aria-expanded", "false");
    });
  }, 50);
});

// Colour swatches: set a colour picker and tell Shiny
function pwSetColour(id, hex) {
  var el = document.getElementById(id);
  if (!el) return;
  el.value = hex.toLowerCase();
  $(el).trigger("change");
}
