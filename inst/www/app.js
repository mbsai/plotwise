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

function pwCopy(id, btnEl) {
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
  var btn = btnEl || (typeof event !== "undefined" && event && event.target && event.target.closest ? event.target.closest("button") : null);
  if (btn) {
    if (!btn.dataset.pwOrig) btn.dataset.pwOrig = btn.innerHTML;
    btn.innerHTML = '<i class="fa fa-check" aria-hidden="true"></i> Copied';
    clearTimeout(btn._pwCopyTimer);
    btn._pwCopyTimer = setTimeout(function () {
      if (btn.dataset.pwOrig) btn.innerHTML = btn.dataset.pwOrig;
    }, 1500);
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

// Sliders inside collapsed progressive-disclosure sections need a resize event when opened
document.addEventListener("toggle", function (e) {
  if (e.target && e.target.open && e.target.classList && e.target.classList.contains("pw-more")) {
    setTimeout(function () { window.dispatchEvent(new Event("resize")); }, 30);
  }
}, true);

// Graph data drawer toggle: resize the plot canvas and re-render Handsontable when revealed
Shiny.addCustomMessageHandler("pw-drawer-toggled", function (m) {
  setTimeout(function () {
    window.dispatchEvent(new Event("resize"));
    if (m && m.open) {
      var w = window.HTMLWidgets && HTMLWidgets.find("#sel_grid");
      if (w && w.hot && typeof w.hot.render === "function") w.hot.render();
    }
  }, 160);
});

// Switching Graph view mode updates the active plot width cleanly
$(document).on("change", "input[name='g_view_mode']", function () {
  setTimeout(function () { window.dispatchEvent(new Event("resize")); }, 60);
});

// Graph gallery thumbnail picker: update hidden select + active tile styling
function pwPickGraph(val) {
  var sel = document.getElementById("g_graph_type");
  if (!sel) return;
  sel.value = val;
  $(sel).trigger("change");
  document.querySelectorAll(".pw-gal-tile").forEach(function (el) {
    el.classList.toggle("active", el.getAttribute("data-graph") === val);
  });
}

// Cmd/Ctrl+K opens the Quick Jump test/tool launcher anywhere
document.addEventListener("keydown", function (e) {
  if ((e.metaKey || e.ctrlKey) && !e.shiftKey && !e.altKey && (e.key === "k" || e.key === "K")) {
    if (document.querySelector(".pw-qj-modal")) return;
    e.preventDefault();
    if (window.Shiny && typeof Shiny.setInputValue === "function") {
      Shiny.setInputValue("open_quick_jump", Date.now(), { priority: "event" });
    }
  }
});

// Start page visual test icon gallery live filter
function pwFilterTests(q) {
  var term = (q || "").trim().toLowerCase();
  var groups = document.querySelectorAll(".pw-test-group");
  var totalShown = 0;
  groups.forEach(function (grp) {
    var shown = 0;
    grp.querySelectorAll(".pw-test-card").forEach(function (card) {
      var hay = (card.getAttribute("data-search") || "").toLowerCase();
      var ok = !term || hay.indexOf(term) !== -1;
      card.style.display = ok ? "" : "none";
      if (ok) shown++;
    });
    grp.style.display = shown ? "" : "none";
    totalShown += shown;
  });
  var empty = document.getElementById("pw-test-empty");
  if (empty) empty.style.display = totalShown ? "none" : "";
}

// Start page visual plot gallery live filter
function pwFilterPlots(q) {
  var term = (q || "").trim().toLowerCase();
  var groups = document.querySelectorAll(".pw-plot-group");
  var totalShown = 0;
  groups.forEach(function (grp) {
    var shown = 0;
    grp.querySelectorAll(".pw-plot-card").forEach(function (card) {
      var hay = (card.getAttribute("data-search") || "").toLowerCase();
      var ok = !term || hay.indexOf(term) !== -1;
      card.style.display = ok ? "" : "none";
      if (ok) shown++;
    });
    grp.style.display = shown ? "" : "none";
    totalShown += shown;
  });
  var empty = document.getElementById("pw-plot-empty");
  if (empty) empty.style.display = totalShown ? "none" : "";
}

// Clicking the top "1 Start" navbar tab always returns to the 4-card launcher
$(document).on("click", "a.nav-link[data-value='start']", function () {
  if (window.Shiny && typeof Shiny.setInputValue === "function") {
    Shiny.setInputValue("goto_start", Date.now(), { priority: "event" });
  }
});

// Keyboard accessibility for div[role='button'].pw-test-card and .pw-plot-card without nested buttons
$(document).on("keydown", ".pw-test-card[role='button']", function (e) {
  if (e.target && e.target.closest && e.target.closest(".pw-test-ex")) return;
  if (e.key === "Enter" || e.key === " ") {
    e.preventDefault();
    var id = this.getAttribute("data-test");
    if (id && window.Shiny && typeof Shiny.setInputValue === "function") {
      Shiny.setInputValue("start_pick_test", {id: id, example: false}, {priority: "event"});
    }
  }
});

$(document).on("keydown", ".pw-plot-card[role='button']", function (e) {
  if (e.target && e.target.closest && e.target.closest(".pw-plot-ex")) return;
  if (e.key === "Enter" || e.key === " ") {
    e.preventDefault();
    var key = this.getAttribute("data-plot");
    if (key && window.Shiny && typeof Shiny.setInputValue === "function") {
      Shiny.setInputValue("start_pick_plot", {key: key, example: false}, {priority: "event"});
    }
  }
});

// ---- Excel-style inline column header editing & column menu (#grid) ------------------
function pwMainHot() {
  var w = window.HTMLWidgets && HTMLWidgets.find("#grid");
  return w && w.hot ? w.hot : null;
}

function pwSelectionCol(hot, selection) {
  var range = Array.isArray(selection) ? selection[0] : selection;
  if (range && range.start && typeof range.start.col === "number") return range.start.col;
  if (hot && typeof hot.getSelected === "function") {
    var sel = hot.getSelected();
    if (Array.isArray(sel) && sel.length) {
      var c = Array.isArray(sel[0]) ? sel[0][1] : sel[1];
      if (typeof c === "number") return c;
    }
  }
  return 0;
}

function pwFindHeaderTh(hot, colIdx) {
  var selectors = ["#grid .ht_clone_top thead tr:last-child th", "#grid .ht_master thead tr:last-child th"];
  for (var s = 0; s < selectors.length; s++) {
    var ths = document.querySelectorAll(selectors[s]);
    for (var i = 0; i < ths.length; i++) {
      var th = ths[i];
      var rect = th.getBoundingClientRect();
      if (rect.width <= 0 || rect.height <= 0) continue;
      var coords = typeof hot.getCoords === "function" ? hot.getCoords(th) : null;
      if (coords && coords.col === colIdx) return th;
    }
  }
  return null;
}

window.pwEditColHeader = function (hot, colIdx) {
  hot = hot || pwMainHot();
  if (!hot || (hot.getSettings && hot.getSettings().readOnly)) return;
  if (typeof colIdx !== "number" || colIdx < 0 || colIdx >= hot.countCols()) return;

  try { if (typeof hot.scrollViewportTo === "function") hot.scrollViewportTo(0, colIdx); } catch (_) {}
  var th = pwFindHeaderTh(hot, colIdx);
  if (!th) return;

  document.querySelectorAll(".pw-col-editor").forEach(function (el) { el.remove(); });

  var rect = th.getBoundingClientRect();
  var orig = String(hot.getColHeader(colIdx) || "");
  var inp = document.createElement("input");
  inp.type = "text";
  inp.className = "pw-col-editor";
  inp.value = orig;
  inp.setAttribute("aria-label", "Rename column " + orig);
  inp.style.left = Math.max(4, rect.left) + "px";
  inp.style.top = Math.max(4, rect.top) + "px";
  inp.style.width = Math.max(96, rect.width) + "px";
  inp.style.height = Math.max(26, rect.height) + "px";
  document.body.appendChild(inp);
  inp.focus();
  inp.select();

  var done = false;
  function cleanup() {
    if (inp.parentNode) inp.parentNode.removeChild(inp);
  }
  function commit(nextCol) {
    if (done) return;
    done = true;
    var val = inp.value;
    var changed = val.trim() !== orig.trim();
    cleanup();
    if (changed && window.Shiny && typeof Shiny.setInputValue === "function") {
      var payload = { col: colIdx + 1, name: val, nonce: Date.now() };
      if (typeof nextCol === "number") payload.next_col = nextCol + 1;
      Shiny.setInputValue("grid_rename_col", payload, { priority: "event" });
    } else if (typeof nextCol === "number") {
      setTimeout(function () { window.pwEditColHeader(hot, nextCol); }, 0);
    }
  }

  inp.addEventListener("keydown", function (e) {
    if (e.key === "Enter") {
      e.preventDefault(); e.stopPropagation();
      commit();
    } else if (e.key === "Escape") {
      e.preventDefault(); e.stopPropagation();
      if (!done) { done = true; cleanup(); }
    } else if (e.key === "Tab") {
      e.preventDefault(); e.stopPropagation();
      var n = hot.countCols();
      var nxt = (colIdx + (e.shiftKey ? -1 : 1) + n) % n;
      commit(nxt);
    }
  });
  inp.addEventListener("blur", function () { commit(); });
};

window.pwGridRenameCol = function (hot, selection) {
  var colIdx = pwSelectionCol(hot, selection);
  setTimeout(function () { window.pwEditColHeader(hot, colIdx); }, 20);
};

window.pwGridColOp = function (hot, selection, op) {
  var colIdx = pwSelectionCol(hot, selection);
  if (typeof colIdx !== "number" || colIdx < 0) return;
  if (window.Shiny && typeof Shiny.setInputValue === "function") {
    Shiny.setInputValue("grid_col_op", { op: op, col: colIdx + 1, nonce: Date.now() }, { priority: "event" });
  }
};

document.addEventListener("dblclick", function (e) {
  var th = e.target && e.target.closest ? e.target.closest("#grid thead th") : null;
  if (!th) return;
  var hot = pwMainHot();
  if (!hot || (hot.getSettings && hot.getSettings().readOnly)) return;
  var coords = typeof hot.getCoords === "function" ? hot.getCoords(th) : null;
  var colIdx = coords && typeof coords.col === "number" ? coords.col : -1;
  if (colIdx < 0) return;
  e.preventDefault(); e.stopPropagation();
  window.pwEditColHeader(hot, colIdx);
}, true);

document.addEventListener("mouseover", function (e) {
  var th = e.target && e.target.closest ? e.target.closest("#grid thead th") : null;
  if (!th || th.title) return;
  var hot = pwMainHot();
  if (!hot || (hot.getSettings && hot.getSettings().readOnly)) return;
  var coords = typeof hot.getCoords === "function" ? hot.getCoords(th) : null;
  if (coords && typeof coords.col === "number" && coords.col >= 0) {
    th.title = "Double-click to rename column";
  }
});

if (window.Shiny && typeof Shiny.addCustomMessageHandler === "function") {
  Shiny.addCustomMessageHandler("pw-edit-col", function (m) {
    var colIdx = m && typeof m.col === "number" ? m.col : -1;
    if (colIdx < 0) return;
    var tries = 0;
    function attempt() {
      var hot = pwMainHot();
      if (hot && hot.countCols() > colIdx && pwFindHeaderTh(hot, colIdx)) {
        window.pwEditColHeader(hot, colIdx);
      } else if (tries++ < 20) {
        setTimeout(attempt, 80);
      }
    }
    setTimeout(attempt, 140);
  });
}
