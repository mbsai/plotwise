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
  function legacyCopy() {
    var ta = document.createElement("textarea");
    ta.value = text; document.body.appendChild(ta); ta.select();
    var ok = false;
    try { ok = document.execCommand("copy"); } catch (e) {}
    document.body.removeChild(ta);
    if (!ok && window.Shiny) {
      // Last resort: show the text selected so the user can press Ctrl/Cmd+C
      var r = document.createRange(); r.selectNodeContents(el);
      var sel = window.getSelection(); sel.removeAllRanges(); sel.addRange(r);
    }
  }
  if (navigator.clipboard && window.isSecureContext) {
    navigator.clipboard.writeText(text).catch(legacyCopy);
  } else {
    legacyCopy();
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
  $("#pw-graph-drawer").trigger(m && m.open ? "shown" : "hidden");   // un-pause the data grid at once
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

// ---- Graph settings navigator (UX review, phase 1) ------------------------------------------
// Works on top of the bslib accordion #graph_acc: a rail shows one section at a time, a search
// box filters every control by its label, and "Essentials" shows the settings used most often.
var PW_ESSENTIALS = ["g_title", "g_x_title", "g_y_title", "g_y_min", "g_y_max", "g_palette", "g_base_size", "g_font_family",
                     "g_legend_pos", "g_show_points", "g_point_size", "g_error"];
// the options of the current graph type always show in Essentials (redesign 9 Dec 2026)
var PW_TYPE_SECTION = "Options for this graph";
var pwGsState = { section: "*essentials*" };
function pwGsHeading(text) { var h = document.getElementById("pw-gs-heading"); if (h) h.textContent = text; }

// Shiny pauses outputs it cannot see (colour pickers, group order...). Showing or hiding parts of
// the page by changing classes does not tell Shiny, so announce it, as Bootstrap's own panels do.
// (Shiny listens for "shown" from elements inside the page, so trigger it on the settings panel.)
function pwVis() { setTimeout(function () { var a = document.getElementById("graph_acc") || document.querySelector(".pw-gset");
  if (a) $(a).trigger("shown"); window.dispatchEvent(new Event("resize")); }, 20); }
function pwGsItems() { return Array.prototype.slice.call(document.querySelectorAll("#graph_acc > .accordion-item")); }
function pwGsTitle(item) { var b = item.querySelector(".accordion-button"); return b ? b.textContent.replace(/\s+/g, " ").trim() : ""; }
function pwGsUnits(root) {
  // one "unit" per control: Shiny input containers, plus buttons and download links
  return Array.prototype.slice.call(root.querySelectorAll(".shiny-input-container, .pw-colour, a.shiny-download-link, .accordion-body > .btn"))
    .filter(function (u) { return !u.parentElement.closest(".shiny-input-container"); });
}
function pwGsUnitText(u) {
  var l = u.querySelector("label, .control-label, summary"); var t = (l ? l.textContent : u.textContent) || "";
  var d = u.closest("details"); if (d && d.querySelector("summary")) t += " " + d.querySelector("summary").textContent;
  return t.replace(/\s+/g, " ").toLowerCase();
}
function pwGsReset() {
  var acc = document.getElementById("graph_acc"); if (!acc) return;
  acc.classList.remove("pw-gs-filter");
  acc.querySelectorAll(".pw-gs-off, .pw-gs-hit").forEach(function (e) { e.classList.remove("pw-gs-off", "pw-gs-hit"); });
  pwGsItems().forEach(function (it) { it.classList.remove("pw-gs-hidden"); });
  document.querySelectorAll(".pw-gs-essential-extra").forEach(function (e) { e.classList.remove("pw-gs-hidden"); });
  var em = document.getElementById("pw-gs-empty"); if (em) em.style.display = "none";
}
function pwGsOpen(item, open) {
  var c = item.querySelector(".accordion-collapse"), b = item.querySelector(".accordion-button");
  if (c) c.classList.toggle("show", open); if (b) { b.classList.toggle("collapsed", !open); b.setAttribute("aria-expanded", open ? "true" : "false"); }
  if (open) item.querySelectorAll("details").forEach(function (d) { d.open = true; });
}
function pwGsRail(key) {
  document.querySelectorAll(".pw-gs-tab").forEach(function (t) {
    var on = (key === "*essentials*" && t.getAttribute("data-key") === "Essentials") || t.getAttribute("data-section") === key;
    t.classList.toggle("active", on); t.setAttribute("aria-selected", on ? "true" : "false"); });
}
function pwGraphSection(section, focusId) {
  var acc = document.getElementById("graph_acc"); if (!acc) return;
  var q = document.getElementById("pw-gs-q"); if (q && !focusId) q.value = "";
  pwGsReset(); pwGsState.section = section; pwGsRail(section);
  pwGsHeading(section === "*essentials*" ? "Essentials" : section);
  if (section === "*essentials*") { pwGsFilter(function (u) { var i = u.querySelector("[id]") || u; return PW_ESSENTIALS.indexOf(u.id) >= 0 || PW_ESSENTIALS.indexOf(i.id) >= 0 || (u.querySelector("input,select,textarea") && PW_ESSENTIALS.indexOf(u.querySelector("input,select,textarea").id) >= 0); }, true); }
  else {
    var found = false;
    pwGsItems().forEach(function (it) { var on = pwGsTitle(it) === section; found = found || on; it.classList.toggle("pw-gs-hidden", !on); pwGsOpen(it, on); });
    document.querySelectorAll(".pw-gs-essential-extra").forEach(function (e) { e.classList.add("pw-gs-hidden"); });
    if (!found) pwGraphSection("*essentials*");
  }
  pwSetView(section === "Export" ? "print" : "interactive");   // Export shows the graph at its saved size
  pwVis();
  var sb = acc.closest(".sidebar-content") || acc.closest(".sidebar"); if (sb && !focusId) sb.scrollTop = 0;
  if (focusId) {
    var el = document.getElementById(focusId);
    var unit = el && (el.closest(".shiny-input-container") || el);
    if (unit) { unit.classList.add("pw-gs-flash"); unit.scrollIntoView({ block: "center", behavior: "smooth" });
      setTimeout(function () { unit.classList.remove("pw-gs-flash"); }, 1800);
      var inp = unit.querySelector("input, select, textarea"); if (inp && inp.type !== "checkbox") setTimeout(function () { inp.focus(); }, 350); }
  }
}
function pwGsFilter(match, essentials) {
  var acc = document.getElementById("graph_acc"); if (!acc) return 0;
  acc.classList.add("pw-gs-filter"); var total = 0;
  pwGsItems().forEach(function (it) {
    var units = pwGsUnits(it), n = 0, secHit = essentials ? pwGsTitle(it) === PW_TYPE_SECTION : match(null, pwGsTitle(it));
    var keep = [];
    units.forEach(function (u) { var ok = pwGsLive(u, it) && (secHit || match(u)); u.classList.toggle("pw-gs-hit", ok && !essentials && !secHit); if (ok) { n++; keep.push(u); } });
    if (!secHit) { var body = it.querySelector(".accordion-body"); if (body) pwGsPrune(body, keep); }   // hide everything that is not a match
    it.classList.toggle("pw-gs-hidden", n === 0); pwGsOpen(it, n > 0); total += n;
  });
  var em = document.getElementById("pw-gs-empty"); if (em) em.style.display = total ? "none" : "block";
  pwVis();
  return total;
}
// a control inside a conditional panel that is hidden for the current graph type does not count
function pwGsLive(u, root) {
  for (var e = u; e && e !== root; e = e.parentElement) if (e.hasAttribute && e.hasAttribute("data-display-if") && e.style.display === "none") return false;
  return true;
}
function pwGsPrune(node, keep) {
  Array.prototype.forEach.call(node.children, function (c) {
    if (keep.indexOf(c) >= 0) return;
    if (keep.some(function (k) { return c.contains(k); })) { pwGsPrune(c, keep); return; }
    if (c.tagName === "SUMMARY") return;
    c.classList.add("pw-gs-off");
  });
}
function pwGraphSearch(q) {
  q = (q || "").trim().toLowerCase();
  if (!q) { pwGraphSection(pwGsState.section === "*search*" ? "*essentials*" : pwGsState.section); return; }
  pwGsReset(); pwGsRail("*search*"); pwGsHeading("Settings matching \u201c" + q + "\u201d");
  document.querySelectorAll(".pw-gs-essential-extra").forEach(function (e) { e.classList.add("pw-gs-hidden"); });
  var words = q.split(/\s+/);
  pwGsFilter(function (u, title) { var t = u ? pwGsUnitText(u) : (title || "").toLowerCase(); return words.every(function (w) { return t.indexOf(w) >= 0; }); }, false);
}
// the server asks for a section (click on an axis, title or legend)
if (window.Shiny) Shiny.addCustomMessageHandler("pwGraphSection", function (m) {
  pwGraphSection(m.section, m.focus);
  var sb = document.querySelector(".pw-graph-layout"); if (sb && sb.classList.contains("sidebar-collapsed")) { var t = sb.querySelector(".collapse-toggle"); if (t) t.click(); }
});
// apply the current section whenever the Graph tab is shown or its controls are re-rendered
$(document).on("shown.bs.tab", "a[data-value='graph']", function () { setTimeout(function () { pwGraphSection(pwGsState.section === "*search*" ? "*essentials*" : pwGsState.section); }, 80); });
$(document).on("shiny:connected", function () { setTimeout(function () { pwGraphSection("*essentials*"); pwTypeName(); pwViewClass(); }, 400); });
$(document).on("shiny:value", function (e) { if (e.name === "graph_gallery") setTimeout(pwTypeName, 50); if (e.name === "order_ui" || e.name === "sig_pairs_ui") setTimeout(function () { var q = document.getElementById("pw-gs-q"); if (q && q.value) pwGraphSearch(q.value); }, 50); });

// ---- Graph type button above the graph -----------------------------------------------------------
function pwTypeName() {
  var sel = document.getElementById("g_graph_type"), out = document.getElementById("pw-type-name");
  if (!sel || !out || sel.selectedIndex < 0) return;
  var tile = document.querySelector(".pw-gal-tile[data-graph='" + sel.value + "'] .pw-gal-label");   // short name from the gallery
  var full = sel.options[sel.selectedIndex].text;
  out.textContent = tile ? tile.textContent : full.replace(/\s*\(.*$/, "");
  out.parentElement.title = "Graph type: " + full + " (click to change)";
}
$(document).on("change", "#g_graph_type", pwTypeName);
$(document).on("shiny:inputchanged", function (e) { if (e.name === "g_graph_type") setTimeout(pwTypeName, 30); });
$(document).on("click", ".pw-gal-tile", function () { setTimeout(function () { pwTypeName(); $("#pw-type-drawer").collapse("hide"); }, 60); });

// ---- Interactive vs Print preview -------------------------------------------------------------------
function pwViewClass() {
  var v = $("input[name='g_view_mode']:checked").val() || "interactive";
  var card = document.querySelector(".pw-canvas-card"); if (card) { card.classList.toggle("pw-view-print", v === "print"); card.classList.toggle("pw-view-interactive", v !== "print"); }
}
// the one-line hint above the interactive graph can be hidden for good (kept in this browser only)
function pwHideHint() { try { localStorage.setItem("pw-hint-iv", "1"); } catch (e) {} document.body.classList.add("pw-hint-hidden"); }
$(function () { try { if (localStorage.getItem("pw-hint-iv") === "1") document.body.classList.add("pw-hint-hidden"); } catch (e) {} });
function pwSetView(v) { var r = document.querySelector("input[name='g_view_mode'][value='" + v + "']"); if (r && !r.checked) { r.checked = true; $(r).trigger("change"); } }
$(document).on("change", "input[name='g_view_mode']", pwViewClass);

// ---- Module sub-sections listed in the sidebar (Drosophila) -------------------------------------------
function pwModNav(navId, value, btn) {
  if (window.Shiny) Shiny.setInputValue(navId + "_pick", value, { priority: "event" });
  var list = btn && btn.closest(".pw-mod-nav"); if (list) list.querySelectorAll(".pw-mod-nav-item").forEach(function (b) { b.classList.toggle("active", b === btn); });
}
$(document).on("shown.bs.tab", function (e) {
  var a = e.target, nav = a && a.closest(".nav"); if (!nav) return;
  var val = a.getAttribute("data-value"); if (!val) return;
  document.querySelectorAll(".pw-mod-nav-item[data-value='" + val + "']").forEach(function (b) {
    b.closest(".pw-mod-nav").querySelectorAll(".pw-mod-nav-item").forEach(function (x) { x.classList.toggle("active", x === b); }); });
});

// ---- click an axis, the title or the legend to open its settings (Interactive view) ---------------
// Uses the panel map Shiny keeps for the plot (coordmap); clicks inside the panel still go to the
// server for point inspection.
$(document).on("click", "#iplot img", function (e) {
  var card = document.querySelector(".pw-canvas-card");
  if (card && card.classList.contains("pw-picking")) { setTimeout(function () { card.classList.remove("pw-picking"); }, 150); return; }   // placing a callout
  var v = window.Shiny && Shiny.shinyapp.$values && Shiny.shinyapp.$values.iplot;
  var cm = v && v.coordmap; if (!cm || !cm.panels || !cm.panels.length || !cm.dims) return;
  var sc = cm.dims.width / this.clientWidth, x = e.offsetX * sc, y = e.offsetY * sc;
  var L = Infinity, R = -Infinity, T = Infinity, B = -Infinity;
  cm.panels.forEach(function (p) { L = Math.min(L, p.range.left); R = Math.max(R, p.range.right); T = Math.min(T, p.range.top); B = Math.max(B, p.range.bottom); });
  var region = y < T ? "title" : x < L ? "y" : y > B ? "x" : x > R ? "right" : null;
  if (!region) return;
  var flip = $("#g_flip").is(":checked"); if (flip && (region === "x" || region === "y")) region = region === "x" ? "y" : "x";
  var lp = $("#g_legend_pos").val() || "right";
  var t = { title: ["Axes & titles", "g_title"], y: ["Axes & titles", "g_y_title"], x: ["Axes & titles", "g_x_title"],
            right: lp === "right" ? ["Legend", "g_legend_pos"] : ["Axes & titles", "g_y_title"] }[region];
  pwGraphSection(t[0], t[1]);
});

// ---- Annotate: "Pick on graph" switches to the Interactive view and shows a hint while picking ----
function pwAnnPick(which) {
  pwSetView("interactive");
  if (window.Shiny) Shiny.setInputValue("g_ann_pick", which, { priority: "event" });
  var c = document.querySelector(".pw-canvas-card"); if (c) c.classList.add("pw-picking");
}
if (window.Shiny) Shiny.addCustomMessageHandler("pwAnnPicked", function (m) { var c = document.querySelector(".pw-canvas-card"); if (c) c.classList.remove("pw-picking"); });

// Learn: graph guide list (search + pick) ------------------------------------------------
function pwLgPick(key) {
  document.querySelectorAll('.pw-lg-item').forEach(function (b) { b.classList.toggle('active', b.getAttribute('data-key') === key); });
  if (window.Shiny) Shiny.setInputValue('lg_pick', key, {priority: 'event'});
}
function pwLgFilter(q) {
  q = (q || '').toLowerCase().trim();
  document.querySelectorAll('.pw-lg-group').forEach(function (g) {
    var any = false;
    g.querySelectorAll('.pw-lg-item').forEach(function (b) {
      var hit = !q || (b.getAttribute('data-kw') || '').indexOf(q) >= 0;
      b.style.display = hit ? '' : 'none'; if (hit) any = true;
    });
    g.style.display = any ? '' : 'none';
  });
}
Shiny.addCustomMessageHandler('pwLgActive', function (key) {
  setTimeout(function () {
    pwLgFilter(''); var s = document.getElementById('lg_search'); if (s) s.value = '';
    document.querySelectorAll('.pw-lg-item').forEach(function (b) { b.classList.toggle('active', b.getAttribute('data-key') === key); });
    var a = document.querySelector('.pw-lg-item.active'); if (a) a.scrollIntoView({block: 'nearest'});
  }, 150);
});

// ---- Module tables: column menu (rename / insert / remove / stack), handled in R by mod_grid_edit()
window.pwModColOp = function (hot, selection, op) {
  var colIdx = pwSelectionCol(hot, selection);
  var root = hot && hot.rootElement;
  var w = root && root.closest ? (root.closest(".html-widget") || root) : root;
  var id = w && w.id ? w.id : (root && root.id) || "";
  if (!id || !window.Shiny || typeof Shiny.setInputValue !== "function") return;
  Shiny.setInputValue("pw_modgrid_op", { grid: id, op: op, col: colIdx + 1, nonce: Date.now() }, { priority: "event" });
};

// window height for fitting the interactive graph (redesign 9 Dec 2026)
(function () {
  var t = null;
  function send() { if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("pw_vh", window.innerHeight); }
  $(document).on("shiny:connected", send);
  window.addEventListener("resize", function () { clearTimeout(t); t = setTimeout(send, 250); });
})();

// ---- Start page search (10 Dec 2026): type to list every matching test, graph, assay, lesson, decision
// and example dataset; arrows move, Enter opens, Escape clears. "/" focuses the box on the Start page.
(function () {
  var DATA = null, hits = [], cur = -1;
  var ORDER = ["Test", "Graph", "Assay", "Analysis", "Module", "Lesson", "Graph guide", "Decision", "Example data"];
  function data() {
    if (DATA) return DATA;
    var el = document.getElementById("pw-search-data");
    try { DATA = el ? JSON.parse(el.textContent) : []; } catch (e) { DATA = []; }
    DATA.forEach(function (d) { d._l = (d.l || "").toLowerCase(); d._h = [d.l, d.d, d.w, d.k].join(" ").toLowerCase(); });
    return DATA;
  }
  function esc(t) { return String(t).replace(/[&<>"]/g, function (c) { return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" }[c]; }); }
  function mark(t, words) {
    var s = esc(t);
    words.forEach(function (w) { if (w.length < 2) return; s = s.replace(new RegExp("(" + w.replace(/[.*+?^${}()|[\]\\]/g, "\\$&") + ")", "ig"), "<mark>$1</mark>"); });
    return s;
  }
  function search(q) {
    var words = q.toLowerCase().split(/\s+/).filter(Boolean); if (!words.length) return [];
    var res = [];
    data().forEach(function (d) {
      if (!words.every(function (w) { return d._h.indexOf(w) >= 0; })) return;
      var sc = 0;
      words.forEach(function (w) { if (d._l.indexOf(w) === 0) sc += 6; else if (d._l.indexOf(" " + w) >= 0) sc += 4; else if (d._l.indexOf(w) >= 0) sc += 3; else sc += 1; });
      res.push({ d: d, s: sc - ORDER.indexOf(d.k) * 0.01 });
    });
    res.sort(function (a, b) { return b.s - a.s; });
    return res.slice(0, 60).map(function (r) { return r.d; });
  }
  function render(q) {
    var box = document.getElementById("pw-search-results"), inp = document.getElementById("pw-search-q"); if (!box) return;
    hits = search(q); cur = hits.length ? 0 : -1;
    if (!q.trim()) { box.hidden = true; box.innerHTML = ""; inp.setAttribute("aria-expanded", "false"); return; }
    var words = q.toLowerCase().split(/\s+/).filter(Boolean);
    if (!hits.length) { box.innerHTML = '<div class="pw-search-none">Nothing matches “' + esc(q) + '”. Try another word, or browse the cards below.</div>'; box.hidden = false; return; }
    var groups = {}; hits.forEach(function (d, i) { (groups[d.k] = groups[d.k] || []).push(i); });
    var html = '<div class="pw-search-count">' + hits.length + (hits.length === 60 ? "+" : "") + (hits.length === 1 ? " result" : " results") + "</div>";
    ORDER.forEach(function (k) {
      if (!groups[k]) return;
      var GL = { "Test": "Tests", "Graph": "Graphs", "Assay": "Assays", "Analysis": "Analyses", "Module": "Modules", "Lesson": "Lessons",
                 "Graph guide": "Graph guides", "Decision": "Decisions", "Example data": "Example datasets" };
      html += '<div class="pw-search-group">' + esc(GL[k] || k) + "</div>";
      groups[k].forEach(function (i) { var d = hits[i];
        html += '<div class="pw-search-item" role="option" id="pw-sr-' + i + '" data-i="' + i + '">' +
          '<div class="pw-search-label">' + mark(d.l, words) + "</div>" +
          (d.d ? '<div class="pw-search-desc">' + mark(d.d.length > 140 ? d.d.slice(0, 137) + "…" : d.d, words) + "</div>" : "") + "</div>"; });
    });
    box.innerHTML = html; box.hidden = false; inp.setAttribute("aria-expanded", "true"); highlight();
  }
  function highlight() {
    document.querySelectorAll(".pw-search-item").forEach(function (el) { el.classList.toggle("active", +el.getAttribute("data-i") === cur); });
    var a = document.getElementById("pw-sr-" + cur); if (a) { a.scrollIntoView({ block: "nearest" }); document.getElementById("pw-search-q").setAttribute("aria-activedescendant", a.id); }
  }
  function open(i) {
    var d = hits[i]; if (!d || !window.Shiny) return;
    Shiny.setInputValue("pw_search_pick", d.a, { priority: "event" });
    var inp = document.getElementById("pw-search-q"); inp.value = ""; render("");
  }
  $(document).on("input", "#pw-search-q", function () { render(this.value); });
  $(document).on("keydown", "#pw-search-q", function (e) {
    if (e.key === "ArrowDown" && hits.length) { cur = Math.min(hits.length - 1, cur + 1); highlight(); e.preventDefault(); }
    else if (e.key === "ArrowUp" && hits.length) { cur = Math.max(0, cur - 1); highlight(); e.preventDefault(); }
    else if (e.key === "Enter" && cur >= 0) { open(cur); e.preventDefault(); }
    else if (e.key === "Escape") { this.value = ""; render(""); }
  });
  $(document).on("mousedown", ".pw-search-item", function (e) { e.preventDefault(); open(+this.getAttribute("data-i")); });
  $(document).on("blur", "#pw-search-q", function () { setTimeout(function () { var b = document.getElementById("pw-search-results"); if (b && document.activeElement !== document.getElementById("pw-search-q")) b.hidden = true; }, 150); });
  $(document).on("focus", "#pw-search-q", function () { if (this.value.trim()) render(this.value); });
  document.addEventListener("keydown", function (e) {
    if (e.key !== "/" || e.metaKey || e.ctrlKey) return;
    var t = e.target; if (t && (t.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(t.tagName))) return;
    var inp = document.getElementById("pw-search-q"); if (inp && inp.offsetParent) { inp.focus(); e.preventDefault(); }
  });
})();


// Accessibility fixes applied after Shiny renders: main landmark, a level-1 heading and names for
// controls that have no visible label.
(function () {
  var NAMES = { import: "Choose a data file (CSV or Excel)", "pw-search-q": "Search" };
  function fix() {
    var tc = document.querySelector(".navbar ~ .tab-content, .tab-content");
    if (tc && !tc.getAttribute("role")) tc.setAttribute("role", "main");
    var brand = document.querySelector(".navbar-brand .pw-brand, .pw-brand");
    if (brand && !brand.getAttribute("role")) { brand.setAttribute("role", "heading"); brand.setAttribute("aria-level", "1"); }
    document.querySelectorAll("input, select, textarea").forEach(function (el) {
      if (el.type === "hidden" || el.getAttribute("aria-label") || el.getAttribute("aria-labelledby")) return;
      if (el.labels && el.labels.length) return;
      if (el.id && document.querySelector('label[for="' + el.id.replace(/"/g, '\\"') + '"]')) return;
      var id = el.id.replace(/-selectized$/, "");
      var name = NAMES[id] || el.getAttribute("placeholder") || el.getAttribute("title");
      if (!name) { var f = el.closest(".shiny-input-container"); var l = f && f.querySelector("label"); name = l && l.textContent.trim(); }
      if (!name && /selectized$/.test(el.id)) name = "Search or choose an option";
      if (name) el.setAttribute("aria-label", name);
    });
  }
  var t = null;
  new MutationObserver(function () { clearTimeout(t); t = setTimeout(fix, 150); }).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener("DOMContentLoaded", fix);
})();
