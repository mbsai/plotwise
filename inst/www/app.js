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
