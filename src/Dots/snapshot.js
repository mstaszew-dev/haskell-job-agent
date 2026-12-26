(function (prefix) {
  var SELECTOR =
    'a[href],button,input,select,textarea,summary,[role=button],[role=link],[role=checkbox],[role=radio],[role=combobox],[role=option],[role=tab],[role=menuitem],[role=switch],[contenteditable=""],[contenteditable=true]';
  var old = document.querySelectorAll("[data-dots-ref]");
  for (var i = 0; i < old.length; i++) old[i].removeAttribute("data-dots-ref");
  function visible(el) {
    var style = getComputedStyle(el);
    return el.getClientRects().length > 0 && style.visibility !== "hidden" && style.display !== "none";
  }
  function short(text, max) {
    return String(text == null ? "" : text).replace(/\s+/g, " ").trim().slice(0, max || 80);
  }
  function labelOf(el) {
    var parts = [];
    var aria = el.getAttribute("aria-label");
    if (aria) parts.push(aria);
    var labelledBy = el.getAttribute("aria-labelledby");
    if (labelledBy) {
      labelledBy.split(/\s+/).forEach(function (id) {
        var t = document.getElementById(id);
        parts.push(t ? t.textContent || "" : "");
      });
    }
    if (el.labels) {
      for (var k = 0; k < el.labels.length; k++) parts.push(el.labels[k].textContent || "");
    }
    var placeholder = el.getAttribute("placeholder");
    if (placeholder) parts.push("placeholder: " + placeholder);
    var tag = el.tagName.toLowerCase();
    if (tag !== "input" && tag !== "select" && tag !== "textarea") parts.push(el.innerText || "");
    if (parts.join("").trim() === "") {
      var fallback = el.getAttribute("name");
      if (fallback == null) fallback = el.getAttribute("title");
      if (fallback == null) fallback = el.getAttribute("value");
      parts.push(fallback || "");
    }
    return short(parts.filter(Boolean).join(" / "), 80);
  }
  var controls = [];
  var n = 0;
  var nForm = 0;
  var nLink = 0;
  function isForm(el, tag) {
    return !(tag === "a" || el.getAttribute("role") === "link");
  }
  var all = document.querySelectorAll(SELECTOR);
  for (var j = 0; j < all.length; j++) {
    var el = all[j];
    var tag = el.tagName.toLowerCase();
    var type = (el.getAttribute("type") || "").toLowerCase();
    if (type === "hidden") continue;
    var isFile = tag === "input" && type === "file";
    if (!isFile && !visible(el)) continue;
    if (isForm(el, tag) ? nForm >= 400 : nLink >= 1000) continue;
    if (isForm(el, tag)) nForm++;
    else nLink++;
    var ref = prefix + ++n;
    el.setAttribute("data-dots-ref", ref);
    var role = el.getAttribute("role");
    var kind = role ? tag + "[" + role + "]" : tag;
    if (tag === "input") kind = "input type=" + (type || "text");
    var bits = [];
    if (tag === "a") bits.push("-> " + short(el.href, 100));
    if (tag === "input" || tag === "textarea") {
      if (type === "checkbox" || type === "radio") bits.push(el.checked ? "checked" : "not checked");
      else if (!isFile && el.value) bits.push("value=" + JSON.stringify(short(el.value, 60)));
      if (isFile && el.files && el.files.length) bits.push("file=" + el.files[0].name);
    }
    if (tag === "select") {
      var sel = el.selectedOptions[0];
      bits.push("value=" + JSON.stringify(short(sel && sel.textContent, 40)));
    }
    if (el.getAttribute("aria-expanded")) bits.push("expanded=" + el.getAttribute("aria-expanded"));
    if (el.required || el.getAttribute("aria-required") === "true") bits.push("required");
    if (el.disabled) bits.push("disabled");
    if (tag === "select") {
      var opts = [];
      for (var o = 0; o < el.options.length && o < 400; o++) opts.push(short(el.options[o].textContent, 40));
      bits.push("options: " + opts.join(" | "));
    }
    controls.push({
      ref: ref,
      kind: kind,
      label: labelOf(el),
      details: bits.join(" "),
      isForm: !(tag === "a" || role === "link"),
    });
  }
  var body = document.body;
  var bodyText = body ? body.innerText || "" : "";
  var captcha =
    document.querySelector(
      'iframe[src*="recaptcha"],iframe[src*="hcaptcha"],iframe[src*="challenges.cloudflare.com"],.g-recaptcha,.h-captcha,.cf-turnstile,#challenge-form'
    ) !== null || /just a moment|verify you are human|אני לא רובוט/i.test(document.title + " " + bodyText.slice(0, 2000));
  var links = [];
  var seen = {};
  for (var q = 0; q < document.links.length && links.length < 1000; q++) {
    var h = document.links[q].href;
    if (/^https?:/i.test(h) && !seen[h]) {
      seen[h] = true;
      links.push(h);
    }
  }
  return { text: bodyText.replace(/\n{3,}/g, "\n\n").trim(), controls: controls, captcha: captcha, links: links };
})
