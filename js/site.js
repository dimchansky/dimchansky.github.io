(function () {
  "use strict";

  var root = document.documentElement;
  var darkQuery = window.matchMedia("(prefers-color-scheme: dark)");

  // ---------------------------------------------------------------------------
  // Theme toggle: follows the system until the reader picks a theme.
  function currentTheme() {
    return root.dataset.theme || (darkQuery.matches ? "dark" : "light");
  }

  function syncToggle(button) {
    var dark = currentTheme() === "dark";
    button.setAttribute("aria-pressed", dark ? "true" : "false");
    button.setAttribute("aria-label", dark ? "Светлая тема" : "Тёмная тема");
  }

  var toggle = document.querySelector(".theme-toggle");
  if (toggle) {
    syncToggle(toggle);
    toggle.addEventListener("click", function () {
      var next = currentTheme() === "dark" ? "light" : "dark";
      root.dataset.theme = next;
      try { localStorage.setItem("theme", next); } catch (e) {}
      syncToggle(toggle);
      reloadComments();
    });
    darkQuery.addEventListener("change", function () {
      syncToggle(toggle);
      if (!root.dataset.theme) reloadComments();
    });
  }

  // Disqus picks its light/dark palette once, from the text color around it,
  // so it has to be reloaded after the theme changes.
  function reloadComments() {
    if (!window.DISQUS || !document.getElementById("disqus_thread")) return;
    var url = location.href.split("#")[0];
    window.DISQUS.reset({
      reload: true,
      config: function () {
        this.page.url = url;
      }
    });
  }

  // ---------------------------------------------------------------------------
  // Header: slides away while reading down, comes back on any scroll up.
  // --header-h feeds heading scroll margins; --header-offset moves the sticky
  // contents column below the header while the header is on screen.
  var header = document.querySelector(".site-header");
  if (header) {
    var headerHidden = false;
    var lastY = window.scrollY;

    var setHeaderSize = function () {
      root.style.setProperty("--header-h", header.offsetHeight + "px");
      root.style.setProperty("--header-offset", headerHidden ? "0px" : header.offsetHeight + "px");
    };

    var setHeaderHidden = function (hidden) {
      if (hidden === headerHidden) return;
      headerHidden = hidden;
      header.classList.toggle("is-hidden", hidden);
      setHeaderSize();
    };

    var onHeaderScroll = function () {
      var y = window.scrollY;
      header.classList.toggle("is-stuck", y > 0);
      if (y <= header.offsetHeight) {
        setHeaderHidden(false);
        lastY = y;
        return;
      }
      var dy = y - lastY;
      if (Math.abs(dy) < 8) return; // ignore jitter and tiny nudges
      if (!header.contains(document.activeElement)) setHeaderHidden(dy > 0);
      lastY = y;
    };

    var headerTicking = false;
    window.addEventListener("scroll", function () {
      if (headerTicking) return;
      headerTicking = true;
      requestAnimationFrame(function () { headerTicking = false; onHeaderScroll(); });
    }, { passive: true });
    window.addEventListener("resize", setHeaderSize);
    header.addEventListener("focusin", function () { setHeaderHidden(false); });
    setHeaderSize();
    onHeaderScroll();
  }

  // ---------------------------------------------------------------------------
  // Self-links on article headings, so a section can be shared directly.
  var LINK_ICON =
    '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M10 13a5 5 0 0 0 7.54.54l3-3a5 5 0 0 0-7.07-7.07l-1.72 1.71"/>' +
    '<path d="M14 11a5 5 0 0 0-7.54-.54l-3 3a5 5 0 0 0 7.07 7.07l1.71-1.71"/></svg>';

  document.querySelectorAll(".post__body h2[id], .post__body h3[id], .post__body h4[id]").forEach(function (h) {
    var a = document.createElement("a");
    a.className = "heading-anchor";
    a.href = "#" + h.id;
    a.setAttribute("aria-label", "Ссылка на раздел «" + h.textContent.trim() + "»");
    a.innerHTML = LINK_ICON;
    h.appendChild(a);
  });

  // ---------------------------------------------------------------------------
  // Copy button on code blocks.
  var COPY_ICON =
    '<svg viewBox="0 0 24 24" aria-hidden="true"><rect x="9" y="9" width="12" height="12" rx="2"/>' +
    '<path d="M5 15H4a2 2 0 0 1-2-2V4a2 2 0 0 1 2-2h9a2 2 0 0 1 2 2v1"/></svg>';
  var DONE_ICON = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M20 6 9 17l-5-5"/></svg>';

  function copyText(text) {
    if (navigator.clipboard && window.isSecureContext) return navigator.clipboard.writeText(text);
    // Fallback for plain-http previews.
    return new Promise(function (resolve, reject) {
      var ta = document.createElement("textarea");
      ta.value = text;
      ta.setAttribute("readonly", "");
      ta.style.cssText = "position:fixed;top:0;left:0;opacity:0";
      document.body.appendChild(ta);
      ta.select();
      var ok = document.execCommand("copy");
      ta.remove();
      ok ? resolve() : reject();
    });
  }

  document.querySelectorAll(".post__body pre").forEach(function (pre) {
    var code = pre.querySelector("code");
    if (!code) return;
    var box = pre.parentElement.classList.contains("sourceCode") ? pre.parentElement : null;
    if (!box) {
      box = document.createElement("div");
      box.className = "code-block";
      pre.parentNode.insertBefore(box, pre);
      box.appendChild(pre);
    }
    box.classList.add("has-copy");

    var btn = document.createElement("button");
    btn.type = "button";
    btn.className = "code-copy";
    btn.innerHTML = COPY_ICON + '<span class="code-copy__label">Копировать</span>';
    box.appendChild(btn);
    var label = btn.querySelector(".code-copy__label");
    var timer;

    btn.addEventListener("click", function () {
      // innerText skips the CSS-drawn line numbers.
      copyText(code.innerText.replace(/\n$/, "")).then(function () {
        btn.classList.add("is-done");
        btn.innerHTML = DONE_ICON;
        btn.appendChild(label);
        label.textContent = "Скопировано";
      }, function () {
        label.textContent = "Не удалось";
      }).then(function () {
        clearTimeout(timer);
        timer = setTimeout(function () {
          btn.classList.remove("is-done");
          btn.innerHTML = COPY_ICON;
          btn.appendChild(label);
          label.textContent = "Копировать";
        }, 2000);
      });
    });
  });

  // ---------------------------------------------------------------------------
  // Table of contents.
  var toc = document.getElementById("toc");
  if (!toc) return;

  var details = toc.querySelector("details");
  var list = details && details.querySelector("ul");
  if (!list) return;

  var wide = window.matchMedia("(min-width: 64rem)");
  var links = Array.prototype.slice.call(list.querySelectorAll("a[href^='#']"));
  var headings = links.map(function (a) {
    return document.getElementById(decodeURIComponent(a.getAttribute("href").slice(1)));
  });

  // Long contents only show the subsections of the current part.
  if (links.length > 14) toc.classList.add("toc--compact");

  function applyLayout() {
    details.open = wide.matches;
    toc.classList.toggle("toc--sidebar", wide.matches);
  }
  applyLayout();
  wide.addEventListener("change", applyLayout);

  // Mobile: a floating button that opens the contents as a sheet.
  var fab = document.createElement("button");
  fab.type = "button";
  fab.className = "toc-fab";
  fab.setAttribute("aria-haspopup", "dialog");
  fab.innerHTML =
    '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M8 6h13M8 12h13M8 18h13M3 6h.01M3 12h.01M3 18h.01"/></svg>' +
    '<span class="toc-fab__label">Содержание</span>';
  document.body.appendChild(fab);
  var fabLabel = fab.querySelector(".toc-fab__label");

  var sheet = document.createElement("dialog");
  sheet.className = "toc-sheet";
  sheet.setAttribute("aria-labelledby", "toc-sheet-title");
  sheet.innerHTML =
    '<div class="toc-sheet__head"><strong id="toc-sheet-title">Содержание</strong>' +
    '<button type="button" class="toc-sheet__close" aria-label="Закрыть">' +
    '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M18 6 6 18M6 6l12 12"/></svg></button></div>';
  var sheetList = list.cloneNode(true);
  sheetList.querySelectorAll("[id]").forEach(function (el) { el.removeAttribute("id"); });
  sheet.appendChild(sheetList);
  document.body.appendChild(sheet);
  var sheetLinks = Array.prototype.slice.call(sheetList.querySelectorAll("a[href^='#']"));

  fab.addEventListener("click", function () {
    sheet.showModal();
    var active = sheetList.querySelector("[aria-current]");
    if (active) active.scrollIntoView({ block: "center" });
  });
  sheet.querySelector(".toc-sheet__close").addEventListener("click", function () { sheet.close(); });
  sheet.addEventListener("click", function (e) {
    if (e.target === sheet || e.target.closest("a")) sheet.close();
  });

  // The button only appears once the inline contents have scrolled away.
  var tocVisible = true;
  if ("IntersectionObserver" in window) {
    new IntersectionObserver(function (entries) {
      tocVisible = entries[0].isIntersecting || entries[0].boundingClientRect.top > 0;
      updateFab();
    }).observe(toc);
  }
  function updateFab() {
    fab.classList.toggle("is-visible", !wide.matches && !tocVisible);
  }
  wide.addEventListener("change", updateFab);

  // Scrollspy: highlight the section being read.
  var activeIndex = -2;

  function mark(linkList, index) {
    linkList.forEach(function (a, i) {
      var li = a.parentElement;
      if (i === index) a.setAttribute("aria-current", "true");
      else a.removeAttribute("aria-current");
      li.classList.remove("is-open");
    });
    if (index < 0) return;
    var li = linkList[index].parentElement;
    while (li && li.tagName === "LI") {
      li.classList.add("is-open");
      li = li.parentElement.parentElement;
    }
  }

  function keepVisible(a) {
    var box = toc;
    if (box.scrollHeight <= box.clientHeight) return;
    var top = a.offsetTop - box.offsetTop;
    if (top < box.scrollTop + 48 || top > box.scrollTop + box.clientHeight - 48) {
      box.scrollTop = top - box.clientHeight / 3;
    }
  }

  function onScroll() {
    var line = window.innerHeight * 0.25;
    var index = -1;
    for (var i = 0; i < headings.length; i++) {
      if (headings[i] && headings[i].getBoundingClientRect().top <= line) index = i;
      else if (headings[i]) break;
    }
    if (index === activeIndex) return;
    activeIndex = index;
    mark(links, index);
    mark(sheetLinks, index);
    fabLabel.textContent = index >= 0 ? links[index].textContent : "Содержание";
    if (index >= 0 && wide.matches) keepVisible(links[index]);
  }

  var ticking = false;
  window.addEventListener("scroll", function () {
    if (ticking) return;
    ticking = true;
    requestAnimationFrame(function () { ticking = false; onScroll(); });
  }, { passive: true });
  onScroll();
})();
