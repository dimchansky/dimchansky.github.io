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
      document.dispatchEvent(new CustomEvent("themechange"));
    });
    darkQuery.addEventListener("change", function () {
      syncToggle(toggle);
      if (!root.dataset.theme) {
        reloadComments();
        document.dispatchEvent(new CustomEvent("themechange"));
      }
    });
  }

  // ---------------------------------------------------------------------------
  // Comments: giscus (GitHub Discussions). The widget is an iframe from
  // giscus.app; it loads lazily, one discussion per page path, and follows
  // the site theme.
  function giscusTheme() {
    return currentTheme() === "dark" ? "transparent_dark" : "light";
  }

  var giscusBox = document.querySelector(".comments .giscus");
  if (giscusBox) {
    var cfg = giscusBox.dataset;
    var giscus = document.createElement("script");
    giscus.src = "https://giscus.app/client.js";
    giscus.async = true;
    giscus.crossOrigin = "anonymous";
    [
      ["repo", cfg.repo],
      ["repo-id", cfg.repoId],
      ["category", cfg.category],
      ["category-id", cfg.categoryId],
      ["mapping", "pathname"],
      ["strict", "1"],
      ["reactions-enabled", "1"],
      ["emit-metadata", "0"],
      ["input-position", "top"],
      ["theme", giscusTheme()],
      ["lang", "ru"],
      ["loading", "lazy"]
    ].forEach(function (kv) { giscus.setAttribute("data-" + kv[0], kv[1]); });
    document.body.appendChild(giscus);
  }

  // The giscus iframe takes a new theme by message, no reload needed. It
  // loads lazily, though, and a message sent before it has loaded is lost:
  // until it speaks first, the theme goes into its address instead, and
  // once it does, it gets the current theme again in case it changed.
  var giscusReady = false;
  function reloadComments() {
    var frame = document.querySelector("iframe.giscus-frame");
    if (!frame) return;
    if (!giscusReady) {
      var url = new URL(frame.src);
      if (url.searchParams.get("theme") !== giscusTheme()) {
        url.searchParams.set("theme", giscusTheme());
        frame.src = url.toString();
      }
      return;
    }
    frame.contentWindow.postMessage(
      { giscus: { setConfig: { theme: giscusTheme() } } },
      "https://giscus.app"
    );
  }
  window.addEventListener("message", function (e) {
    if (e.origin !== "https://giscus.app" || !e.data || !e.data.giscus || giscusReady) return;
    giscusReady = true;
    reloadComments();
  });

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
  // Projects page: ?tech=go keeps only the cards with that technology.
  // Chips on the page switch the filter in place; elsewhere they are plain
  // links to /projects/?tech=...
  var projectGrid = document.querySelector(".projects");
  if (projectGrid) {
    var filterNote = projectGrid.querySelector(".projects__filter");
    var applyTech = function (tech) {
      projectGrid.querySelectorAll(".card").forEach(function (card) {
        var techs = (card.dataset.tech || "").split(" ");
        card.hidden = !!tech && techs.indexOf(tech) < 0;
      });
      projectGrid.querySelectorAll(".project-group").forEach(function (group) {
        group.hidden = !group.querySelector(".card:not([hidden])");
      });
      projectGrid.querySelectorAll("a.chip").forEach(function (chip) {
        chip.classList.toggle("is-active", chip.dataset.tech === tech);
      });
      filterNote.hidden = !tech;
      if (tech) filterNote.querySelector(".chip").textContent = tech;
    };
    var techFromUrl = function () {
      return (new URLSearchParams(location.search).get("tech") || "").toLowerCase();
    };
    applyTech(techFromUrl());

    projectGrid.addEventListener("click", function (e) {
      var link = e.target.closest("a.chip, a.projects__reset");
      if (!link || e.metaKey || e.ctrlKey || e.shiftKey) return;
      e.preventDefault();
      var tech = link.classList.contains("chip") && !link.classList.contains("is-active") ? link.dataset.tech : "";
      history.pushState(null, "", tech ? "?tech=" + encodeURIComponent(tech) : location.pathname);
      applyTech(tech);
      if (tech) filterNote.scrollIntoView({ block: "nearest" });
    });
    window.addEventListener("popstate", function () { applyTech(techFromUrl()); });
  }

  // ---------------------------------------------------------------------------
  // The atlas sheet: number the rows between the ticks on the left edge, as
  // many as the page is tall (letters A-H run along the top). Wide screens only.
  var atlasMain = document.querySelector(".site-main");
  if (atlasMain && window.ResizeObserver) {
    var atlasRows = document.createElement("div");
    atlasRows.className = "atlas-rows";
    atlasRows.setAttribute("aria-hidden", "true");
    atlasMain.appendChild(atlasRows);
    var numberAtlasRows = function () {
      var v = getComputedStyle(atlasMain).getPropertyValue("--atlas-row").trim();
      var band = parseFloat(v) * (/rem$/.test(v) ? parseFloat(getComputedStyle(document.documentElement).fontSize) : 1) || 0;
      if (!band || atlasRows.offsetParent === null) { atlasRows.textContent = ""; return; }
      // A last band shorter than half a row gets no number.
      var n = Math.floor(atlasMain.offsetHeight / band + 0.5);
      if (atlasRows.childElementCount === n) return;
      atlasRows.textContent = "";
      for (var i = 1; i <= n; i++) {
        var r = document.createElement("span");
        r.textContent = i;
        atlasRows.appendChild(r);
      }
    };
    new ResizeObserver(numberAtlasRows).observe(atlasMain);
  }

  // ---------------------------------------------------------------------------
  // Mark the current section in the header.
  var path = location.pathname;
  document.querySelectorAll(".site-nav a").forEach(function (a) {
    // href is relativized at build time; pathname is always absolute.
    var section = /\/posts\.html$/.test(a.pathname) ? /^\/posts\b/
      : /^\/tags\//.test(a.pathname) ? /^\/tags\// : /^\/projects\//;
    if (section.test(path)) a.setAttribute("aria-current", "page");
  });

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
  // Diagrams (Mermaid and Graphviz): size them, and open them full screen.
  var wideQuery = window.matchMedia("(min-width: 64rem)");

  function svgSize(svg) {
    var vb = svg.viewBox && svg.viewBox.baseVal;
    // Graphviz measures in points: 1pt = 4/3 CSS px.
    var k = /pt$/.test(svg.getAttribute("width") || "") ? 4 / 3 : 1;
    if (vb && vb.width) return { w: vb.width * k, h: vb.height * k };
    var r = svg.getBoundingClientRect();
    return { w: r.width, h: r.height };
  }

  // A diagram wider than the text column may take the free space to its
  // right on large screens. Whatever still does not fit shrinks, but never
  // below 60% (70% on phones) so labels stay readable; the rest scrolls.
  function fitDiagram(fig) {
    var svg = fig.querySelector("svg");
    if (!svg) return;
    // The frame (diagram + its expand button) is what grows past the column.
    var box = fig.parentElement.classList.contains("diagram-frame") ? fig.parentElement : fig;
    box.style.width = "";
    box.style.maxWidth = "";
    // Diagrams drawn with useMaxWidth already fit the column on their own.
    if (svg.getAttribute("width") === "100%") return;
    var natural = svgSize(svg).w;
    if (!natural) return;
    var column = box.clientWidth;
    var room = column;
    if (natural > column && wideQuery.matches) {
      var left = box.getBoundingClientRect().left;
      room = Math.max(column, document.documentElement.clientWidth - left - 24);
      box.style.width = Math.round(Math.min(natural, room)) + "px";
      box.style.maxWidth = "none";
    }
    // Large screens may go a bit smaller: the full-screen view is one click away.
    var floor = wideQuery.matches ? 0.6 : 0.7;
    var scale = Math.min(1, Math.max(room / natural, floor));
    svg.style.width = Math.round(natural * scale) + "px";
    svg.style.maxWidth = "none";
  }

  var ICONS = {
    expand: '<path d="M15 3h6v6M9 21H3v-6M21 3l-7 7M3 21l7-7"/>',
    plus: '<circle cx="11" cy="11" r="7"/><path d="M11 8v6M8 11h6M21 21l-4.35-4.35"/>',
    minus: '<circle cx="11" cy="11" r="7"/><path d="M8 11h6M21 21l-4.35-4.35"/>',
    fit: '<path d="M8 3H5a2 2 0 0 0-2 2v3M21 8V5a2 2 0 0 0-2-2h-3M3 16v3a2 2 0 0 0 2 2h3M16 21h3a2 2 0 0 0 2-2v-3"/>',
    close: '<path d="M18 6 6 18M6 6l12 12"/>',
    original: '<path d="M14 3h7v7M21 3l-9 9M19 14v5a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V7a2 2 0 0 1 2-2h5"/>'
  };
  function icon(name) {
    return '<svg viewBox="0 0 24 24" aria-hidden="true">' + ICONS[name] + "</svg>";
  }

  // Full-screen viewer: wheel or pinch to zoom, drag to pan.
  var viewer = null;

  function buildViewer() {
    var dialog = document.createElement("dialog");
    dialog.className = "diagram-viewer";
    dialog.setAttribute("aria-label", "Диаграмма");
    dialog.innerHTML =
      '<div class="diagram-viewer__bar">' +
      '<button type="button" data-act="out" aria-label="Уменьшить" title="Уменьшить (−)">' + icon("minus") + "</button>" +
      '<span class="diagram-viewer__zoom" aria-live="polite">100%</span>' +
      '<button type="button" data-act="in" aria-label="Увеличить" title="Увеличить (+)">' + icon("plus") + "</button>" +
      '<button type="button" data-act="fit" aria-label="По размеру экрана" title="По размеру экрана (0)">' + icon("fit") + "</button>" +
      '<a class="diagram-viewer__original" target="_blank" rel="noopener" aria-label="Открыть оригинал в новой вкладке" title="Открыть оригинал">' + icon("original") + "</a>" +
      '<button type="button" data-act="close" aria-label="Закрыть" title="Закрыть (Esc)">' + icon("close") + "</button>" +
      "</div>" +
      '<div class="diagram-viewer__canvas"><div class="diagram-viewer__stage"></div></div>';
    document.body.appendChild(dialog);

    var canvas = dialog.querySelector(".diagram-viewer__canvas");
    var stage = dialog.querySelector(".diagram-viewer__stage");
    var zoomLabel = dialog.querySelector(".diagram-viewer__zoom");
    var originalLink = dialog.querySelector(".diagram-viewer__original");
    var st = { x: 0, y: 0, s: 1, w: 1, h: 1 };

    function apply() {
      stage.style.transform = "translate(" + st.x + "px," + st.y + "px) scale(" + st.s + ")";
      zoomLabel.textContent = Math.round(st.s * 100) + "%";
    }
    function fit() {
      var cw = canvas.clientWidth, ch = canvas.clientHeight;
      st.s = Math.min(cw / st.w, ch / st.h, 3) * 0.92;
      st.x = (cw - st.w * st.s) / 2;
      st.y = (ch - st.h * st.s) / 2;
      apply();
    }
    function zoomAt(factor, px, py) {
      var ns = Math.min(8, Math.max(0.1, st.s * factor));
      st.x = px - (px - st.x) * (ns / st.s);
      st.y = py - (py - st.y) * (ns / st.s);
      st.s = ns;
      apply();
    }
    function zoomCenter(factor) {
      zoomAt(factor, canvas.clientWidth / 2, canvas.clientHeight / 2);
    }

    dialog.querySelector(".diagram-viewer__bar").addEventListener("click", function (e) {
      var b = e.target.closest("button");
      if (!b) return;
      var act = b.dataset.act;
      if (act === "in") zoomCenter(1.25);
      else if (act === "out") zoomCenter(0.8);
      else if (act === "fit") fit();
      else if (act === "close") dialog.close();
    });

    dialog.addEventListener("keydown", function (e) {
      if (e.key === "+" || e.key === "=") { zoomCenter(1.25); e.preventDefault(); }
      else if (e.key === "-" || e.key === "_") { zoomCenter(0.8); e.preventDefault(); }
      else if (e.key === "0") { fit(); e.preventDefault(); }
    });

    canvas.addEventListener("wheel", function (e) {
      e.preventDefault();
      var r = canvas.getBoundingClientRect();
      zoomAt(Math.exp(-e.deltaY * 0.0015), e.clientX - r.left, e.clientY - r.top);
    }, { passive: false });

    canvas.addEventListener("dblclick", function (e) {
      var r = canvas.getBoundingClientRect();
      zoomAt(2, e.clientX - r.left, e.clientY - r.top);
    });

    // One pointer pans; two pointers pinch-zoom around their midpoint.
    var pointers = new Map();
    var last = null;
    function gesture() {
      var pts = Array.from(pointers.values());
      if (pts.length === 1) return { x: pts[0].x, y: pts[0].y, d: 0 };
      var dx = pts[0].x - pts[1].x, dy = pts[0].y - pts[1].y;
      return { x: (pts[0].x + pts[1].x) / 2, y: (pts[0].y + pts[1].y) / 2, d: Math.hypot(dx, dy) };
    }
    canvas.addEventListener("pointerdown", function (e) {
      canvas.setPointerCapture(e.pointerId);
      pointers.set(e.pointerId, { x: e.clientX, y: e.clientY });
      last = gesture();
      canvas.classList.add("is-dragging");
    });
    canvas.addEventListener("pointermove", function (e) {
      if (!pointers.has(e.pointerId)) return;
      pointers.set(e.pointerId, { x: e.clientX, y: e.clientY });
      var g = gesture();
      if (last) {
        st.x += g.x - last.x;
        st.y += g.y - last.y;
        if (g.d && last.d) {
          var r = canvas.getBoundingClientRect();
          zoomAt(g.d / last.d, g.x - r.left, g.y - r.top);
        } else {
          apply();
        }
      }
      last = g;
    });
    function release(e) {
      pointers.delete(e.pointerId);
      last = pointers.size ? gesture() : null;
      if (!pointers.size) canvas.classList.remove("is-dragging");
    }
    canvas.addEventListener("pointerup", release);
    canvas.addEventListener("pointercancel", release);

    window.addEventListener("resize", function () { if (dialog.open) fit(); });

    function show(node, w, h, kind, label, original) {
      // Theme colours for Graphviz hang off the .diagram--graphviz class.
      stage.className = "diagram-viewer__stage " + (kind || "");
      st.w = w;
      st.h = h;
      stage.innerHTML = "";
      stage.appendChild(node);
      dialog.setAttribute("aria-label", label);
      originalLink.hidden = !original;
      if (original) originalLink.href = original;
      dialog.showModal();
      fit();
    }

    return {
      open: function (svg, kind) {
        var size = svgSize(svg);
        var clone = svg.cloneNode(true);
        clone.removeAttribute("style");
        clone.setAttribute("width", size.w);
        clone.setAttribute("height", size.h);
        show(clone, size.w, size.h, kind, "Диаграмма", null);
      },
      // Shows the copy already on the page at once, then swaps in the
      // full-resolution original when it has loaded.
      openImage: function (img) {
        var w = +img.getAttribute("width") || img.naturalWidth;
        var h = +img.getAttribute("height") || img.naturalHeight;
        var full = img.dataset.full;
        var big = document.createElement("img");
        big.alt = img.alt;
        big.width = w;
        big.height = h;
        big.draggable = false;
        big.src = img.currentSrc || img.src;
        if (full && big.src !== new URL(full, location.href).href) {
          var loader = new Image();
          loader.onload = function () { if (big.isConnected) big.src = full; };
          loader.src = full;
        }
        show(big, w, h, "", img.alt || "Изображение", full);
      }
    };
  }

  function openViewer(fig) {
    var svg = fig.querySelector("svg");
    if (!svg) return;
    if (!viewer) viewer = buildViewer();
    viewer.open(svg, fig.classList.contains("diagram--graphviz") ? "diagram--graphviz" : "");
  }

  function enhanceDiagram(fig) {
    if (fig.dataset.enhanced) {
      fitDiagram(fig);
      return;
    }
    fig.dataset.enhanced = "1";
    fig.classList.add("is-zoomable");
    var wrap = document.createElement("div");
    wrap.className = "diagram-frame";
    fig.parentNode.insertBefore(wrap, fig);
    wrap.appendChild(fig);
    var btn = document.createElement("button");
    btn.type = "button";
    btn.className = "diagram-expand";
    btn.setAttribute("aria-label", "Открыть диаграмму на весь экран");
    btn.title = "На весь экран";
    btn.innerHTML = icon("expand");
    wrap.appendChild(btn);
    btn.addEventListener("click", function () { openViewer(fig); });
    fitDiagram(fig);
    fig.addEventListener("click", function (e) {
      if (!e.target.closest("a")) openViewer(fig);
    });
  }

  window.addEventListener("resize", function () {
    document.querySelectorAll(".diagram.is-zoomable").forEach(fitDiagram);
  });

  // Article images open full screen; a large one loads its original there.
  document.querySelectorAll(".post__body img[data-full]").forEach(function (img) {
    if (img.closest("a")) return;
    img.classList.add("is-zoomable");
    img.addEventListener("click", function () {
      if (!viewer) viewer = buildViewer();
      viewer.openImage(img);
    });
  });

  // Graphviz diagrams arrive already drawn (at build time).
  document.querySelectorAll(".post__body .diagram--graphviz").forEach(enhanceDiagram);

  // ---------------------------------------------------------------------------
  // Mermaid diagrams: ```mermaid blocks are drawn in the browser. The library
  // is only fetched on pages that have such a block; the source stays in the
  // page and is shown again if a diagram cannot be drawn.
  var MERMAID_URL = "https://cdn.jsdelivr.net/npm/mermaid@11.17.2/dist/mermaid.esm.min.mjs";
  var mermaidBlocks = Array.prototype.slice.call(document.querySelectorAll(".post__body pre.mermaid"));

  if (mermaidBlocks.length) {
    var diagrams = mermaidBlocks.map(function (pre, i) {
      var holder = pre.parentElement.classList.contains("sourceCode") ? pre.parentElement : pre;
      var fig = document.createElement("div");
      fig.className = "diagram diagram--mermaid is-loading";
      holder.parentNode.insertBefore(fig, holder);
      holder.hidden = true;
      return { src: (pre.querySelector("code") || pre).textContent, fig: fig, holder: holder, id: "mermaid-" + i };
    });

    var cssVar = function (name) {
      return getComputedStyle(root).getPropertyValue(name).trim();
    };

    var renderPass = 0;
    var renderDiagrams = function (mermaid) {
      var pass = ++renderPass;
      var dark = currentTheme() === "dark";
      mermaid.initialize({
        startOnLoad: false,
        securityLevel: "strict",
        theme: "base",
        fontFamily: "'Golos Text', Verdana, Geneva, sans-serif",
        flowchart: { useMaxWidth: false, curve: "basis" },
        sequence: { useMaxWidth: false },
        state: { useMaxWidth: false },
        gantt: {
          useMaxWidth: false,
          useWidth: Math.max(diagrams[0].fig.clientWidth, 600),
          fontSize: 12,
          sectionFontSize: 12,
          barHeight: 22,
          barGap: 6,
          topPadding: 44,
          leftPadding: 96,
          gridLineStartPadding: 32,
          axisFormat: "%d.%m"
        },
        themeVariables: {
          darkMode: dark,
          fontSize: "14px",
          background: cssVar("--bg"),
          primaryColor: cssVar("--surface"),
          primaryTextColor: cssVar("--text"),
          primaryBorderColor: cssVar("--text-muted"),
          secondaryColor: cssVar("--mark"),
          tertiaryColor: cssVar("--surface-2"),
          lineColor: cssVar("--text-muted"),
          textColor: cssVar("--text"),
          noteBkgColor: cssVar("--mark"),
          noteTextColor: cssVar("--text"),
          noteBorderColor: cssVar("--link"),
          edgeLabelBackground: cssVar("--bg"),
          clusterBkg: cssVar("--surface-2"),
          clusterBorder: cssVar("--border"),
          titleColor: cssVar("--text"),
          sectionBkgColor: cssVar("--surface"),
          altSectionBkgColor: cssVar("--bg"),
          sectionBkgColor2: cssVar("--surface-2"),
          gridColor: cssVar("--border"),
          taskBkgColor: cssVar("--mark"),
          taskBorderColor: cssVar("--link"),
          taskTextColor: cssVar("--text"),
          taskTextDarkColor: cssVar("--text"),
          taskTextLightColor: cssVar("--text"),
          taskTextOutsideColor: cssVar("--text"),
          taskTextClickableColor: cssVar("--link"),
          activeTaskBkgColor: cssVar("--mark"),
          activeTaskBorderColor: cssVar("--link-hover"),
          doneTaskBkgColor: cssVar("--surface"),
          doneTaskBorderColor: cssVar("--text-muted"),
          critBkgColor: cssVar("--hl-err"),
          critBorderColor: cssVar("--hl-err"),
          todayLineColor: cssVar("--hl-err"),
          pie1: cssVar("--link"),
          pie2: cssVar("--link-hover"),
          pie3: cssVar("--hl-dt"),
          pie4: cssVar("--hl-kw"),
          pie5: cssVar("--hl-fu"),
          pieStrokeColor: cssVar("--bg"),
          pieOuterStrokeColor: cssVar("--border")
        }
      });

      return diagrams.reduce(function (chain, d) {
        return chain.then(function () {
          if (pass !== renderPass) return;
          return mermaid.parse(d.src, { suppressErrors: true }).then(function (ok) {
            if (!ok) throw new Error("syntax");
            return mermaid.render(d.id + "-" + pass, d.src);
          }).then(function (result) {
            if (pass !== renderPass) return;
            d.fig.innerHTML = result.svg;
            d.fig.classList.remove("is-loading", "is-error");
            d.holder.hidden = true;
            enhanceDiagram(d.fig);
          }).catch(function () {
            d.fig.classList.remove("is-loading");
            d.fig.classList.add("is-error");
            d.fig.textContent = "Не удалось нарисовать диаграмму, ниже её исходный текст.";
            d.holder.hidden = false;
          });
        });
      }, Promise.resolve());
    };

    import(MERMAID_URL).then(function (m) {
      var mermaid = m.default;
      renderDiagrams(mermaid);
      document.addEventListener("themechange", function () { renderDiagrams(mermaid); });
    }).catch(function () {
      diagrams.forEach(function (d) {
        d.fig.remove();
        d.holder.hidden = false;
      });
    });
  }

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
  // Reading minutes: where each section starts on the way through the
  // article, at an unhurried 180 words a minute. They mark the section
  // headings like kilometre posts and the stops of the contents.
  var WPM = 180;
  var body = document.querySelector(".post__body");
  var minuteOf = {};
  var totalMinutes = 0;
  if (body) {
    var words = 0;
    var countWords = function (el) {
      var text = el.textContent;
      // KaTeX keeps a MathML copy of every formula for screen readers.
      el.querySelectorAll(".katex-mathml, script, style").forEach(function (m) {
        text = text.replace(m.textContent, " ");
      });
      return (text.match(/\S+/g) || []).length;
    };
    Array.prototype.forEach.call(body.children, function (el) {
      if (/^H[23]$/.test(el.tagName) && el.id) {
        var at = Math.floor(words / WPM);
        minuteOf[el.id] = at;
        if (el.tagName === "H2") el.setAttribute("data-min", at + " мин");
      }
      if (el.id !== "toc") words += countWords(el);
    });
    totalMinutes = Math.max(1, Math.round(words / WPM));
  }

  function plural(n, one, few, many) {
    var d = n % 10, h = n % 100;
    if (d === 1 && h !== 11) return one;
    if (d >= 2 && d <= 4 && (h < 12 || h > 14)) return few;
    return many;
  }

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

  // The contents as a route sheet: each stop shows its stretch in minutes.
  links.forEach(function (a, i) {
    var id = headings[i] && headings[i].id;
    // Only the main stops carry minutes; subsections stay quiet.
    if (!(id in minuteOf) || a.parentElement.parentElement !== list) return;
    var from = minuteOf[id];
    var to = totalMinutes;
    for (var j = i + 1; j < headings.length; j++) {
      if (headings[j] && headings[j].id in minuteOf && links[j].parentElement.parentElement === list) {
        to = minuteOf[headings[j].id];
        break;
      }
    }
    var span = document.createElement("span");
    span.className = "toc__min";
    span.textContent = to > from ? from + "\u2013" + to + " мин" : from + " мин";
    a.appendChild(span);
  });
  var total = document.createElement("p");
  total.className = "toc__total";
  total.textContent = totalMinutes + " " + plural(totalMinutes, "минута", "минуты", "минут") + " чтения";
  details.appendChild(total);

  // Where the reader stopped last time is flagged until they get there again.
  var stopKey = "stop:" + location.pathname;
  var stopped = -1;
  try { stopped = parseInt(localStorage.getItem(stopKey), 10); } catch (e) {}
  function setFlag(linkList, index) {
    linkList.forEach(function (a, i) {
      var flag = a.querySelector(".toc__flag");
      if (i === index && !flag) {
        flag = document.createElement("span");
        flag.className = "toc__flag";
        flag.textContent = "вы остановились здесь";
        a.insertBefore(flag, a.querySelector(".toc__min"));
      } else if (i !== index && flag) {
        flag.remove();
      }
    });
  }
  if (!(stopped > 0 && stopped < links.length) || location.hash) stopped = -1;
  setFlag(links, stopped);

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

  // A section's name without the minutes and the "stopped here" flag.
  function sectionTitle(a) {
    var copy = a.cloneNode(true);
    copy.querySelectorAll(".toc__min, .toc__flag").forEach(function (el) { el.remove(); });
    return copy.textContent.trim();
  }

  // The button only appears once the inline contents have scrolled away, and
  // steps aside at the bottom so it never covers the footer links.
  var tocVisible = true, footerVisible = false;
  if ("IntersectionObserver" in window) {
    new IntersectionObserver(function (entries) {
      tocVisible = entries[0].isIntersecting || entries[0].boundingClientRect.top > 0;
      updateFab();
    }).observe(toc);
    var footer = document.querySelector(".site-footer");
    if (footer) {
      new IntersectionObserver(function (entries) {
        footerVisible = entries[0].isIntersecting;
        updateFab();
      }).observe(footer);
    }
  }
  function updateFab() {
    fab.classList.toggle("is-visible", !wide.matches && !tocVisible && !footerVisible);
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
    if (stopped >= 0 && index >= stopped) {
      stopped = -1;
      setFlag(links, -1);
      setFlag(sheetLinks, -1);
    }
    // Opening the article again at the top keeps the old stop; it moves on
    // only once the reader goes past the first section.
    try {
      if (index > 0) localStorage.setItem(stopKey, String(index));
    } catch (e) {}
    fabLabel.textContent = index >= 0 ? sectionTitle(links[index]) : "Содержание";
    if (index >= 0 && wide.matches) keepVisible(links[index]);
  }

  // Wide screens: a path scale in the right margin, one tick per section,
  // filled up to where the reader is.
  var scale = document.createElement("div");
  scale.className = "route-scale";
  scale.setAttribute("aria-hidden", "true");
  scale.innerHTML = '<div class="route-scale__track"><div class="route-scale__done"></div></div>';
  var track = scale.firstChild;
  var done = track.firstChild;
  var article = toc.closest(".post");
  var ticks = [];
  headings.forEach(function (h) {
    if (!h || h.tagName !== "H2") return;
    var t = document.createElement("span");
    t.className = "route-scale__tick";
    t.textContent = h.getAttribute("data-min") || "";
    track.appendChild(t);
    ticks.push({ el: t, h: h });
  });
  // Render the scale on all articles; sidenotes layer above it with a frosted backdrop.
  if (article && ticks.length) article.appendChild(scale);

  var span0 = 0, span1 = 1;
  function measure() {
    // The body is display: contents on wide screens, so measure its first
    // and last blocks rather than the body itself.
    var first = body.firstElementChild, last = body.lastElementChild;
    if (!first) return;
    var top = first.getBoundingClientRect().top + window.scrollY;
    var bottom = last.getBoundingClientRect().bottom + window.scrollY;
    span0 = top;
    span1 = Math.max(top + 1, bottom - window.innerHeight * 0.75);
    ticks.forEach(function (t) {
      var y = t.h.getBoundingClientRect().top + window.scrollY;
      var f = Math.min(1, Math.max(0, (y - span0) / (span1 - span0)));
      t.el.style.top = (f * 100).toFixed(2) + "%";
      t.f = f;
    });
    // Ticks closer than a label's height, or saying the same as the one
    // above, keep their mark but drop the label.
    var h = track.clientHeight, lastF = -1, lastText = null;
    ticks.forEach(function (t) {
      var quiet = lastF >= 0 && ((t.f - lastF) * h < 16 || t.el.textContent === lastText);
      t.el.classList.toggle("route-scale__tick--quiet", quiet);
      if (!quiet) { lastF = t.f; lastText = t.el.textContent; }
    });
  }
  function progress() {
    var line = window.scrollY + window.innerHeight * 0.25;
    var f = Math.min(1, Math.max(0, (line - span0) / (span1 - span0)));
    done.style.transform = "scaleY(" + f.toFixed(4) + ")";
  }
  measure();
  window.addEventListener("resize", function () { measure(); progress(); });
  window.addEventListener("load", function () { measure(); progress(); });

  var ticking = false;
  window.addEventListener("scroll", function () {
    if (ticking) return;
    ticking = true;
    requestAnimationFrame(function () { ticking = false; onScroll(); progress(); });
  }, { passive: true });
  onScroll();
  progress();
})();

// Keep margin sidenotes from overlapping when two appear close together.
(function () {
  var notes = document.querySelectorAll(".post__body .sidenote, .post__body .marginnote");
  if (!notes.length) return;
  var wide = window.matchMedia("(min-width: 90rem)");
  function layout() {
    notes.forEach(function (n) { n.style.transform = ""; });
    if (!wide.matches) return;
    var bottom = -Infinity;
    notes.forEach(function (n) {
      var r = n.getBoundingClientRect();
      if (!r.height) return;
      var top = r.top + window.scrollY;
      var minTop = bottom + 12;
      if (top < minTop) {
        n.style.transform = "translateY(" + Math.ceil(minTop - top) + "px)";
        bottom = minTop + r.height;
      } else {
        bottom = top + r.height;
      }
    });
  }
  layout();
  window.addEventListener("resize", layout);
  window.addEventListener("load", layout);
  if (document.fonts && document.fonts.ready) document.fonts.ready.then(layout);
})();
