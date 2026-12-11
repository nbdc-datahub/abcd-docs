// Tools for table_info tables (see R/table_info_tools.R):
// - live totals in the event and variable-count headers
// - filter buttons (OR within a row; rows and column search boxes are ANDed)
// - CSV download of the full table_info.csv row for every table shown,
//   with a leading `release` column
(function () {
  "use strict";

  // Called from the header render functions, so it must exist before the
  // tables render (this file is loaded in <head>).
  window.tableInfoHeaderCount = function (state, columnId, kind) {
    var rows = (state && state.sortedData) || [];
    if (kind === "events") {
      var k = 0;
      rows.forEach(function (r) { if (r[columnId] === true) k++; });
      return '<div class="ti-hcount" title="' + k + " of " + rows.length +
        " tables shown are collected at " + columnId + '">' + k + "</div>";
    }
    var sum = 0;
    rows.forEach(function (r) {
      var v = Number(r[columnId]);
      if (r[columnId] !== null && r[columnId] !== "NA" && !isNaN(v)) sum += v;
    });
    return '<div class="ti-hcount" title="Total across the ' + rows.length +
      ' tables shown">' + sum.toLocaleString("en-US") + "</div>";
  };

  // ---- "Youth" / "Parent" label tooltips ------------------------------------------------
  // Cells re-render on every filter/sort, so attach tippy lazily on first
  // hover or keyboard focus instead of once at load.
  function youthTip(e) {
    var el = e.target && e.target.closest && e.target.closest(".ti-source-tip");
    if (!el || el._tippy || !window.tippy) return;
    window.tippy(el, { allowHTML: true, theme: "mytheme", placement: "top", maxWidth: 340 });
    el._tippy.show();
  }
  document.addEventListener("mouseover", youthTip);
  document.addEventListener("focusin", youthTip);

  // ---- filter buttons -------------------------------------------------------

  function setupFilters(bar) {
    var id = bar.dataset.tableId;
    bar.querySelectorAll(".ti-filter-row").forEach(function (row) {
      var col = row.dataset.filterCol;
      var buttons = row.querySelectorAll(".ti-filter-btn");
      var clear = row.querySelector(".ti-filter-clear");
      var matchButtons = row.querySelectorAll(".ti-match-btn");
      // the bold any/all word in the note for this row (overview has one per row)
      var matchWord = bar.querySelector('.ti-match-word[data-col="' + col + '"]') ||
        (col === "ti_events" ? bar.querySelector(".ti-match-word:not([data-col])") : null);
      var mode = "any"; // OR; "all" = AND

      function apply() {
        var selected = [];
        buttons.forEach(function (b) {
          if (b.getAttribute("aria-pressed") === "true") selected.push(b.dataset.value);
        });
        Reactable.setFilter(id, col, selected.length ? mode + ":" + selected.join(" ") : undefined);
        clear.hidden = selected.length === 0;
      }

      matchButtons.forEach(function (m) {
        m.addEventListener("click", function () {
          mode = m.dataset.mode;
          matchButtons.forEach(function (o) { o.setAttribute("aria-pressed", o === m ? "true" : "false"); });
          if (matchWord) matchWord.textContent = mode;
          apply();
        });
      });

      buttons.forEach(function (b) {
        b.addEventListener("click", function () {
          b.setAttribute("aria-pressed", b.getAttribute("aria-pressed") === "true" ? "false" : "true");
          apply();
        });
      });
      clear.addEventListener("click", function () {
        buttons.forEach(function (b) { b.setAttribute("aria-pressed", "false"); });
        apply();
      });
    });
  }

  // ---- top scrollbar with arrows --------------------------------------------
  // A custom, always-visible scrollbar above the table (native scrollbars
  // auto-hide on macOS), kept in sync with the table's horizontal scroll, with
  // arrow buttons. Shown only while the table is wider than its box.

  function setupScroller(bar) {
    var widget = document.getElementById(bar.dataset.tableId);
    var table = widget && widget.querySelector(".rt-table");
    if (!table) return;

    var wrap = document.createElement("div");
    wrap.className = "ti-scroll";
    wrap.hidden = true;
    wrap.innerHTML =
      '<button type="button" class="ti-scroll-btn" data-dir="-1" aria-label="Scroll table left">' +
      '<i class="fa fa-chevron-left" aria-hidden="true"></i></button>' +
      '<div class="ti-scroll-track" aria-hidden="true"><div class="ti-scroll-thumb"></div></div>' +
      '<button type="button" class="ti-scroll-btn" data-dir="1" aria-label="Scroll table right">' +
      '<i class="fa fa-chevron-right" aria-hidden="true"></i></button>' +
      '<span class="ti-scroll-label">Scroll for more columns</span>';
    widget.parentNode.insertBefore(wrap, widget);

    var track = wrap.querySelector(".ti-scroll-track");
    var thumb = wrap.querySelector(".ti-scroll-thumb");
    var left = wrap.querySelector('[data-dir="-1"]');
    var right = wrap.querySelector('[data-dir="1"]');

    function geometry() {
      var overflow = Math.max(table.scrollWidth - table.clientWidth, 0);
      var trackW = track.clientWidth;
      var thumbW = Math.max(30, trackW * table.clientWidth / Math.max(table.scrollWidth, 1));
      return { overflow: overflow, trackW: trackW, thumbW: Math.min(thumbW, trackW) };
    }

    function update() {
      var g = geometry();
      wrap.hidden = g.overflow <= 1;
      var room = g.trackW - g.thumbW;
      var x = g.overflow > 0 ? room * table.scrollLeft / g.overflow : 0;
      thumb.style.width = g.thumbW + "px";
      thumb.style.transform = "translateX(" + x + "px)";
      left.disabled = table.scrollLeft <= 0;
      right.disabled = table.scrollLeft >= g.overflow - 1;
    }

    // move the table so the thumb's left edge sits at `x` px along the track
    function scrollToThumb(x) {
      var g = geometry();
      var room = g.trackW - g.thumbW;
      if (room <= 0) return;
      table.scrollLeft = Math.min(Math.max(x / room, 0), 1) * g.overflow;
    }

    var drag = null;
    thumb.addEventListener("pointerdown", function (e) {
      drag = { startX: e.clientX, startScroll: table.scrollLeft };
      thumb.setPointerCapture(e.pointerId);
      thumb.classList.add("dragging");
      e.preventDefault();
    });
    thumb.addEventListener("pointermove", function (e) {
      if (!drag) return;
      var g = geometry();
      var room = g.trackW - g.thumbW;
      if (room <= 0) return;
      table.scrollLeft = drag.startScroll + (e.clientX - drag.startX) * g.overflow / room;
    });
    function endDrag() {
      drag = null;
      thumb.classList.remove("dragging");
    }
    thumb.addEventListener("pointerup", endDrag);
    thumb.addEventListener("pointercancel", endDrag);

    // clicking the track centres the thumb on that point
    track.addEventListener("pointerdown", function (e) {
      if (e.target === thumb) return;
      var g = geometry();
      scrollToThumb(e.clientX - track.getBoundingClientRect().left - g.thumbW / 2);
    });

    table.addEventListener("scroll", update);
    [left, right].forEach(function (btn) {
      btn.addEventListener("click", function () {
        var step = Math.max(150, table.clientWidth * 0.6);
        table.scrollBy({ left: Number(btn.dataset.dir) * step, behavior: "smooth" });
      });
    });

    if (window.ResizeObserver) {
      var ro = new ResizeObserver(update);
      ro.observe(table);
      ro.observe(track);
      if (table.firstElementChild) ro.observe(table.firstElementChild);
    }
    window.addEventListener("resize", update);
    // tables inside collapsed or hidden sections measure 0 until shown
    document.addEventListener("shown.bs.tab", update);
    document.addEventListener("shown.bs.collapse", update);
    update();
  }

  // ---- CSV download ---------------------------------------------------------

  function csvCell(v) {
    if (v === null || v === undefined || v === "NA") return "";
    if (v === true) return "TRUE";
    if (v === false) return "FALSE";
    var s = String(v);
    return /[",\r\n]/.test(s) ? '"' + s.replace(/"/g, '""') + '"' : s;
  }

  function setupDownload(bar) {
    var id = bar.dataset.tableId;
    var release = bar.dataset.release;
    var payload = JSON.parse(bar.querySelector("script.ti-rows").textContent);
    var nameCol = payload.columns.indexOf("table_name");
    var byName = {};
    payload.rows.forEach(function (r) { byName[r[nameCol]] = r; });

    var count = bar.querySelector(".ti-count");
    var button = bar.querySelector(".ti-download-btn");

    function shown() {
      return Reactable.getState(id).sortedData
        .map(function (r) { return byName[r.table_name]; })
        .filter(Boolean);
    }

    function refresh() {
      var n = shown().length;
      var total = payload.rows.length;
      var noun = total === 1 ? " table" : " tables";
      count.textContent = n === total ? total + noun : "Showing " + n + " of " + total + noun;
      button.disabled = n === 0;
    }

    button.addEventListener("click", function () {
      var rows = shown();
      var filtered = rows.length !== payload.rows.length;
      var lines = [["release"].concat(payload.columns).map(csvCell).join(",")];
      rows.forEach(function (r) {
        lines.push([release].concat(r).map(csvCell).join(","));
      });
      var name = "abcd_" + release + "_table-info_" + bar.dataset.scope + (filtered ? "_filtered" : "") + ".csv";
      var url = URL.createObjectURL(new Blob(["﻿" + lines.join("\r\n") + "\r\n"], { type: "text/csv;charset=utf-8" }));
      var a = document.createElement("a");
      a.href = url;
      a.download = name;
      document.body.appendChild(a);
      a.click();
      a.remove();
      setTimeout(function () { URL.revokeObjectURL(url); }, 1000);
    });

    Reactable.onStateChange(id, refresh);
    refresh();
  }

  // ---- domain x event matrix (overview) -------------------------------------
  // Above tables that have Domain buttons. Each cell counts the tables in a
  // domain with data at an event. Clicking a cell selects exactly that domain
  // and event (again to clear); clicking a domain or event name toggles it.
  // It drives the Domain / Events buttons, so the two stay in sync.

  function matrixShade(n, max) {
    var t = max ? Math.sqrt(n / max) : 0;
    var a = [219, 229, 241], b = [20, 80, 144];
    var c = a.map(function (v, i) { return Math.round(v + (b[i] - v) * t); });
    return { bg: "rgb(" + c.join(",") + ")", fg: t > 0.45 ? "#fff" : "#1d3557" };
  }

  function setupMatrix(filters) {
    var id = filters.dataset.tableId;
    var data = Reactable.getState(id).data;
    var domBtns = filters.querySelectorAll('[data-filter-col="ti_domain"] .ti-filter-btn');
    var evBtns = filters.querySelectorAll('[data-filter-col="ti_events"] .ti-filter-btn');
    if (!domBtns.length || !evBtns.length) return;
    var doms = Array.prototype.map.call(domBtns, function (b) { return { key: b.dataset.value, name: b.textContent.trim(), btn: b }; });
    var evs = Array.prototype.map.call(evBtns, function (b) { return { key: b.dataset.value, name: b.textContent.trim(), btn: b }; });

    var count = {}, rowTot = {}, colTot = {}, max = 0;
    data.forEach(function (r) {
      var have = String(r.ti_events || "").split(" ");
      rowTot[r.ti_domain] = (rowTot[r.ti_domain] || 0) + 1;
      evs.forEach(function (e) {
        if (have.indexOf(e.key) === -1) return;
        var k = r.ti_domain + "|" + e.key;
        count[k] = (count[k] || 0) + 1;
        max = Math.max(max, count[k]);
        colTot[e.key] = (colTot[e.key] || 0) + 1;
      });
    });

    function el(tag, cls, text) {
      var x = document.createElement(tag);
      x.className = cls;
      if (text !== undefined) x.textContent = text;
      if (tag === "button") x.type = "button";
      return x;
    }

    var box = el("div", "ti-matrix");
    var head = el("div", "ti-matrix-head");
    head.appendChild(el("span", "ti-matrix-title", "Tables by domain and " + (filters.dataset.matrixEvents || "event")));
    var clearAll = el("button", "ti-matrix-clear", "Clear");
    clearAll.title = "Clear the grid, domain and event selections";
    clearAll.hidden = true;
    head.appendChild(clearAll);
    box.appendChild(head);
    box.appendChild(el("div", "ti-matrix-help",
      "Each cell is the number of tables in that domain with data at that event. " +
      "Click one or more cells to show those tables (click a cell again to remove it), " +
      "or click a domain or event name to select the whole row or column. " +
      "With several cells in one domain, Any / All under Events decides whether a table needs any or all of them. " +
      "The buttons below stay in sync."));
    var grid = el("div", "ti-matrix-grid");
    grid.setAttribute("role", "grid");
    grid.style.gridTemplateColumns = "max-content repeat(" + evs.length + ", minmax(34px, 1fr)) max-content";
    box.appendChild(grid);

    grid.appendChild(el("span", ""));
    var colHeads = evs.map(function (e) {
      var h = el("button", "ti-matrix-col" + (e.key === "static" ? " ti-matrix-static" : ""), e.name);
      h.title = e.key === "static" ? "Add or remove static tables (not tied to any event)" : "Add or remove event " + e.key;
      h.addEventListener("click", function () { clearCells(); e.btn.click(); });
      grid.appendChild(h);
      return h;
    });
    grid.appendChild(el("span", "ti-matrix-total-h", "Tables"));

    var cells = [];
    var rowHeads = doms.map(function (d) {
      var h = el("button", "ti-matrix-row", d.name);
      h.title = "Add or remove domain " + d.name;
      h.addEventListener("click", function () { clearCells(); d.btn.click(); });
      grid.appendChild(h);
      evs.forEach(function (e) {
        var n = count[d.key + "|" + e.key] || 0;
        var c = el("button", "ti-matrix-cell" + (n ? "" : " zero"), n ? String(n) : "–");
        c.title = d.name + " · " + (e.key === "static" ? "static (no event)" : e.key) + ": " + n + (n === 1 ? " table" : " tables");
        c.setAttribute("aria-label", c.title);
        if (n) {
          var s = matrixShade(n, max);
          c.style.background = s.bg;
          c.style.color = s.fg;
          c.addEventListener("click", function () { toggleCell(d.key + "|" + e.key); });
        } else {
          c.disabled = true;
        }
        c._d = d.key;
        c._e = e.key;
        grid.appendChild(c);
        cells.push(c);
      });
      grid.appendChild(el("span", "ti-matrix-total", String(rowTot[d.key] || 0)));
      return h;
    });
    grid.appendChild(el("span", "ti-matrix-total-h", "Tables"));
    evs.forEach(function (e) { grid.appendChild(el("span", "ti-matrix-total", String(colTot[e.key] || 0))); });
    grid.appendChild(el("span", "ti-matrix-total", String(data.length)));

    var legend = el("div", "ti-matrix-legend");
    legend.innerHTML = '<span>fewer</span><span class="ti-matrix-ramp"></span><span>more tables</span>';
    box.appendChild(legend);

    function pressed(b) { return b.getAttribute("aria-pressed") === "true"; }

    // ---- cell selection: any set of domain x event cells ----
    // Picked cells filter the hidden ti_cells column. The domain and event
    // buttons can't express an arbitrary set of cells, so picking a cell
    // clears them, and pressing one of them clears the picked cells.
    var picked = [];
    var quiet = false;
    function evMode() {
      var m = filters.querySelector('[data-filter-col="ti_events"] .ti-match-btn[aria-pressed="true"]');
      return m ? m.dataset.mode : "any";
    }
    function applyCells() {
      Reactable.setFilter(id, "ti_cells", picked.length ? "cells:" + evMode() + ":" + picked.join(" ") : undefined);
    }
    function clearButtons() {
      quiet = true;
      filters.querySelectorAll(".ti-filter-row").forEach(function (row) {
        var c = row.querySelector(".ti-filter-clear");
        if (c && !c.hidden) c.click();
      });
      quiet = false;
    }
    function clearCells() {
      if (!picked.length) return;
      picked = [];
      applyCells();
    }
    function toggleCell(key) {
      clearButtons();
      var i = picked.indexOf(key);
      if (i === -1) picked.push(key); else picked.splice(i, 1);
      applyCells();
    }
    // a domain / event button (or its row's Clear) pressed directly ends cell mode
    filters.addEventListener("click", function (ev) {
      if (quiet) return;
      var t = ev.target.closest && ev.target.closest(".ti-filter-btn, .ti-filter-clear");
      if (t) clearCells();
      // Any / All under Events also sets how picked cells in one domain combine
      if (ev.target.closest && ev.target.closest('[data-filter-col="ti_events"] .ti-match-btn') && picked.length) {
        setTimeout(applyCells, 0); // after the switch has updated
      }
    }, true);
    clearAll.addEventListener("click", function () {
      clearButtons();
      clearCells();
    });

    function sync() {
      var selD = doms.filter(function (x) { return pressed(x.btn); }).map(function (x) { return x.key; });
      var selE = evs.filter(function (x) { return pressed(x.btn); }).map(function (x) { return x.key; });
      clearAll.hidden = !(picked.length || selD.length || selE.length);
      if (picked.length) {
        rowHeads.forEach(function (h) { h.classList.remove("sel"); h.setAttribute("aria-pressed", "false"); });
        colHeads.forEach(function (h) { h.classList.remove("sel"); h.setAttribute("aria-pressed", "false"); });
        cells.forEach(function (c) {
          var on = picked.indexOf(c._d + "|" + c._e) !== -1;
          c.classList.toggle("dim", !on);
          c.classList.toggle("pick", on);
          c.setAttribute("aria-pressed", on ? "true" : "false");
        });
        return;
      }
      rowHeads.forEach(function (h, i) {
        var on = selD.indexOf(doms[i].key) !== -1;
        h.classList.toggle("sel", on);
        h.setAttribute("aria-pressed", on ? "true" : "false");
      });
      colHeads.forEach(function (h, i) {
        var on = selE.indexOf(evs[i].key) !== -1;
        h.classList.toggle("sel", on);
        h.setAttribute("aria-pressed", on ? "true" : "false");
      });
      cells.forEach(function (c) {
        var inD = !selD.length || selD.indexOf(c._d) !== -1;
        var inE = !selE.length || selE.indexOf(c._e) !== -1;
        c.classList.toggle("dim", !(inD && inE));
        c.classList.remove("pick");
        c.setAttribute("aria-pressed", "false");
      });
    }
    Reactable.onStateChange(id, sync);
    sync();

    filters.parentNode.insertBefore(box, filters);
  }

  // ---- init -----------------------------------------------------------------

  function init(tries) {
    var pending = 0;
    document.querySelectorAll(".ti-filters:not([data-ready]), .ti-download:not([data-ready])").forEach(function (el) {
      try {
        Reactable.getState(el.dataset.tableId);
      } catch (e) {
        pending++;
        return;
      }
      el.setAttribute("data-ready", "");
      if (el.classList.contains("ti-filters")) {
        setupFilters(el);
        setupScroller(el);
        if (el.dataset.matrix === "true") setupMatrix(el);
      } else {
        setupDownload(el);
      }
    });
    if (pending && tries < 100) setTimeout(function () { init(tries + 1); }, 100);
  }

  if (document.readyState === "complete") init(0);
  else window.addEventListener("load", function () { init(0); });
})();
