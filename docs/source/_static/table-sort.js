/* Zero-dependency click-to-sort for simple documentation tables. */
(function () {
  "use strict";

  var SEVERITY_RANK = {
    required: 0,
    experimental: 1,
    advisory: 2,
  };

  function cellText(cell) {
    return (cell.textContent || "").trim().replace(/\s+/g, " ");
  }

  function hasMergedCells(table) {
    return Boolean(table.querySelector("[colspan]:not([colspan='1']), [rowspan]:not([rowspan='1'])"));
  }

  function compareValues(a, b) {
    var firstA = a.split(" ", 1)[0].toLowerCase();
    var firstB = b.split(" ", 1)[0].toLowerCase();
    if (firstA in SEVERITY_RANK && firstB in SEVERITY_RANK) {
      if (SEVERITY_RANK[firstA] !== SEVERITY_RANK[firstB]) {
        return SEVERITY_RANK[firstA] - SEVERITY_RANK[firstB];
      }
      return a.localeCompare(b, undefined, { numeric: true, sensitivity: "base" });
    }
    var numA = Number(a);
    var numB = Number(b);
    if (a !== "" && b !== "" && !Number.isNaN(numA) && !Number.isNaN(numB)) {
      return numA - numB;
    }
    return a.localeCompare(b, undefined, { numeric: true, sensitivity: "base" });
  }

  function enhanceTable(table) {
    if (table.classList.contains("no-sort") || hasMergedCells(table)) {
      return;
    }
    var thead = table.tHead;
    var tbody = table.tBodies && table.tBodies.length === 1 ? table.tBodies[0] : null;
    if (!thead || thead.rows.length !== 1 || !tbody || tbody.rows.length < 2) {
      return;
    }
    var headers = Array.prototype.slice.call(thead.rows[0].cells);
    headers.forEach(function (th, colIndex) {
      th.classList.add("suews-sortable");
      th.setAttribute("tabindex", "0");
      th.setAttribute("aria-sort", "none");

      function sortByColumn() {
        var current = th.getAttribute("aria-sort");
        var ascending = current !== "ascending";
        headers.forEach(function (other) {
          other.setAttribute("aria-sort", "none");
        });
        th.setAttribute("aria-sort", ascending ? "ascending" : "descending");

        var rows = Array.prototype.slice.call(tbody.rows).map(function (row, idx) {
          return { row: row, idx: idx, val: cellText(row.cells[colIndex]) };
        });
        rows.sort(function (x, y) {
          var cmp = compareValues(x.val, y.val);
          if (cmp !== 0) {
            return ascending ? cmp : -cmp;
          }
          return x.idx - y.idx;
        });
        rows.forEach(function (entry) {
          tbody.appendChild(entry.row);
        });
      }

      th.addEventListener("click", sortByColumn);
      th.addEventListener("keydown", function (event) {
        if (event.key === "Enter" || event.key === " ") {
          event.preventDefault();
          sortByColumn();
        }
      });
    });
  }

  function init() {
    var tables = document.querySelectorAll(".bd-article table.table, .bd-article table.docutils");
    tables.forEach(enhanceTable);
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init);
  } else {
    init();
  }
})();
