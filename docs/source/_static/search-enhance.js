/*
 * search-enhance.js — Result prioritisation and category badges for SUEWS
 * Sphinx documentation search.
 *
 * Loaded synchronously before Sphinx's searchtools.js so `window.Scorer` is
 * defined before `searchtools.js` installs its default scorer. On non-search
 * pages the script exits immediately with no DOM work.
 */
(function (root, factory) {
  const api = factory();
  if (typeof module === "object" && module.exports) {
    module.exports = api;
  }
  if (typeof window !== "undefined") {
    window.SUEWSSearch = api;
    api.initBrowser(window, document);
  }
})(typeof globalThis !== "undefined" ? globalThis : this, function () {
  "use strict";

  const DEFAULT_SCORER = {
    objNameMatch: 11,
    objPartialMatch: 6,
    objPrio: {
      0: 15, // important (active YAML parameters)
      1: 5, // normal (output variables, forcing variables, CLI/Python API)
      2: -5, // unimportant (ubiquitous metadata such as `ref`)
    },
    objPrioDefault: 0,
    title: 15,
    partialTitle: 7,
    term: 5,
    partialTerm: 2,
  };

  /**
   * Normalise an href or Sphinx docName to a clean slash-separated docName.
   */
  function normaliseDocName(raw) {
    if (!raw || typeof raw !== "string") return "";
    let s = raw.split("#")[0].split("?")[0];
    s = s.replace(/^\.\/+/, "").replace(/^\/+/, "");
    s = s.replace(/\.html?$/i, "");
    if (s.endsWith("/")) {
      s += "index";
    }
    return s;
  }

  /**
   * Classify a documentation page into a user-facing badge and score delta.
   *
   * Ordering intent:
   *   1. Active YAML configuration reference pages (excluding the master index)
   *   2. Forcing requirements & physics / sub-model explanations
   *   3. Active YAML user guides & output variable reference
   *   4. Tutorials & general user workflow
   *   5. Master YAML overview index, Python/CLI API, publications
   *   6. Migration / legacy format pages, developer notes, and changelogs
   */
  function classifyDoc(docName, kind) {
    const doc = normaliseDocName(docName);

    if (doc === "inputs/yaml/config-reference/index") {
      return { label: "Input Overview", variant: "overview", boost: -2 };
    }
    if (doc.startsWith("inputs/yaml/config-reference/")) {
      return { label: "Input Parameter", variant: "yaml", boost: 6 };
    }
    if (doc === "inputs/forcing-data" || doc === "data-structures/df_forcing") {
      return { label: "Forcing", variant: "forcing", boost: 4 };
    }
    if (
      doc === "parameterisations-and-sub-models" ||
      doc.startsWith("parameterisations/") ||
      doc === "notation"
    ) {
      return { label: "Physics", variant: "physics", boost: 4 };
    }
    if (doc === "inputs/transition_guide") {
      return { label: "Migration", variant: "legacy", boost: -3 };
    }
    if (
      doc.startsWith("inputs/tables/") ||
      doc.startsWith("outputs/legacy") ||
      doc === "data-structures/df_state"
    ) {
      return { label: "Legacy", variant: "legacy", boost: -5 };
    }
    if (doc.startsWith("contributing") || doc.startsWith("dev-ref/")) {
      return { label: "Developer", variant: "legacy", boost: -4 };
    }
    if (doc.startsWith("version-history/") || doc.startsWith("benchmark/")) {
      return { label: "Archive", variant: "legacy", boost: -4 };
    }
    if (doc.startsWith("inputs/")) {
      return { label: "Input Guide", variant: "guide", boost: 2 };
    }
    if (doc.startsWith("outputs/variables/")) {
      return { label: "Output Variable", variant: "output", boost: 2 };
    }
    if (doc.startsWith("outputs/")) {
      return { label: "Output Guide", variant: "output", boost: 1 };
    }
    if (doc.startsWith("auto_examples/") || doc.startsWith("tutorials/")) {
      return { label: "Tutorial", variant: "guide", boost: 1 };
    }
    if (doc === "api/command-line") {
      return { label: "CLI", variant: "api", boost: -1 };
    }
    if (doc === "api" || doc.startsWith("api/")) {
      return { label: "Python API", variant: "api", boost: -1 };
    }
    if (
      doc === "related_publications" ||
      doc === "community_publications" ||
      doc === "references"
    ) {
      return { label: "Publications", variant: "muted", boost: -2 };
    }
    if (
      doc === "workflow" ||
      doc === "installation" ||
      doc === "integration" ||
      doc === "troubleshooting"
    ) {
      return { label: "User Guide", variant: "guide", boost: 0 };
    }
    if (kind === "object") {
      return { label: "Reference", variant: "muted", boost: 0 };
    }
    return { label: "", variant: "muted", boost: 0 };
  }

  /**
   * Sphinx `Scorer.score(result)` implementation.
   * `result` is `[docName, title, anchor, descr, score, filename, kind]`.
   */
  function adjustScore(result) {
    const docName = result[0];
    const baseScore = result[4];
    const kind = result[6];
    const info = classifyDoc(docName, kind);
    return baseScore + info.boost;
  }

  const REDUNDANT_DESCR_PREFIX =
    /^\s*\((?:Input parameter|YAML parameter|Output variable|program option),\s*(in\s+)/i;

  function decorateListItem(li, doc) {
    if (!li || li.nodeType !== 1 || li.querySelector(".suews-search-badge")) {
      return;
    }
    const link = li.querySelector("a");
    if (!link) return;

    const href = link.getAttribute("href") || "";
    const isObject = li.classList.contains("kind-object");
    const kind = isObject ? "object" : "text";
    const info = classifyDoc(href, kind);
    if (!info.label) return;

    if (isObject) {
      const descrSpan = link.nextElementSibling;
      if (
        descrSpan &&
        descrSpan.tagName === "SPAN" &&
        typeof descrSpan.innerHTML === "string" &&
        REDUNDANT_DESCR_PREFIX.test(descrSpan.innerHTML)
      ) {
        descrSpan.innerHTML = descrSpan.innerHTML.replace(
          REDUNDANT_DESCR_PREFIX,
          " ($1"
        );
      }
    }

    const badge = doc.createElement("span");
    badge.className =
      "suews-search-badge suews-search-badge--" + info.variant;
    badge.textContent = info.label;
    link.insertAdjacentElement("afterend", badge);
  }

  function decorateContainer(container, doc) {
    if (!container) return;
    const items = container.querySelectorAll("ul.search > li");
    for (let i = 0; i < items.length; i++) {
      decorateListItem(items[i], doc);
    }
  }

  function getDocumentationOptions(win) {
    // Sphinx 8 declares `const DOCUMENTATION_OPTIONS = {...}` in
    // documentation_options.js, which is a global lexical binding and is NOT
    // exposed as `window.DOCUMENTATION_OPTIONS`.
    if (typeof DOCUMENTATION_OPTIONS !== "undefined") {
      return DOCUMENTATION_OPTIONS;
    }
    return win && win.DOCUMENTATION_OPTIONS ? win.DOCUMENTATION_OPTIONS : null;
  }

  function initBrowser(win, doc) {
    const opts = getDocumentationOptions(win);
    if (!opts || opts.pagename !== "search") {
      return;
    }

    // Install custom Scorer before Sphinx's searchtools.js loads.
    win.Scorer = Object.assign({}, DEFAULT_SCORER, {
      score: adjustScore,
    });

    function startObserver() {
      const target = doc.getElementById("search-results");
      if (!target) return;
      decorateContainer(target, doc);

      if (typeof win.MutationObserver === "function") {
        const observer = new win.MutationObserver(function () {
          decorateContainer(target, doc);
        });
        observer.observe(target, { childList: true, subtree: true });
      }
    }

    if (doc.readyState === "loading") {
      doc.addEventListener("DOMContentLoaded", startObserver);
    } else {
      startObserver();
    }
  }

  return {
    DEFAULT_SCORER: DEFAULT_SCORER,
    normaliseDocName: normaliseDocName,
    classifyDoc: classifyDoc,
    adjustScore: adjustScore,
    decorateListItem: decorateListItem,
    initBrowser: initBrowser,
  };
});
