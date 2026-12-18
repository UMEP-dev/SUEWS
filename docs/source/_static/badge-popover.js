/* Zero-dependency hover/click popover for inline Sphinx-Design badges. */
(function () {
  "use strict";

  var popover = null;
  var activeBadge = null;
  var pinned = false;
  var hideTimer = null;

  function ensurePopover() {
    if (!popover) {
      popover = document.createElement("div");
      popover.className = "suews-badge-popover";
      popover.setAttribute("role", "tooltip");
      popover.hidden = true;
      popover.addEventListener("mouseenter", function () {
        if (hideTimer) {
          clearTimeout(hideTimer);
          hideTimer = null;
        }
      });
      popover.addEventListener("mouseleave", function () {
        if (!pinned) {
          scheduleHide();
        }
      });
      document.body.appendChild(popover);
    }
    return popover;
  }

  function position(badge, el) {
    var rect = badge.getBoundingClientRect();
    var pad = 8;
    el.style.left = "0px";
    el.style.top = "0px";
    el.hidden = false;
    var popRect = el.getBoundingClientRect();
    var top = rect.top - popRect.height - 6;
    if (top < pad) {
      top = rect.bottom + 6;
    }
    var left = rect.left;
    var maxLeft = window.innerWidth - popRect.width - pad;
    left = Math.max(pad, Math.min(left, maxLeft));
    el.style.top = top + window.scrollY + "px";
    el.style.left = left + window.scrollX + "px";
  }

  function show(badge, isPinned) {
    if (hideTimer) {
      clearTimeout(hideTimer);
      hideTimer = null;
    }
    var el = ensurePopover();
    el.textContent = badge.getAttribute("data-popover") || "";
    activeBadge = badge;
    pinned = Boolean(isPinned);
    badge.setAttribute("aria-expanded", "true");
    position(badge, el);
  }

  function hide() {
    if (popover) {
      popover.hidden = true;
    }
    if (activeBadge) {
      activeBadge.setAttribute("aria-expanded", "false");
    }
    activeBadge = null;
    pinned = false;
  }

  function scheduleHide() {
    if (hideTimer) {
      clearTimeout(hideTimer);
    }
    hideTimer = setTimeout(function () {
      if (!pinned) {
        hide();
      }
    }, 120);
  }

  function init() {
    var badges = document.querySelectorAll(".bd-article .sd-badge[title]");
    badges.forEach(function (badge) {
      var text = (badge.getAttribute("title") || "").trim();
      if (!text) {
        return;
      }
      badge.setAttribute("data-popover", text);
      badge.removeAttribute("title");
      badge.setAttribute("tabindex", "0");
      badge.setAttribute("role", "button");
      badge.setAttribute("aria-expanded", "false");

      badge.addEventListener("mouseenter", function () {
        if (!pinned || activeBadge === badge) {
          show(badge, pinned && activeBadge === badge);
        }
      });
      badge.addEventListener("mouseleave", function () {
        if (!pinned) {
          scheduleHide();
        }
      });
      badge.addEventListener("click", function (event) {
        event.preventDefault();
        event.stopPropagation();
        if (activeBadge === badge && pinned) {
          hide();
        } else {
          show(badge, true);
        }
      });
      badge.addEventListener("keydown", function (event) {
        if (event.key === "Enter" || event.key === " ") {
          event.preventDefault();
          if (activeBadge === badge && pinned) {
            hide();
          } else {
            show(badge, true);
          }
        } else if (event.key === "Escape") {
          hide();
        }
      });
    });

    document.addEventListener("click", function (event) {
      if (popover && !popover.hidden && !popover.contains(event.target)) {
        hide();
      }
    });
    document.addEventListener("keydown", function (event) {
      if (event.key === "Escape") {
        hide();
      }
    });
    window.addEventListener("scroll", function () {
      if (activeBadge && popover && !popover.hidden) {
        position(activeBadge, popover);
      }
    }, { passive: true });
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", init);
  } else {
    init();
  }
})();
