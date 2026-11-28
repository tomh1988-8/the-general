(() => {
  // R's preview can rewrite local anchors to its private webview address.
  // Handle these document-local jumps before a viewer exports that address.
  document.addEventListener("click", (event) => {
    if (event.defaultPrevented || event.button !== 0 ||
        event.ctrlKey || event.metaKey || event.altKey || event.shiftKey) return;

    const link = event.target instanceof Element
      ? event.target.closest("a.anchorjs-link[href], #TOC a[href]")
      : null;
    if (!link || !link.hash) return;

    let target;
    try {
      target = document.getElementById(decodeURIComponent(link.hash.slice(1)));
    } catch {
      return;
    }
    if (!target) return;

    event.preventDefault();
    event.stopImmediatePropagation();

    // Preserve browser Back without requesting a new page from the preview host.
    if (window.location.hash !== link.hash) {
      try {
        window.history.pushState(window.history.state, "", link.hash);
      } catch {
        // Some embedded viewers restrict history; the visible jump still works.
      }
    }
    target.scrollIntoView({ block: "start", behavior: "auto" });
  }, true);
})();
