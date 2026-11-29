// Read the current graph at pin time, including legend double-click isolation.
// Capturing first ensures the snapshot arrives before Shiny's button event.
document.addEventListener("click", function (event) {
  const button = event.target instanceof Element
    ? event.target.closest("button[data-general-pin-plot]") : null;
  if (!button || !window.Shiny) return;

  const root = document.getElementById(button.dataset.generalPinPlot);
  const graph = root?.classList.contains("js-plotly-plot")
    ? root : root?.querySelector(".js-plotly-plot");
  const traces = (graph?.data || []).filter(trace =>
    trace.showlegend !== false && typeof trace.name === "string" && trace.name.length
  );
  const visible = traces.filter(trace => trace.visible !== false && trace.visible !== "legendonly");
  const hidden = traces.filter(trace => trace.visible === false || trace.visible === "legendonly");
  const names = items => [...new Set(items.map(trace => trace.name))];

  Shiny.setInputValue(button.id.replace(/-pin$/, "-legend"), {
    visible: names(visible), hidden: names(hidden)
  }, { priority: "event" });
}, true);
