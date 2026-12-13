// Keep the Shiny tabset and its input binding as the single navigation state.
(() => {
  "use strict";
  const $id = id => document.getElementById(id);
  const body = document.body;
  const nav = $id("mainTab");
  const links = Array.from(nav.querySelectorAll("a[data-value]"));
  const compact = matchMedia("(max-width: 1140px)");
  const mobile = matchMedia("(max-width: 840px)");
  const networkTabs = ["network","Interactive Network","compare","temporal","validation","Export Network"];
  const descriptions = {
    Stopwords: "Terms on the active lists are excluded unless you specify an exception.",
    Vocabulary: "Check term frequencies before combining word forms or adding phrases.",
    "Word Scores": "Count terms in one corpus or compare their use across groups or text columns.",
    network: "Select a term in the Nodes table to read it in context.",
    "Interactive Network": "Search for a term or select a node to see its neighbors.",
    compare: "Compare the same term pairs across two groups or periods.",
    temporal: "Compare term frequencies and community membership across periods.",
    validation: "Compare the graph with a null model or assess how the results vary across subsamples.",
    "Export Network": "Files reflect the settings used when you last built the network."
  };
  const labels = { "Data Preview": "Prepare", "Word Scores": "Analyze", validation: "Review" };
  const titles = { "Data Preview":"Data preview", network:"Network analysis",
    "Interactive Network":"Interactive network", "Export Network":"Export", temporal:"Time comparison" };
  let active = "", loaded = false, selected = false, built = false, importing = false;
  let drawer = "", expanded = null, previousFocus = null, inspectorOpen = false;
  let pendingResize;
  function resize() {
    clearTimeout(pendingResize);
    pendingResize = setTimeout(() => {
      window.dispatchEvent(new Event("resize"));
      if (jQuery.fn.dataTable) jQuery.fn.dataTable.tables({visible:true, api:true}).columns.adjust();
    }, 90);
  }
  function layout() {
    const data = active === "Data Preview";
    const map = active === "network" || active === "Interactive Network";
    const needsBuild = networkTabs.includes(active);
    const noData = !loaded && !data && !(needsBuild && built);
    const inspector = loaded && (compact.matches ? drawer === "inspector" : inspectorOpen);
    body.classList.toggle("loaded", loaded);
    body.classList.toggle("built", built);
    body.classList.toggle("data-view", data);
    body.classList.toggle("map-view", map);
    body.classList.toggle("network-view", needsBuild);
    body.classList.toggle("show-settings", inspector);
    body.classList.toggle("show-nav", drawer === "rail");
    body.classList.toggle("modal-open", Boolean(drawer || expanded));
    $id("noData").hidden = !noData;
    // The empty state occupies the plot area until a usable graph exists.
    $id("noBuild").hidden = noData || !needsBuild || built;
    $id("views").classList.toggle("empty", noData || (needsBuild && !built));
    if (data) $id("pageTitle").textContent = loaded ? titles[active] : "Hebrew Semantic Network Analysis";
    $id("pageDescription").textContent = data ? (loaded ? "Check the retained rows and select the column that contains the text." :
      "Import Hebrew or English texts, load the sample, or reopen a saved project.") : descriptions[active] || "";
    $id("changeSource").hidden = !data || !loaded;
    const importLabel = importing ? "Close import" : "Import data";
    $id("changeSource").querySelector("span").textContent = importLabel;
    $id("changeSource").setAttribute("aria-label", importLabel);
    $id("changeSource").title = importLabel;
    $id("goNetwork").hidden = !data || !loaded || importing;
    $id("importPanel").hidden = loaded && !importing;
    $id("saveEnv").hidden = !loaded;
    $id("showInspector").hidden = !loaded;
    $id("showInspector").setAttribute("aria-expanded", String(inspector));
    $id("showNav").setAttribute("aria-expanded", String(drawer === "rail"));
    $id("buildHint").textContent = selected ?
      "Check the settings, then choose Build network." : "Choose a text column in Settings first.";
    $id("buildNetwork").disabled = !loaded || !selected;
    $id("goNetwork").disabled = !selected;
    if (data && loaded && !selected) $id("pageDescription").textContent = "Choose a text column in Settings to enable analysis.";
    $id("buildNetwork").title = selected ? "Build from current settings" : "Choose a text column in Settings first";
    $id("scrim").hidden = !drawer;
    resize();
  }
  function closeDrawer(restore = true) {
    if (!drawer) return;
    drawer = "";
    layout();
    if (restore && previousFocus) previousFocus.focus();
  }
  function showDrawer(id) {
    previousFocus = document.activeElement;
    drawer = id;
    layout();
    $id(id === "rail" ? "closeNav" : "hideInspector").focus();
  }
  function setView(link, focus) {
    if (!link) return;
    active = link.dataset.value;
    closeDrawer(false);
    importing = false;
    inspectorOpen = ["Data Preview","network","Interactive Network"].includes(active);
    $id("pageTitle").textContent = titles[active] || link.textContent.trim();
    for (const el of links) {
      if (el === link) el.setAttribute("aria-current", "page");
      else el.removeAttribute("aria-current");
    }
    $id("inspector").scrollTop = 0;
    if (active === "network" || active === "Interactive Network") {
      const controls = $id("inspector").querySelectorAll(".ctrl-group");
      for (const group of controls) {
        const next = built ? "#nodeSizeMetric" : "#windowMode";
        group.open = Boolean(group.querySelector(next));
      }
    } else {
      $id("inspector").querySelector(".ctrl-group").open = true;
    }
    layout();
    if (focus) {
      window.scrollTo(0, 0);
      if (mobile.matches) $id("pageTitle").focus({preventScroll:true});
    }
  }
  $id("navigation").append(nav);
  for (const link of links) {
    if (labels[link.dataset.value]) link.parentElement.dataset.section = labels[link.dataset.value];
    link.addEventListener("click", () => { if (active === link.dataset.value) closeDrawer(); });
  }
  // Bootstrap raises shown.bs.tab after the new panel is visible.
  jQuery(nav).on("shown.bs.tab", "a", ev => setView(ev.currentTarget, true));
  const go = value => links.find(el => el.dataset.value === value).click();
  $id("goNetwork").onclick = () => go("network");
  $id("saveEnv").setAttribute("aria-label", "Save project");
  $id("returnData").onclick = () => go("Data Preview");
  $id("changeSource").onclick = () => { importing = !importing; layout(); };
  $id("showNav").onclick = () => showDrawer("rail");
  $id("closeNav").onclick = $id("scrim").onclick = () => closeDrawer();
  $id("showInspector").onclick = () => {
    if (compact.matches) showDrawer("inspector");
    else { inspectorOpen = !inspectorOpen; layout(); }
  };
  $id("hideInspector").onclick = () => {
    if (drawer) closeDrawer();
    else { inspectorOpen = false; layout(); $id("showInspector").focus(); }
  };
  for (const m of [mobile, compact]) m.addEventListener("change", () => { closeDrawer(false); layout(); });
  function expand(panel) {
    const target = expanded || panel;
    const button = target.querySelector(".expand-tool");
    expanded = expanded ? null : target;
    target.classList.toggle("expanded", Boolean(expanded));
    button.querySelector("span").textContent = button.title = expanded ? "Close" : "Expand";
    button.setAttribute("aria-label", button.title);
    button.setAttribute("aria-expanded", String(Boolean(expanded)));
    layout();
    button.focus();
  }
  document.querySelectorAll(".expand-tool").forEach(btn => {
    btn.onclick = () => expand(btn.closest(".canvas-panel"));
  });
  document.addEventListener("keydown", ev => {
    if (ev.defaultPrevented || !(expanded || drawer)) return;
    if (ev.key === "Escape") {
      if (document.querySelector(".selectize-dropdown[style*='display: block']")) return;
      if (expanded) expand(expanded); else closeDrawer();
    }
    if (ev.key !== "Tab") return;
    const items = Array.from((expanded || $id(drawer)).querySelectorAll(
      "button, a[href], input, select, summary, [tabindex='0']")).filter(el =>
      !el.disabled && el.tabIndex >= 0 && el.getClientRects().length);
    const head = items[0], tail = items[items.length - 1];
    if (ev.shiftKey && document.activeElement === head) { ev.preventDefault(); tail.focus(); }
    else if (!ev.shiftKey && document.activeElement === tail) { ev.preventDefault(); head.focus(); }
  });
  const area = $id("dropArea");
  area.addEventListener("dragover", ev => { ev.preventDefault(); area.classList.add("drag"); });
  area.addEventListener("dragleave", () => area.classList.remove("drag"));
  area.addEventListener("drop", ev => {
    area.classList.remove("drag");
    if (ev.defaultPrevented) return;
    ev.preventDefault();
    if (ev.dataTransfer.files.length !== 1) {
      $id("upload_error").textContent = "Choose one file at a time.";
      return;
    }
    $id("datafile").files = ev.dataTransfer.files;
    $id("datafile").dispatchEvent(new Event("change", {bubbles:true}));
  });
  for (const id of ["datafile","loadEnv"]) {
    const input = $id(id);
    const label = input.closest(".btn");
    if (!label) continue;
    label.tabIndex = 0; label.setAttribute("role","button");
    label.onkeydown = ev => {
      if (ev.key === "Enter" || ev.key === " ") { ev.preventDefault(); input.click(); }
    };
  }
  $id("loadEnv").addEventListener("change", () => { $id("projectConfirm").hidden = true; });
  Shiny.addCustomMessageHandler("projectFileReady", name => {
    $id("projectConfirm").hidden = false;
    $id("projectFile").textContent = name;
  });
  Shiny.addCustomMessageHandler("corpusState", state => {
    loaded = state.loaded; selected = state.selected;
    if (state.failed) importing = true;
    layout();
  });
  Shiny.addCustomMessageHandler("sourceReady", ready => {
    importing = false; loaded = true; $id("projectConfirm").hidden = true;
    inspectorOpen = true; layout();
  });
  Shiny.addCustomMessageHandler("buildState", state => {
    if (!built && state.ready) {
      $id("windowMode").closest("details").open = false;
      $id("nodeSizeMetric").closest("details").open = true;
      $id("inspector").scrollTop = 0;
    }
    built = state.ready;
    body.classList.toggle("stale", state.stale);
    layout();
  });
  Shiny.addCustomMessageHandler("hullState", state => {
    const btn = $id("quickHulls");
    btn.setAttribute("aria-pressed", String(state.enabled));
    btn.title = state.enabled ? "Hide community hulls" : "Show community hulls";
  });
  $id("quickHulls").onclick = () => {
    const mode = $id("quickHulls").getAttribute("aria-pressed") === "true" ? "off" : "on";
    document.querySelector('#hullMode input[value="' + mode + '"]').click();
  };
  setView(links.find(el => el.classList.contains("active")) || links[0], false);
})();
