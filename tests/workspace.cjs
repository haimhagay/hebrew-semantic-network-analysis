// Optional browser smoke test. Run against a local Shiny server, see README.
const { chromium } = require("playwright");
const assert = require("node:assert/strict");

async function check() {
  const browser = await chromium.launch(process.env.CHROME_CHANNEL ? { channel: process.env.CHROME_CHANNEL } : {});
  const page = await browser.newPage({ viewport: { width: 1440, height: 900 } });
  const errors = [];
  page.on("pageerror", error => errors.push(error.message));
  page.on("console", msg => { if (msg.type() === "error") errors.push(msg.text()); });
  const navigate = async value => {
    if (await page.isVisible("#showNav")) await page.click("#showNav");
    await page.click('#mainTab a[data-value="' + value + '"]');
    await page.waitForSelector('#views .tab-pane.active[data-value="' + value + '"]');
  };
  const fits = async () => {
    // Plot images and DT column widths update asynchronously after resizing.
    await page.waitForFunction(() => document.documentElement.scrollWidth <= innerWidth + 1, null, {timeout:4000});
  };
  try {
    await page.goto("http://127.0.0.1:" + (process.argv[2] || "4877") + "/");
    await page.waitForSelector("body.data-view #loadSample.shiny-bound-input");
    await page.click("#loadSample");
    await page.waitForSelector("#dataPreviewDtTable tbody td");
    await page.waitForSelector("#authorConcentration:not(:empty)");
    assert.equal(await page.textContent("#dataPreviewInfo strong"), "72");
    await fits();
    await page.click("#goNetwork");
    await page.click("#buildNetwork:enabled");
    await page.waitForSelector("#networkPlot img");
    assert.equal(await page.textContent("#networkSummaryInfo strong"), "21");
    await page.click("#expandMap");
    await page.waitForSelector("#staticCanvas.expanded");
    await page.keyboard.press("Escape");
    assert.equal(await page.locator(".expanded").count(), 0);
    await navigate("Interactive Network");
    await page.waitForSelector("#visNetworkPlot canvas");
    await page.fill("#findNode-selectized", "קהילה");
    await page.waitForSelector('#dynamicCanvas .option[data-value="קהילה"]');
    await page.keyboard.press("Enter");
    await page.waitForSelector("#nodeInfo .selected-term");
    assert.match(await page.textContent("#nodeInfo"), /קהילה/);
    await page.setViewportSize({width:390, height:844});
    await navigate("network");
    await page.waitForSelector("#networkPlot img");
    await fits();
    assert((await page.locator("#staticCanvas").boundingBox()).y < 400);
    await page.click("#showInspector");
    await page.waitForSelector("#inspector");
    await page.keyboard.press("Escape");
    assert.equal(await page.isVisible("#inspector"), false);
    await navigate("validation");
    await page.fill("#nSimulations", "100");
    await page.click("#runValidation");
    await page.waitForSelector("#validationPlots img", {timeout:60000});
    await fits();
    await page.click('#validationView a[data-value="Network stability"]');
    await page.fill("#nBootNet", "20");
    await page.check("#compareCommunityMethods");
    await page.check("#compareCommunityFits");
    await page.click("#runNetBootstrap");
    await page.waitForSelector("#communityRecovery tbody td", {timeout:60000});
    assert.equal(await page.locator(".agreement-row:not(.agreement-head)").count(), 6);
    await page.waitForSelector("#methodTerms tbody td");
    assert.equal(await page.locator(".method-table tbody tr").count(), 10);
    await fits();
    const exportEvent = page.waitForEvent("download");
    await page.click("#exportFitDraws");
    const csv = await require("node:fs/promises").readFile(await (await exportEvent).path(), "utf8");
    assert.equal(csv.trim().split("\n").length, 21);
    assert.match(csv, /full_vs_subset_shared/);
    await page.click('#validationView a[data-value="Null model"]');
    const ready = page.waitForEvent("download");
    await page.click("#saveEnv");
    const project = await ready;
    await navigate("Data Preview");
    await page.click("#changeSource");
    await page.setInputFiles("#loadEnv", {name:"project.rds", mimeType:"application/octet-stream",
      buffer:await require("node:fs/promises").readFile(await project.path())});
    await page.click("#loadEnvButton");
    await page.waitForSelector("#validationView", {state:"visible"});
    await page.waitForSelector("#validationPlots img");
    await page.waitForSelector("body.built:not(.stale)");
    await page.setViewportSize({width:1440, height:900});
    await page.click('#validationView a[data-value="Network stability"]');
    await page.waitForSelector("#communityRecovery tbody td");
    await page.waitForSelector("#methodTerms tbody td");
    await fits();
    assert.deepEqual(errors, []);
    console.log("Desktop, mobile, Hebrew search, validation and project restore passed.");
  } finally {
    await browser.close();
  }
}
check().catch(error => { console.error(error); process.exitCode = 1; });
