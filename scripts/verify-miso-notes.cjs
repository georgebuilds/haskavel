const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

async function verify() {
  const browser = await chromium.launch({ executablePath: process.env.CHROME_BIN });
  try {
    const page = await browser.newPage();
    const statuses = new Map();
    page.on("response", (response) => statuses.set(new URL(response.url()).pathname, response.status()));
    await page.goto("http://127.0.0.1:8081/");
    const title = page.getByText("Welcome to Haskavel + Miso", { exact: true });
    const summary = page.getByText("Shared contracts compiled on native GHC and WebAssembly", { exact: true });
    await title.waitFor();
    await summary.waitFor();
    for (const asset of ["miso-notes.js", "miso-notes-client.wasm", "ghc_wasm_jsffi.js"]) {
      assert.equal(statuses.get("/static/" + asset), 200, asset);
    }
    await Promise.all([
      page.waitForResponse((response) => response.request().method() === "PATCH" && response.status() === 200),
      page.getByRole("button", { name: "Clear summary via PATCH" }).click(),
    ]);
    await page.reload();
    await title.waitFor();
    assert.equal(await summary.count(), 0);
    console.log("Miso hydrated the note, cleared its summary with HTTP 200, and retained that change on reload.");
  } finally {
    await browser.close();
  }
}

verify().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
