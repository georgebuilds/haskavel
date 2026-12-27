const assert = require("node:assert/strict");
const fs = require("node:fs");
const { chromium } = require("playwright-core");

async function verify() {
  const [origin, frontend, hmrPage] = process.argv.slice(2);
  const heading = frontend === "react" ? "Editorial Posts" : "Posts";
  const resetLabel = frontend === "react" ? "Clear" : "Reset";
  const browser = await chromium.launch({ executablePath: process.env.CHROME_BIN, headless: true });
  try {
    const page = await browser.newPage();
    const errors = [];
    page.on("pageerror", (error) => errors.push(error.message));
    assert.equal((await page.goto(`${origin}/posts`)).status(), 200);
    await page.locator("#app").getByRole("heading", { name: heading, exact: true }).waitFor();
    const search = page.getByRole("searchbox", { name: "Search posts" });
    const term = "no match & 100%_\\ title";
    await page.evaluate(() => { window.haskavelBrowserProbe = true; });
    await search.fill(term);
    const visit = page.waitForResponse((response) =>
      new URL(response.url()).searchParams.get("search") === term &&
      response.request().headers()["x-inertia"] === "true"
    );
    await page.getByRole("button", { name: "Filter", exact: true }).click();
    assert.equal((await visit).status(), 200, "The Inertia search must accept the literal filter");
    await page.waitForURL((url) => url.searchParams.get("search") === term);
    await page.getByRole("button", { name: resetLabel, exact: true }).click();
    await page.waitForURL((url) => url.pathname === "/posts" && !url.search);
    assert.equal(await search.inputValue(), "");
    if (hmrPage) {
      const source = fs.readFileSync(hmrPage, "utf8");
      const updated = `${heading} (updated)`;
      assert.ok(source.includes(`<h1>${heading}</h1>`));
      try {
        fs.writeFileSync(hmrPage, source.replace(`<h1>${heading}</h1>`, `<h1>${updated}</h1>`));
        await page.locator("#app").getByRole("heading", { name: updated, exact: true }).waitFor();
      } finally {
        fs.writeFileSync(hmrPage, source);
      }
    }
    assert.equal(await page.evaluate(() => window.haskavelBrowserProbe), true);
    assert.deepEqual(errors, []);
    console.log(`${frontend} hydrated the Posts page and filtered and reset it through Inertia${hmrPage ? " with live HMR" : ""}.`);
  } finally {
    await browser.close();
  }
}

verify().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
