// Run in a freshly migrated full scaffold while its development server is up.
const assert = require("node:assert/strict");
const { readFileSync, statSync } = require("node:fs");
const { chromium } = require("playwright-core");

async function verify() {
  const origin = "http://127.0.0.1:33218";
  assert.equal(statSync(".env").mode & 0o777, 0o600);
  const password = /^DEMO_EDITOR_PASSWORD=([0-9a-f]{64})$/m.exec(readFileSync(".env", "utf8"))?.[1];
  assert.ok(password, "Missing generated editor password");
  const browser = await chromium.launch({ executablePath: process.env.CHROME_BIN, headless: true });
  try {
    const page = await browser.newPage({ httpCredentials: { username: "editor", password, origin } });
    const response = await page.goto(origin + "/html/posts");
    assert.equal(response.status(), 200);
    await page.getByRole("heading", { name: "No posts yet" }).waitFor();
    await page.getByText("Browse your posts or create a draft.", { exact: true }).waitFor();
    console.log("GET /html/posts returned HTTP 200 and displayed the empty Posts page.");
    await page.getByRole("link", { name: "Create post", exact: true }).first().click();
    await page.getByLabel("Title", { exact: true }).fill("My first SQLite post");
    await page.getByLabel("Word budget", { exact: true }).fill("500");
    await page.getByLabel("Body markdown", { exact: true }).fill("Saved from the browser.");
    await page.getByRole("button", { name: "Create post", exact: true }).click();
    const editHeading = page.getByRole("heading", { name: "Edit post: My first SQLite post", exact: true });
    await editHeading.waitFor();
    assert.match(new URL(page.url()).pathname, /^\/html\/posts\/\d+\/edit$/);
    assert.equal((await page.reload()).status(), 200);
    await editHeading.waitFor();
    await page.getByRole("link", { name: "Back to all posts" }).click();
    const row = page.getByRole("row").filter({ has: page.getByRole("link", { name: "My first SQLite post" }) });
    await row.waitFor();
    assert.match(await row.innerText(), /draft/i);
    assert.match(await row.innerText(), /\b500\b/);
    console.log("The editor submitted the form. Reload preserved the draft and its word budget of 500.");
  } finally {
    await browser.close();
  }
}

verify().catch((error) => {
  console.error(error.message);
  process.exitCode = 1;
});
