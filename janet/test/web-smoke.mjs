// web-smoke.mjs -- a real browser on the web cell's page: it loads the
// page from the link `nodecode web` prints, sends a prompt, and prints the
// transcript's text once the answer is there.
//   node test/web-smoke.mjs LINK FOLDER
//
// SPDX-License-Identifier: MIT

import { createRequire } from "node:module";
const require = createRequire(import.meta.url);
const { chromium } = require("playwright");

const [link, folder] = process.argv.slice(2);
const browser = await chromium.launch();
const errors = [];
try {
  const page = await browser.newPage();
  page.on("pageerror", (error) => errors.push(String(error)));
  await page.goto(link);
  await page.waitForSelector("#app[data-state=open]", { timeout: 20000 });
  const prompt = page.locator("textarea").first();
  await prompt.waitFor({ timeout: 10000 });
  await prompt.fill("hello from the browser");
  await prompt.press("Enter");
  await page.waitForFunction(() => document.body.innerText.includes("The browser got its answer."), null, { timeout: 30000 });
  console.log(await page.evaluate(() => document.body.innerText));
  if (errors.length) { console.error(errors.join("\n")); process.exitCode = 1; }
} finally {
  await browser.close();
}
