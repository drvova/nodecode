// Drives the page in Chromium: page.js ADDRESS. It exits with 77 where
// Playwright is not installed, and leaves pictures in $PAGE_PICTURES if that is set.
let chromium;
try {
  ({ chromium } = require("playwright"));
} catch {
  process.exit(77);
}

const address = process.argv[2];
const pictures = process.env.PAGE_PICTURES;
let shown;

async function main() {
  const browser = await chromium.launch();
  const page = await browser.newPage({ viewport: { width: 1280, height: 800 }, deviceScaleFactor: 2 });
  shown = page;
  const wrong = [];
  page.on("pageerror", (error) => wrong.push(String(error)));
  page.on("console", (message) => message.type() === "error" && wrong.push(message.text()));
  page.setDefaultTimeout(10000);
  const keep = (name) => pictures && page.screenshot({ path: `${pictures}/${name}.png` });
  const say = async (text) => {
    await page.fill("#prompt", text);
    await page.press("#prompt", "Enter");
  };
  const see = (text, where = "#log") => page.locator(where, { hasText: text }).first().waitFor();
  const check = (ok, what) => {
    if (!ok) throw new Error(what);
  };

  await page.goto(address);
  await page.locator("#prompt:enabled").waitFor();
  check(!page.url().includes("#"), "the token stays in the address");
  await see("a folder & more", "#folder");

  // What is said comes back as text and never as a part of the page.
  await say("**bold** <img src=x onerror=alert(1)> [bad](javascript:alert(1)) https://example.com/a.");
  await see("heard:", ".said:not(.live)");
  check(await page.locator(".said strong", { hasText: "bold" }).count() === 1, "Markdown is not laid out");
  check(await page.locator("#log img").count() === 0, "an answer made an element");
  check(await page.locator(".said a").count() === 1, "one address can be followed");
  check(await page.locator(".said a").getAttribute("href") === "https://example.com/a", "the address holds its full stop");

  // A tool's call and its result.
  await say(`eval: ${JSON.stringify({ run: "nc.print(6 * 7)" })}`);
  await see("heard: 42");
  await page.locator(".call summary").click();
  await see("42", ".call pre:last-child");
  await keep("conversation");

  // One runs, one waits and is taken back, and the first is stopped.
  await say("slow");
  await see("thinking it over", ".live");
  await say("never sent");
  await see("never sent", "#pending");
  await page.click("#pending button");
  await page.locator("#pending li").first().waitFor({ state: "detached" });
  check(await page.inputValue("#prompt") === "never sent", "what was taken back is not in the composer");
  await page.fill("#prompt", "");
  await page.click("#stop");
  await see("stopped", ".note");

  // Commands, with their completion.
  await page.locator("#prompt").pressSequentially("/ren");
  await see("/rename", "#offers");
  await page.press("#prompt", "Tab");
  await page.locator("#prompt").pressSequentially("A name of its own");
  await page.press("#prompt", "Enter");
  await see("A name of its own", "#title");
  await see("A name of its own", "#sessions");
  await say("/nosuch");
  await see("there is no /nosuch", ".failure");
  check(await page.inputValue("#prompt") === "/nosuch", "a refused line is lost");
  await page.fill("#prompt", "");

  // The model.
  await page.click("#model");
  await page.locator("#dialog-body input").fill("thinker");
  await page.locator("#dialog-body .list button").first().click();
  await see("fake/thinker", "#model");
  await page.selectOption("#effort", "high");
  await keep("model");

  // A question of evaluated code.
  await say(`eval: ${JSON.stringify({ run: 'nc.print("said", nc.ask("Go on?", choices = {"Yes", "No"}))' })}`);
  await see("Go on?", "#questions");
  await page.locator("#questions button", { hasText: "Yes" }).click();
  await see("said Yes");

  // A picture with a prompt.
  await page.setInputFiles("#file", { name: "dot.png", mimeType: "image/png", buffer: Buffer.from("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg==", "base64") });
  await page.locator("#pictures img").waitFor();
  await say("what is this");
  await see("heard: what is this");

  // A second session, and back to the first.
  const first = await page.locator("#title").textContent();
  await page.click("#new");
  await page.locator("#dialog-body input").fill("/nowhere at all");
  await page.locator("#dialog-body button").click();
  await see("cwd must be", "#dialog-body .failure");
  await page.locator("#dialog-body input").fill("/tmp");
  await page.locator("#dialog-body button").click();
  // The first one's folder is below it.
  await see(/^\/tmp$/, "#folder");
  await say("in the second");
  await see("heard: in the second");
  await page.locator("#sessions button", { hasText: first }).click();
  await see("heard: what is this");
  check(await page.locator("#log", { hasText: "in the second" }).count() === 0, "two sessions are mixed");

  // It is all there again after a reload, by what the browser kept.
  await page.goto(page.url());
  await see("heard: what is this");

  await page.click("#remote");
  await see("Turn on", "#dialog-body");
  await keep("remote-off");
  await page.click("#dialog-close");
  await page.click("#cells");
  await see("Refuses risky shell commands", "#dialog-body");
  await page.click("#dialog-close");

  await page.setViewportSize({ width: 390, height: 780 });
  await page.click("#menu");
  await page.locator("#sessions button").first().waitFor();
  await keep("phone-sessions");
  await page.locator("#sessions button", { hasText: first }).click();
  check(await page.evaluate(() => document.documentElement.scrollWidth) <= 390, "a phone has to scroll sideways");
  await keep("phone");

  check(!wrong.length, `the page complained: ${wrong.join("; ")}`);
  await browser.close();
}

main().catch(async (error) => {
  console.error(error.message);
  console.error(await shown?.locator("body").innerText().catch(() => ""));
  process.exit(1);
});
