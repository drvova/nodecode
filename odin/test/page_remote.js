// A browser elsewhere: page_remote.js ADDRESS. It asks to be let in, prints the
// code its page shows, and once it is allowed talks to the organism. It says
// "in" then, and ends when the machine has put it out again.
let chromium;
try {
  ({ chromium } = require("playwright"));
} catch {
  process.exit(77);
}

let shown;

async function main() {
  // The certificate is the test's own, and the address is this machine.
  const browser = await chromium.launch();
  const context = await browser.newContext({ ignoreHTTPSErrors: true, viewport: { width: 390, height: 780 }, deviceScaleFactor: 2 });
  const page = await context.newPage();
  const keep = (name) => process.env.PAGE_PICTURES && page.screenshot({ path: `${process.env.PAGE_PICTURES}/${name}.png` });
  shown = page;
  page.setDefaultTimeout(15000);
  await page.goto(process.argv[2]);
  await page.click("#ask");
  await page.locator("#code:visible").waitFor();
  await keep("asking");
  console.log(await page.locator("#code").textContent());

  await page.waitForURL("**/web/");
  await page.locator("#prompt:enabled").waitFor();
  await page.click("#menu");
  await page.click("#new");
  await page.locator("#dialog-body input").fill("/tmp");
  await page.locator("#dialog-body button").click();
  // It is modal until the session is there, which fill does not mind.
  await page.locator("#dialog").waitFor({ state: "hidden" });
  await page.fill("#prompt", "from afar");
  await page.press("#prompt", "Enter");
  await page.locator("#log", { hasText: "heard: from afar" }).waitFor();

  await page.click("#menu");
  await page.click("#remote");
  await page.locator(".qr").waitFor();
  await keep("remote-on");
  console.log("in");

  await page.waitForURL("**/_link/pair");
  await browser.close();
}

main().catch(async (error) => {
  console.error(error.message);
  console.error(await shown?.locator("body").innerText().then((text) => text.slice(0, 2000), () => ""));
  process.exit(1);
});
