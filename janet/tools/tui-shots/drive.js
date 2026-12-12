// drive.js BIN HOME STEPS COLS ROWS -- run nodecode in a pty, paint it with
// xterm.js in headless Chromium, and screenshot it at each step.
// SPDX-License-Identifier: MIT
const pty = require('node-pty'); const { chromium } = require('playwright');
const fs = require('fs'); const path = require('path');
const [,, bin, home, stepsFile, cols0, rows0] = process.argv;
const cols = +cols0 || 132, rows = +rows0 || 40;
const steps = JSON.parse(fs.readFileSync(stepsFile, 'utf8'));
const nm = path.join(__dirname, 'node_modules/@xterm');
(async () => {
  const browser = await chromium.launch();
  const page = await browser.newPage({ viewport: { width: 1400, height: 1000 }, deviceScaleFactor: 2 });
  await page.setContent(`<html><head><style>${fs.readFileSync(nm + '/xterm/css/xterm.css')}
   body{margin:0;background:#0c0a09;padding:18px;display:inline-block}
   #win{border-radius:10px;overflow:hidden;box-shadow:0 10px 40px #000a;display:inline-block;background:#1c1917}
   #bar{height:28px;background:#292524;display:flex;align-items:center;padding-left:12px;gap:8px;font:12px -apple-system,sans-serif;color:#a8a29e}
   .d{width:12px;height:12px;border-radius:6px}#t{padding:8px}</style></head><body>
   <div id=win><div id=bar><span class=d style=background:#ff5f57></span><span class=d style=background:#febc2e></span><span class=d style=background:#28c840></span><span id=title style="margin-left:12px">nodecode</span></div><div id=t></div></div>
   <script>${fs.readFileSync(nm + '/xterm/lib/xterm.js')}</script>
   <script>${fs.readFileSync(nm + '/addon-unicode11/lib/addon-unicode11.js')}</script></body></html>`);
  await page.evaluate(([c, r]) => {
    window.term = new Terminal({ cols: c, rows: r, allowProposedApi: true, fontFamily: 'DejaVu Sans Mono, monospace', fontSize: 13,
      theme: { background: '#1c1917', foreground: '#e7e5e4' } });
    const u = new Unicode11Addon.Unicode11Addon(); term.loadAddon(u); term.unicode.activeVersion = '11';
    term.open(document.getElementById('t')); term.focus(); window.out = [];
    term.onData(d => window.out.push(d)); term.onTitleChange(t => document.getElementById('title').textContent = t);
  }, [cols, rows]);
  const env = { ...process.env, TERM: 'xterm-256color', COLORTERM: 'truecolor', NODECODE_HOME: home, NODECODE_UPDATE: 'off', NODECODE_MODELS_CATALOG_URL: '', LANG: 'C.UTF-8' };
  const p = pty.spawn(bin, [], { name: 'xterm-256color', cols, rows, cwd: process.env.WORKDIR || process.cwd(), env });
  let q = Promise.resolve();
  p.onData(d => { q = q.then(() => page.evaluate(x => new Promise(r => term.write(x, r)), d)).catch(() => {}); });
  const pump = setInterval(async () => { try { const o = await page.evaluate(() => window.out.splice(0)); for (const x of o) p.write(x); } catch {} }, 20);
  const sleep = ms => new Promise(r => setTimeout(r, ms));
  for (const s of steps) {
    if (s.wait) await sleep(s.wait);
    if (s.keys) for (const k of s.keys) { p.write(k); await sleep(s.gap || 40); }
    if (s.shot) { await sleep(s.settle || 400); await q; await (await page.$('#win')).screenshot({ path: path.join(process.env.SHOTS_OUT || path.join(__dirname, 'out'), s.shot + '.png') }); console.log('shot', s.shot);
      if (process.env.SHOTS_TEXT) { const t = await page.evaluate(() => { const b = term.buffer.active, o = []; for (let i = 0; i < term.rows; i++) o.push(b.getLine(b.viewportY + i).translateToString(true)); return o.join('\n'); });
        fs.writeFileSync(path.join(process.env.SHOTS_OUT || path.join(__dirname, 'out'), s.shot + '.txt'), t + '\n'); } }
  }
  clearInterval(pump); p.kill(); await browser.close(); process.exit(0);
})();
