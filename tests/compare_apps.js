// Opens the same saved inputs file in both apps and checks that every number, message, and download on screen is the same.
// Author: Peter Thompson
// Start Shiny on port 7788 and Streamlit on port 7789, then run: node tests/compare_apps.js [first case] [last case] [Shiny port] [Streamlit port]
const { chromium } = require(process.env.PLAYWRIGHT || 'playwright');
const fs = require('fs'), assert = require('assert');
const cases = Object.entries(JSON.parse(fs.readFileSync('shared/app_cases.json', 'utf8')).cases).slice(+(process.argv[2] || 1) - 1, +(process.argv[3] || 99));
const [R_PORT, PY_PORT] = [process.argv[4] || 7788, process.argv[5] || 7789];
const TABS = ['Recommended Prices', 'Your Prices', 'Test a Promotion'];
(async () => {
  const browser = await chromium.launch({ args: ['--no-proxy-server'] });
  const open = async (url, busy, tab, save) => { const page = await browser.newPage({ viewport: { width: 1360, height: 1400 } }); await page.goto(url); await page.waitForSelector('.plan-table', { timeout: 60000 });
    const settle = async () => { await page.waitForTimeout(1500); await page.waitForFunction(busy, null, { timeout: 60000 }); await page.waitForTimeout(700); await page.waitForFunction(busy, null, { timeout: 60000 }); }; await settle();
    return { page, settle, show: async name => { await tab(page, name); await page.waitForTimeout(500); }, download: async sel => { const [d] = await Promise.all([page.waitForEvent('download'), save(page, sel).click()]); return fs.readFileSync(await d.path(), 'utf8'); } }; };
  const button = (page, name) => page.locator('a, button').filter({ hasText: new RegExp('^\\s*' + name.replace(/[()]/g, '\\$&') + '\\s*$') }).locator('visible=true').first();
  const shiny = await open(`http://127.0.0.1:${R_PORT}/`, () => !document.documentElement.classList.contains('shiny-busy'), (p, n) => p.locator('.nav-link', { hasText: n }).first().click(), button);
  const streamlit = await open(`http://127.0.0.1:${PY_PORT}/`, () => !document.querySelector('[data-testid=stStatusWidget],[data-testid=stSpinner],[data-stale=true]'), (p, n) => p.getByRole('tab', { name: n }).click(), button);
  // Everything the visible page shows: result boxes, messages, tables, hints, and the split of a promotion's volume.
  const shown = page => page.evaluate(() => { const seen = e => e.checkVisibility() && !e.closest('.sidebar,[data-testid=stSidebar]'), clean = e => e.innerText.replace(/\s+/g, ' ').trim();
    return [...document.querySelectorAll('.result, .note, .plan-table tr, .hint, .split-key > div, .bar-name, .bar-value, h2, h3')].filter(seen).map(clean).filter(Boolean); });
  const asData = csv => csv.trim().split('\n').map(r => r.split(',').map(v => { v = v.replace(/"/g, ''); return v !== '' && !isNaN(v) ? +v : v; }));
  let compared = 0;
  for (const [name, c] of cases) {
    const files = [];
    for (const app of [shiny, streamlit]) { await app.page.setInputFiles('input[type=file]', { name: `${name}.json`, mimeType: 'application/json', buffer: Buffer.from(c.inputs) }); await app.settle(); }
    // Wait until both pages have caught up with the new inputs: the headline must be the answer that R saved for this case.
    const sum = v => v.reduce((a, b) => a + b, 0), usd = v => { const r = Math.round(Math.abs(v)); return (r ? (v > 0 ? '+' : '-') : '') + '$' + r.toLocaleString('en-US'); };
    const now = c.profit_now;
    const wanted = { 'Recommended Prices': c.no_plan ? c.no_plan : `Expected Profit Gain ${usd(sum(c.profit) - now)} `, 'Your Prices': `Profit ${usd(sum(c.own_profit) - now)} `, 'Test a Promotion': `Category Profit ${usd(c.promotion[5])} ` };
    for (const tab of TABS) { let text; for (let tries = 0; tries < 40; tries++) { text = []; for (const app of [shiny, streamlit]) { await app.show(tab); text.push(await shown(app.page)); }
        if (text.every(t => t.some(v => v.includes(wanted[tab]))) && JSON.stringify(text[0]) === JSON.stringify(text[1])) break; await streamlit.page.waitForTimeout(1000); }
      for (const t of text) assert(t.some(v => v.includes(wanted[tab])), `${name}, ${tab}: expected "${wanted[tab]}" but found ${JSON.stringify(t.slice(0, 4))}`);
      assert.deepStrictEqual(text[1], text[0], `${name}, ${tab}`); compared += text[0].length;
      const link = { 'Recommended Prices': c.no_plan ? null : 'Download Plan (CSV)', 'Your Prices': 'Download Your Prices (CSV)' }[tab];
      if (link) assert.deepStrictEqual(asData(await streamlit.download(link)), asData(await shiny.download(link)), `${name}, ${link}`); }
    if (['start', 'mixed'].includes(name)) { let text; for (const app of [shiny, streamlit]) { await app.show('What Matters Most'); await button(app.page, 'Compare Assumptions').click(); }
      for (let tries = 0; tries < 240; tries++) { text = [await shown(shiny.page), await shown(streamlit.page)]; if (text.every(t => t.length > 20)) break; await streamlit.page.waitForTimeout(1000); }
      assert(text[0].length > 20, `${name}: no comparison of assumptions`); assert.deepStrictEqual(text[1], text[0], `${name}, What Matters Most`); compared += text[0].length; }
    for (const app of [shiny, streamlit]) files.push(await app.download('Save Inputs'));
    const tidy = f => { const v = JSON.parse(f); v.hold = [].concat(v.hold); return v; };
    assert.deepStrictEqual(tidy(files[1]), tidy(files[0]), `${name}, saved inputs`); assert.deepStrictEqual(tidy(files[1]), tidy(c.inputs), `${name}, saved inputs changed on the way`);
    // A file saved by Streamlit must open in Shiny too.
    await shiny.page.setInputFiles('input[type=file]', { name: 'from_streamlit.json', mimeType: 'application/json', buffer: Buffer.from(files[1]) }); await shiny.settle();
    assert.deepStrictEqual(tidy(await shiny.download('Save Inputs')), tidy(files[1]), `${name}, Streamlit file opened in Shiny`);
    console.log('same  ' + name);
  }
  await browser.close(); console.log(`both apps show the same ${compared} results for ${cases.length} inputs files`);
})().catch(e => { console.error('FAILED', e.message.slice(0, 3000)); process.exit(1); });
