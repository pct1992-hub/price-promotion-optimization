// Browser test for the Shiny planner. Start the app on port 7788, then run: node tests/test_app.js
// Author: Peter Thompson
const { chromium } = require(process.env.PLAYWRIGHT || 'playwright');
const fs = require('fs'), assert = require('assert');
(async () => {
  const browser = await chromium.launch({ args: ['--no-proxy-server'] });
  const page = await browser.newPage({ viewport: { width: 1360, height: 900 } });
  const settle = async () => { await page.waitForTimeout(1200); await page.waitForFunction(() => !document.documentElement.classList.contains('shiny-busy'), null, { timeout: 60000 }); await page.waitForTimeout(500); };
  const tab = async name => { await page.locator('.nav-link', { hasText: name }).first().click(); await settle(); };
  const slide = async (id, v) => { await page.evaluate(([id, v]) => window.jQuery('#' + id).data('ionRangeSlider').update({ from: v }), [id, v]); await settle(); };
  const value = async (tabId, k) => (await page.locator(`#${tabId} .result-value`).nth(k).innerText()).trim();
  const text = async sel => (await page.locator(sel).count()) ? (await page.locator(sel).innerText()) : '';
  const save = async sel => { const [d] = await Promise.all([page.waitForEvent('download'), page.click(sel)]); return fs.readFileSync(await d.path(), 'utf8'); };
  const open = async name => { const b = page.locator('.accordion-button', { hasText: name }); if (await b.getAttribute('aria-expanded') !== 'true') { await b.click(); await page.waitForTimeout(500); } };
  const check = (name, ok) => { assert(ok, name); console.log('ok  ' + name); };

  await page.goto('http://127.0.0.1:7788/'); await page.waitForSelector('.plan-table', { timeout: 60000 }); await settle();
  check('starting gain is $27 with a range of $17 to $37', await value('plan', 0) === '+$27' && await value('plan', 1) === '$17 to $37');
  check('nothing is marked as changed at the start', await text('#changed') === '');
  const start = await save('#save_inputs'); const plan = await save('#save_plan');
  check('the plan downloads with 11 items', plan.trim().split('\n').length === 12 && plan.includes('"Dominick\'s 128 oz",3.79,4.15'));

  await slide('max_change', 5); check('says when no plan meets the limits', (await text('#plan')).includes('No plan meets these limits')); await slide('max_change', 10);
  await open('Promotions'); await page.click('input[name=promo_prices][value=percent]'); await settle();
  check('same percent off gives $116', await value('plan', 0) === '+$116'); check('a changed assumption is labeled', (await text('#changed')).includes('same percent off'));
  await open('Costs and Supplier Support'); await slide('supplier_share', 50); check('supplier share is labeled', (await text('#changed')).includes('Supplier pays 50%'));
  const mine = await save('#save_inputs'), gain = await value('plan', 0);

  await page.click('#reset'); await settle(); check('reset returns to the start', await value('plan', 0) === '+$27' && await text('#changed') === '' && await save('#save_inputs') === start);
  const upload = async s => { await page.setInputFiles('#load_inputs', { name: 'inputs.json', mimeType: 'application/json', buffer: Buffer.from(s) }); await settle(); await page.waitForTimeout(800); };
  await upload(mine); check('saved inputs load back exactly', await save('#save_inputs') === mine && await value('plan', 0) === gain);
  await upload('{"tool":"something else"}'); check('a wrong file is refused and changes nothing', (await page.locator('.shiny-notification-error').innerText()).includes("isn't an inputs file") && await save('#save_inputs') === mine);
  await page.click('#reset'); await settle();

  for (const goal of ['sales', 'volume']) { await page.click(`input[name=goal][value=${goal}]`); await settle(); const rows = await text('#plan'); check(`the ${goal} goal finds a plan`, rows.includes('Best Plan Within Your Limits')); console.log('    ', await value('plan', 0), await value('plan', 3), await value('plan', 4)); }
  await page.click('#reset'); await settle();

  await tab('Your Prices'); await page.fill('#price2', '6'); await settle(); check('warns when a price is outside the data', (await text('#own')).includes('$6.00 is outside the regular prices'));
  await page.click('#use_plan'); await settle(); check('recommended prices carry over', await value('own', 0) === '+$27' && await page.inputValue('#price11') === '4.15' && !(await text('#own')).includes('break a price rule'));
  await tab('Test a Promotion'); await page.evaluate(() => document.querySelector('#promo_item').selectize.setValue('9')); await settle();
  check('Florida Gold never breaks even', await value('promo', 1) === 'Over 100%' && await value('promo', 3) === 'None');
  await page.evaluate(() => document.querySelector('#promo_item').selectize.setValue('3')); await settle();
  const top = await page.evaluate(() => window.jQuery('#promo_cut').data('ionRangeSlider').options.max); check(`the discount stops at the deepest cut seen (${top}% for Florida's Natural)`, top < 50);
  await browser.close(); console.log('all app tests passed');
})().catch(e => { console.error('FAILED', e.message); process.exit(1); });
