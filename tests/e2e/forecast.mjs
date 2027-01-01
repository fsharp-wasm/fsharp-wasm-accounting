// End-to-end: the forecast, compiled from F# to WasmGC (dist/ForecastApp.wasm), on a phone in a real Chromium.  It draws everything on one canvas, so it is tapped at canvas
// coordinates (a finger's targets are large), and what it holds is read from what the module exports.
//   bash build/build.sh forecast && node tests/e2e/forecast.mjs          CHROMIUM=<path> to use another browser, FORECAST_SHOTS=<dir> for screenshots
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { chromium, devices } from 'playwright';
import { serve, checker } from '@fsharp-wasm/runtime/testing';

const { server, base } = await serve(fileURLToPath(new URL('../..', import.meta.url)));
const { check, failures } = checker();
const browser = await chromium.launch({ executablePath: process.env.CHROMIUM });
const page = await (await browser.newContext({ ...devices['iPhone 13'] })).newPage();
const errors = [];
page.on('pageerror', (e) => errors.push(e.message));
const shots = process.env.FORECAST_SHOTS ?? '';

try {
  await page.goto(`${base}/web/forecast.html`);
  await page.waitForFunction(() => window.__module?.exports?.made, null, { timeout: 60000 });
  await page.waitForTimeout(600);
  const ex = (name) => page.evaluate((n) => Number(window.__module.exports[n]()), name);
  const canvas = await page.locator('#gfx').boundingBox();
  const tap = async (x, y, name) => {
    await page.touchscreen.tap(canvas.x + x, canvas.y + y);
    await page.waitForTimeout(400);
    if (shots && name) await page.screenshot({ path: `${shots}/forecast-${name}.png` });
  };
  const height = await page.evaluate(() => document.documentElement.scrollHeight - window.innerHeight);
  check('the page fits the screen and does not scroll', height <= 0, String(height));
  if (shots) await page.screenshot({ path: `${shots}/forecast-start.png` });

  await tap(195, 492, 'table');
  check('a forecast is made', (await ex('made')) === 1);
  check('it starts with the three years', (await ex('colsShown')) === 3, String(await ex('colsShown')));
  check('and its balance sheet balances', (await ex('problems')) === 0, String(await ex('problems')));

  await tap(144, 140, 'quarters');
  check('Quarters opens every year', (await ex('colsShown')) === 15, String(await ex('colsShown')));

  await tap(117, 84, 'scenarios');
  await tap(117, 221, 'slow');
  check('another scenario is chosen from the list', (await ex('scenario')) === 2, String(await ex('scenario')));
  check('and its cash runs out', (await ex('runsOut')) === 1);

  const bar = canvas.height - 29;                                        // the bar of tabs under the thumb
  await tap(117, bar, 'values');
  check('the key values are a tab', (await ex('onPage')) === 1, String(await ex('onPage')));
  await tap(351, bar, 'checks');
  check('and so are the checks', (await ex('onPage')) === 3, String(await ex('onPage')));

  // writing: open the drivers, open a number, type over it, and take it back
  await tap(39, bar);
  await tap(144, 140);                                                   // still Quarters: back to Years
  await tap(36, 140);
  const before = await ex('rowsShown');
  await tap(20, 340, 'drivers');
  check('the drivers open', (await ex('rowsShown')) > before, `${before} ${await ex('rowsShown')}`);
  await tap(330, 473, 'cell');
  check('a tap on a number opens it', (await ex('writing')) === 1);
  await page.keyboard.type('3');
  await page.keyboard.press('Enter');
  await page.waitForTimeout(500);
  if (shots) await page.screenshot({ path: `${shots}/forecast-written.png` });
  check('what is typed is taken, as one step', (await ex('steps')) === 1 && (await ex('writing')) === 0, `${await ex('steps')}`);
  await tap(208, 84, 'undone');                                          // the undo button
  check('and undo takes it back', (await ex('steps')) === 0, `${await ex('steps')}`);

  await tap(330, 473);
  await tap(308, 218, 'setup');                                          // the gear of the opened cell
  check('the gear of a cell sets up its row', (await ex('onPage')) === 2, String(await ex('onPage')));
  // the budget's life: sent for review and approved, then nothing is written until it is returned
  await tap(351, bar);
  await tap(195, 124, 'review');
  await tap(195, 124, 'approved');
  check('the forecast is reviewed and approved as the budget', (await ex('stage')) === 2 && (await ex('budget')) === 1, `${await ex('stage')}`);
  await tap(39, bar);
  await tap(330, 473, 'locked');
  await page.keyboard.type('9');
  await page.keyboard.press('Enter');
  await page.waitForTimeout(500);
  check('an approved budget is not written into', (await ex('steps')) === 0, `${await ex('steps')}`);
  await tap(39, bar);

  await tap(273, bar);
  await tap(140, 84, 'company');                                         // Set up > Company
  // the buttons stand at the end of the page: scrolled there, they are where they are whatever the form above holds
  await page.mouse.move(canvas.x + 195, canvas.y + 300);
  await page.mouse.wheel(0, 2000);
  await page.waitForTimeout(500);
  if (shots) await page.screenshot({ path: `${shots}/forecast-company-end.png` });
  const [download] = await Promise.all([page.waitForEvent('download', { timeout: 5000 }).catch(() => null), tap(195, 450)]);
  const csv = download ? readFileSync(await download.path(), 'utf8') : '';
  check('the forecast downloads as a spreadsheet', /^Row,Name in formulas,/.test(csv) && /,Revenue,/.test(csv), csv.slice(0, 80));

  // actuals come in as a file the person chooses, also into an approved budget
  await tap(195, bar, 'actuals-empty');
  const [chooser] = await Promise.all([page.waitForEvent('filechooser', { timeout: 5000 }).catch(() => null), tap(195, 122)]);
  await chooser?.setFiles({ name: 'actuals.csv', mimeType: 'text/csv', buffer: Buffer.from('row,month,value\nRent,2027-01,9999\nRent,2027-02,3200\n') });
  await page.waitForTimeout(800);
  if (shots) await page.screenshot({ path: `${shots}/forecast-actuals.png` });
  check('actuals are imported from a file', (await ex('actuals')) === 2 && (await ex('stage')) === 2, `${await ex('actuals')}`);

  await tap(39, bar);
  await tap(360, 140, 'variance');
  check('the table shows the difference to the budget', (await ex('comparing')) === 1);

  // what is written is kept by the browser: after a reload the forecast is there again, in its scenario
  await tap(39, bar);
  await page.waitForTimeout(1200);
  check('the forecast is written to the store', (await ex('writes')) > 0, String(await ex('writes')));
  await page.reload();
  await page.waitForFunction(() => window.__module?.exports?.made, null, { timeout: 60000 });
  await page.waitForTimeout(1200);
  check('and it is there again after a reload', (await ex('made')) === 1 && (await ex('scenario')) === 2 && (await ex('budget')) === 1 && (await ex('stage')) === 2, `${await ex('made')} ${await ex('scenario')} ${await ex('stage')}`);
  check('no error on the page', errors.length === 0, errors.join(' | '));
} finally {
  await browser.close();
  server.close();
}
process.exit(failures() ? 1 : 0);
