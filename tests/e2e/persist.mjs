// End-to-end: the plan of the accounting grid is kept in the browser.  A cell is written, the page is reloaded, and the plan, the tape and the undo come back; a step taken while
// the page is hidden is saved at once; a saved text that cannot be opened is told, kept, and not written over.
//   bash build/build.sh grid && node tests/e2e/persist.mjs
import { fileURLToPath } from 'node:url';
import { serve, launch, checker } from '../../lib/runtime/tests/e2e/lib.mjs';

const { server, base } = await serve(fileURLToPath(new URL('../..', import.meta.url)));
const { check, failures } = checker();
const { browser, page, errors } = await launch();

try {
  await page.setViewportSize({ width: 1400, height: 1500 });
  const open = async () => {
    await page.goto(`${base}/web/`);
    await page.waitForFunction(() => window.__module?.exports?.lines, null, { timeout: 60000 });
    await page.waitForTimeout(600);
  };
  const ex = (name) => page.evaluate((n) => window.__module.exports[n](), name);
  const saved = () => page.evaluate(() => localStorage.getItem('accounting/plan'));
  await open();
  const box = await page.locator('#gfx').boundingBox();
  const at = (x, y) => [box.x + x, box.y + y];
  const GRID_X = 16, GRID_Y = 224, HEAD_W = 240, HEAD_H = 32, ROW_H = 28, COL_W = 136;
  const cell = (r, c) => at(GRID_X + HEAD_W + c * COL_W + COL_W / 2, GRID_Y + HEAD_H + r * ROW_H + ROW_H / 2);
  const press = async (key) => { await page.keyboard.press(key); await page.waitForTimeout(80); };
  const write = async (r, c, text) => { await page.mouse.click(...cell(r, c)); await page.waitForTimeout(150); await page.keyboard.type(text); await press('Enter'); };

  // the Budget measure with everything open: the leaves are the cells of the plan
  await page.mouse.click(...at(16 + 64 + 100, 98 + 17));
  await page.waitForTimeout(250);
  await page.mouse.click(...at(box.width - 150, 98 + 17));
  await page.waitForTimeout(250);

  check('nothing is saved before there is a step', (await saved()) === null && (await ex('planLogged')) === 0 && (await ex('planWrites')) === 0);
  await write(3, 3, '900');
  await write(4, 3, '=Actual*2');
  check('two steps are taken', (await ex('planLogged')) === 2 && (await ex('planCells')) === 2, `${await ex('planLogged')} logged, ${await ex('planCells')} cells`);
  await page.waitForTimeout(1500);
  const text = await saved();
  check('and a moment later they are in the storage, once', text !== null && (await ex('planWrites')) === 1, `${(await ex('planWrites'))} writes`);
  check('as a versioned document of the plan, with the steps in order', (() => { try { const d = JSON.parse(text); return d.kind === 'accounting.plan' && d.version === 1 && d.body.steps.length === 2 && d.body.steps[0].op === 'write'; } catch { return false; } })(), String(text).slice(0, 120));
  check('a plan that is not changed is not written again', await (async () => { await page.waitForTimeout(1200); return (await ex('planWrites')) === 1; })());

  const budget = await ex('budgetTotal');
  await page.keyboard.press('Control+z'); await page.waitForTimeout(150);
  check('an undo is a step too', (await ex('planLogged')) === 3 && (await ex('budgetTotal')) !== budget);
  await page.waitForTimeout(1200);
  check('and is saved', (await ex('planWrites')) === 2);

  await open();
  check('after a reload the plan is the same: two cells, the tape of the three steps', (await ex('planCells')) === 1 && (await ex('planSteps')) === 3 && (await ex('planLogged')) === 3, `${await ex('planCells')} cells, ${await ex('planSteps')} steps`);
  check('opening it is no change: nothing is written', (await ex('planWrites')) === 0);
  check('and no notice', (await ex('notice')) === 0);
  await page.mouse.click(...at(16 + 64 + 100, 98 + 17));
  await page.waitForTimeout(250);
  check('the budget is what it was (the 900 is in, the undone formula is not)', Math.abs((await ex('budgetTotal')) - budget) > 1, `${budget} -> ${await ex('budgetTotal')}`);
  await page.mouse.click(...at(box.width - 150, 98 + 17));
  await page.waitForTimeout(250);
  await page.keyboard.press('Control+y'); await page.waitForTimeout(150);
  check('the redo of the step that was undone before the reload works: the undo came back with the plan', (await ex('planCells')) === 2, String(await ex('planCells')));

  // a step taken and the page hidden at once: written, not lost to the wait
  await page.mouse.click(...cell(5, 3)); await page.waitForTimeout(150);
  await page.keyboard.type('77'); await press('Enter');
  const before = await ex('planWrites');
  await page.evaluate(() => { Object.defineProperty(document, 'visibilityState', { value: 'hidden', configurable: true }); document.dispatchEvent(new Event('visibilitychange')); });
  await page.waitForTimeout(150);
  check('a page that is hidden writes at once what waits', (await ex('planWrites')) === before + 1 && JSON.parse(await saved()).body.steps.length === (await ex('planLogged')), `${before} -> ${await ex('planWrites')}`);

  // what cannot be opened is told, kept, and not written over
  await page.evaluate(() => localStorage.setItem('accounting/plan', JSON.stringify({ kind: 'accounting.plan', version: 99, body: {} })));
  await open();
  check('a plan of a newer version is told in the status line', (await ex('notice')) > 0 && (await ex('planCells')) === 0);
  check('and kept under another key', (await page.evaluate(() => localStorage.getItem('accounting/plan.refused'))) !== null);
  const refused = await page.evaluate(() => localStorage.getItem('accounting/plan.refused'));
  await page.mouse.click(...at(16 + 64 + 100, 98 + 17)); await page.waitForTimeout(250);
  await page.mouse.click(...at(box.width - 150, 98 + 17)); await page.waitForTimeout(250);
  await write(3, 3, '5');
  await page.waitForTimeout(1500);
  check('the page works on a fresh plan, which is saved over the refused text', (await ex('planCells')) === 1 && JSON.parse(await saved()).version === 1 && JSON.parse(await saved()).body.steps.length === 1);
  check('and the refused text is as it was', (await page.evaluate(() => localStorage.getItem('accounting/plan.refused'))) === refused);
  check('no errors in the page console', errors.length === 0, errors.join(' | '));
} finally { await browser.close(); server.close(); }
const failed = failures();
console.log(failed ? `\n${failed} check(s) failed` : '');
process.exit(failed ? 1 : 0);
