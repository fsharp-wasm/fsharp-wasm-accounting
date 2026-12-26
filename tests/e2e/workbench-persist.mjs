// End-to-end: the accounting workbench is kept in the browser: the tree and its names, the books that are open and the one on show, and the plan of each book.  A reload brings it all back,
// a book that was closed gets its plan back when it is opened again, a project that is deleted takes its plan with it, and what cannot be read is told, kept and not written over.
//   bash build/build.sh workbench && node tests/e2e/workbench-persist.mjs
import { fileURLToPath } from 'node:url';
import { serve, launch, checker } from '../../lib/runtime/tests/e2e/lib.mjs';

const { server, base } = await serve(fileURLToPath(new URL('../..', import.meta.url)));
const { check, failures } = checker();
const { browser, page, errors } = await launch();

const TREE = 0, TOOL = 1, TAB = 2, CLOSE = 3, CONFIRM = 4;
const NEW_PROJECT = 0, DELETE = 3;

try {
  await page.setViewportSize({ width: 1400, height: 900 });
  const open = async () => {
    await page.goto(`${base}/web/workbench.html`);
    await page.waitForFunction(() => window.__module?.exports?.projects, null, { timeout: 60000 });
    await page.waitForTimeout(700);
  };
  const ex = (name, ...args) => page.evaluate(([n, a]) => window.__module.exports[n](...a), [name, args]);
  const box = () => page.locator('#gfx').boundingBox();
  const where = async (kind, n) => {
    const x = await ex('probeX', kind, n);
    if (x < 0) return null;
    const b = await box();
    return [b.x + x, b.y + (await ex('probeY', kind, n))];
  };
  const click = async (kind, n) => {
    const p = await where(kind, n);
    if (!p) throw new Error(`nothing to click: kind ${kind}, n ${n}`);
    await page.mouse.click(p[0], p[1]);
    await page.waitForTimeout(250);
  };
  const press = async (key, times = 1) => { for (let i = 0; i < times; i++) { await page.keyboard.press(key); await page.waitForTimeout(60); } };
  const stored = (key) => page.evaluate((k) => localStorage.getItem(k), key);
  const keys = async () => (await page.evaluate(() => Object.keys(localStorage))).sort();
  const command = async (query) => { await page.keyboard.press('Control+k'); await page.waitForTimeout(150); await page.keyboard.type(query); await press('Enter'); await page.waitForTimeout(150); };
  // the ledger on show on the Budget measure with every row open, a leaf cell of the plan written: the focus is put in the ledger by a click on its page, the selection walks to the first cell and down
  const writeCell = async (text) => {
    await command('measure budget');
    await command('open every');
    const b = await box();
    await page.mouse.click(b.x + b.width - 260, b.y + 420);
    await page.waitForTimeout(150);
    await press('ArrowUp', 12); await press('ArrowLeft', 12);
    await press('ArrowDown', 3); await press('ArrowRight', 3);
    await page.keyboard.type(text); await press('Enter');
    await page.waitForTimeout(150);
  };

  await open();
  check('nothing is kept before anything is done', (await keys()).length === 0 && (await ex('keepWrites')) === 0);
  await click(TREE, 2);                                           // Acme GmbH: a project: its book opens
  check('a project opens its book', (await ex('booksOpen')) === 1);
  await writeCell('900');
  check('a cell of the plan is written', (await ex('activePlanCells')) === 1 && (await ex('activeLogged')) === 1, `${await ex('activePlanCells')} cells, ${await ex('activeLogged')} steps`);
  await click(TREE, 3);                                           // a second project
  await writeCell('250');
  check('and one of the second book', (await ex('booksOpen')) === 2 && (await ex('activePlanCells')) === 1);
  await click(TOOL, NEW_PROJECT);                                 // a new project, named by what is typed
  await page.keyboard.type('Zeta Holding'); await press('Enter');
  const projects = await ex('projects');
  await page.waitForTimeout(1500);
  const ks = await keys();
  check('the arrangement and the plan of each book that was written to are kept, as documents of their own', ks.includes('accounting-workbench/workbench') && ks.filter((k) => k.startsWith('accounting-workbench/plan/')).length === 2, JSON.stringify(ks));
  const arrangement = JSON.parse(await stored('accounting-workbench/workbench') ?? 'null');
  check('the arrangement is a versioned document of the tree and its books', arrangement?.kind === 'accounting.workbench' && arrangement.version === 1 && arrangement.body.entries.some((e) => e.name === 'Zeta Holding') && arrangement.body.books.length === 3, JSON.stringify(arrangement?.body?.books));

  await open();
  check('after a reload: the new project is in the tree, the three books are open, and the one on show is the new one', (await ex('projects')) === projects && (await ex('booksOpen')) === 3 && (await ex('activeBook')) === 2, `${await ex('projects')} projects, ${await ex('booksOpen')} books, on show ${await ex('activeBook')}`);
  check('opening what was kept is no change: nothing is written', (await ex('keepWrites')) === 0 && (await ex('notice')) === 0);
  await click(TAB, 0);
  await page.waitForTimeout(200);
  check('the plan of the first book is back', (await ex('activePlanCells')) === 1 && (await ex('activeLogged')) === 1);
  await click(TAB, 1);
  await page.waitForTimeout(200);
  check('and that of the second', (await ex('activePlanCells')) === 1 && (await ex('activeLogged')) === 1);

  // a book that is closed keeps its plan, and gets it back when it is opened again
  await click(CLOSE, 1);
  await page.waitForTimeout(300);
  check('a book is closed', (await ex('booksOpen')) === 2);
  await click(TREE, 3);
  await page.waitForTimeout(500);
  check('and opened again from the tree: its plan is what was kept, not the ledger as it started', (await ex('booksOpen')) === 3 && (await ex('activePlanCells')) === 1, `${await ex('booksOpen')} books, ${await ex('activePlanCells')} cells`);

  // a project that is deleted takes its saved plan with it
  const before = (await keys()).filter((k) => k.startsWith('accounting-workbench/plan/')).length;
  await click(TREE, 3);
  await click(TOOL, DELETE);
  await click(CONFIRM, 0);
  await page.waitForTimeout(1500);
  const after = (await keys()).filter((k) => k.startsWith('accounting-workbench/plan/')).length;
  check('a project that is deleted: its saved plan is gone with it', before === 2 && after === 1, `${before} -> ${after}`);

  // what cannot be read is told, kept, and not written over
  await page.evaluate(() => localStorage.setItem('accounting-workbench/workbench', JSON.stringify({ kind: 'accounting.workbench', version: 7, body: {} })));
  await open();
  check('a workbench of a newer version is told in the status bar', (await ex('notice')) > 0 && (await ex('booksOpen')) === 0);
  check('and kept under another key', (await stored('accounting-workbench/workbench.refused')) !== null);
  check('no errors in the page console', errors.length === 0, errors.join(' | '));
} finally { await browser.close(); server.close(); }
const failed = failures();
console.log(failed ? `\n${failed} check(s) failed` : '');
process.exit(failed ? 1 : 0);
