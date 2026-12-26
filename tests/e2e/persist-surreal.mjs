// End-to-end: the compiled pages keep their documents in SurrealDB when the address says so (?store=surreal), from a real browser, over HTTP, into the real engine (the embedded engine of the
// Node package of SurrealDB, behind the shim of fsharp-wasm-core: tools/surreal).  What is checked: the document is in the database and not in the browser's storage, a reload takes it from
// there, a wrong token is told and nothing is written over what could not be read, and the workbench keeps its tree and the plan of a book there too.
//   bash build/build.sh && node tests/e2e/persist-surreal.mjs          (the shim is taken from a checkout of fsharp-wasm-core: FSHARP_WASM_CORE_DIR, or the one beside)
import { fileURLToPath } from 'node:url';
import { spawn, execSync } from 'node:child_process';
import { existsSync } from 'node:fs';
import { serve, launch, checker } from '@fsharp-wasm/runtime/testing';

const shimDir = `${process.env.FSHARP_WASM_CORE_DIR ?? fileURLToPath(new URL('../../../fsharp-wasm-core', import.meta.url))}/tools/surreal/`;
if (!existsSync(`${shimDir}node_modules/surrealdb`)) execSync('npm install --no-audit --no-fund', { cwd: shimDir, stdio: 'ignore' });
const PORT = 8171, TOKEN = 'e2e-token', NS = 'e2e', DB = 'accounting';
const shim = spawn('node', ['shim.mjs', String(PORT)], { cwd: shimDir, env: { ...process.env, SURREAL_TOKEN: TOKEN }, stdio: ['ignore', 'pipe', 'inherit'] });
await new Promise((resolve) => shim.stdout.on('data', (d) => { if (String(d).includes('surreal shim on')) resolve(); }));

const sql = async (statement) => {
  const res = await fetch(`http://127.0.0.1:${PORT}/sql`, { method: 'POST', headers: { authorization: `Bearer ${TOKEN}`, 'surreal-ns': NS, 'surreal-db': DB, accept: 'application/json' }, body: `DEFINE TABLE IF NOT EXISTS doc; ${statement}` });
  return (await res.json())[1].result;
};

const { server, base } = await serve(fileURLToPath(new URL('../..', import.meta.url)));
const { check, failures } = checker();
const { browser, page, errors } = await launch();
const query = (token = TOKEN) => `?store=surreal&surreal=http://127.0.0.1:${PORT}&ns=${NS}&db=${DB}&token=${token}`;

try {
  await page.setViewportSize({ width: 1400, height: 1500 });
  const open = async (path, token) => {
    await page.goto(`${base}/web/${path}${query(token)}`);
    await page.waitForFunction(() => window.__module?.exports?.lines || window.__module?.exports?.projects, null, { timeout: 60000 });
    await page.waitForTimeout(900);
  };
  const ex = (name, ...args) => page.evaluate(([n, a]) => window.__module.exports[n](...a), [name, args]);
  const box = () => page.locator('#gfx').boundingBox();
  const at = async (x, y) => { const b = await box(); return [b.x + x, b.y + y]; };
  const press = async (key, times = 1) => { for (let i = 0; i < times; i++) { await page.keyboard.press(key); await page.waitForTimeout(60); } };
  const GRID_X = 16, GRID_Y = 224, HEAD_W = 240, HEAD_H = 32, ROW_H = 28, COL_W = 136;
  const cell = async (r, c) => at(GRID_X + HEAD_W + c * COL_W + COL_W / 2, GRID_Y + HEAD_H + r * ROW_H + ROW_H / 2);
  const writeGridCell = async (text) => {
    await page.mouse.click(...(await at(16 + 64 + 100, 98 + 17))); await page.waitForTimeout(250);                    // the Budget measure
    const b = await box();
    await page.mouse.click(...(await at(b.width - 150, 98 + 17))); await page.waitForTimeout(250);                    // Open all
    await page.mouse.click(...(await cell(3, 3))); await page.waitForTimeout(150);
    await page.keyboard.type(text); await press('Enter');
  };
  const browserKeys = () => page.evaluate(() => Object.keys(localStorage));

  // ── the single page
  await open('index.html');
  check('the database is empty and so is the storage of the browser', (await sql('SELECT key FROM doc')).length === 0 && (await browserKeys()).length === 0);
  await writeGridCell('900');
  check('a cell is written: one step', (await ex('planLogged')) === 1 && (await ex('planCells')) === 1);
  await page.waitForTimeout(2000);
  const rows = await sql('SELECT key, text FROM doc');
  check('the plan is a document of the database, under the key of the page', rows.length === 1 && rows[0].key === 'accounting/plan', JSON.stringify(rows.map((r) => r.key)));
  const doc = JSON.parse(rows[0]?.text ?? 'null');
  check('a versioned document of one step', doc?.kind === 'accounting.plan' && doc.version === 1 && doc.body.steps.length === 1);
  check('and nothing is in the storage of the browser', (await browserKeys()).length === 0, JSON.stringify(await browserKeys()));
  await open('index.html');
  check('a reload takes the plan from the database', (await ex('planCells')) === 1 && (await ex('planLogged')) === 1 && (await ex('notice')) === 0);
  check('and writes nothing back', (await ex('planWrites')) === 0);

  // ── a token that is wrong: told, and nothing is written over what could not be read
  await open('index.html', 'wrong');
  check('with a wrong token the page says so in its status line', (await ex('notice')) > 0, String(await ex('notice')));
  await writeGridCell('5');
  await page.waitForTimeout(2000);
  check('and does not write over the document that it could not read', (await ex('planWrites')) === 0 && JSON.parse((await sql('SELECT text FROM doc WHERE key = "accounting/plan"'))[0].text).body.steps.length === 1);

  // ── the workbench
  await open('workbench.html');
  const click = async (kind, n) => {
    const x = await ex('probeX', kind, n);
    if (x < 0) throw new Error(`nothing to click: ${kind} ${n}`);
    await page.mouse.click(...(await at(x, await ex('probeY', kind, n)))); await page.waitForTimeout(250);
  };
  const command = async (q) => { await page.keyboard.press('Control+k'); await page.waitForTimeout(150); await page.keyboard.type(q); await press('Enter'); await page.waitForTimeout(150); };
  await click(0, 2);
  await command('measure budget'); await command('open every');
  const b = await box();
  await page.mouse.click(...(await at(b.width - 260, 420))); await page.waitForTimeout(150);
  await press('ArrowUp', 12); await press('ArrowLeft', 12); await press('ArrowDown', 3); await press('ArrowRight', 3);
  await page.keyboard.type('77'); await press('Enter');
  check('the workbench: a book is open and a cell of its plan is written', (await ex('booksOpen')) === 1 && (await ex('activePlanCells')) === 1);
  await page.waitForTimeout(2000);
  const keys = (await sql('SELECT key FROM doc')).map((r) => r.key).sort();
  check('the arrangement and the plan of the book are documents of the database', keys.includes('accounting-workbench/workbench') && keys.some((k) => k.startsWith('accounting-workbench/plan/')), JSON.stringify(keys));
  await open('workbench.html');
  check('a reload: the book is open and its plan is back', (await ex('booksOpen')) === 1 && (await ex('activePlanCells')) === 1 && (await ex('notice')) === 0);
  check('no errors in the page console that are not the refused token', errors.every((e) => /401|Failed to load resource|authentication/i.test(e)), errors.join(' | '));
} finally { await browser.close(); server.close(); shim.kill(); }
const failed = failures();
console.log(failed ? `\n${failed} check(s) failed` : '');
process.exit(failed ? 1 : 0);
