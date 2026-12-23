// End-to-end: the accounting workbench (dist/AccountingWorkbench.wasm), the app shell with a tree of projects and the ledgers as tabs, runs in a real Chromium.  Everything is drawn on one
// canvas, so it is driven by pointer and key events at the places the module itself reports (`probeX`/`probeY`: the centre of the n-th tree row, tool, tab …), and what it holds is read from
// the counts it exports.
//   bash build/build.sh workbench && node tests/e2e/workbench.mjs
import { fileURLToPath } from 'node:url';
import { serve, launch, checker } from '../../lib/runtime/tests/e2e/lib.mjs';

const { server, base } = await serve(fileURLToPath(new URL('../..', import.meta.url)));
const { check, failures } = checker();
const { browser, page, errors } = await launch();
const shot = process.env.GRID_SHOTS ?? '';

// what `probeX`/`probeY` count
const TREE = 0, TOOL = 1, TAB = 2, CLOSE = 3, CONFIRM = 4, NAV = 5, NAME = 6, BACK = 7;
// the tools of the explorer, in the order of the toolbars
const NEW_PROJECT = 0, NEW_GROUP = 1, RENAME = 2, DELETE = 3, UP = 4, DOWN = 5, INDENT = 6, OUTDENT = 7;

try {
  await page.setViewportSize({ width: 1400, height: 900 });
  await page.goto(`${base}/web/workbench.html`);
  await page.waitForFunction(() => window.__module?.exports?.projects, null, { timeout: 60000 });
  await page.waitForTimeout(600);
  const ex = (name, ...args) => page.evaluate(([n, a]) => window.__module.exports[n](...a), [name, args]);
  const box = () => page.locator('#gfx').boundingBox();
  const at = async (x, y) => { const b = await box(); return [b.x + x, b.y + y]; };
  const where = async (kind, n) => {                                              // the centre of the n-th element of a kind, on the page
    const x = await ex('probeX', kind, n);
    return x < 0 ? null : at(x, await ex('probeY', kind, n));
  };
  const click = async (kind, n, dx = 0) => {
    const p = await where(kind, n);
    if (!p) throw new Error(`nothing to click: kind ${kind}, n ${n}`);
    await page.mouse.click(p[0] + dx, p[1]);
    await page.waitForTimeout(250);
  };
  const press = async (key) => { await page.keyboard.press(key); await page.waitForTimeout(100); };
  // a key the platform made a character of (an umlaut; @ with AltGr on a German keyboard), as the page hears it: Playwright's keyboard has the US layout only
  const typeChar = async (key, altGr = false) => {
    await page.evaluate(([k, a]) => document.getElementById('gfx').dispatchEvent(new KeyboardEvent('keydown', { key: k, ctrlKey: a, altKey: a, modifierAltGraph: a, bubbles: true, cancelable: true })), [key, altGr]);
    await page.waitForTimeout(100);
  };
  const type = async (text) => { await page.keyboard.type(text); await page.waitForTimeout(100); };
  const look = () => page.evaluate(() => {
    const c = document.getElementById('gfx');
    const d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data;
    const px = []; const colours = new Set();
    for (let i = 0; i < d.length; i += 4 * 17) { px.push(d[i], d[i + 1], d[i + 2]); colours.add((d[i] << 16) | (d[i + 1] << 8) | d[i + 2]); }
    return { px, colours: colours.size };
  });
  const state = async () => ({ projects: await ex('projects'), rows: await ex('rowsShown'), selected: await ex('selectedRow'), books: await ex('booksOpen'), active: await ex('activeBook'), lines: await ex('activeLines') });
  const name = async () => {                                                       // the name of the selected entry (a module cannot hand a string to its host: a unit at a time)
    let text = '';
    for (let i = 0, n = await ex('nameLength'); i < n; i++) text += String.fromCharCode(await ex('nameAt', i));
    return text;
  };
  const snap = async (name) => { if (shot) await page.screenshot({ path: `${shot}/${name}.png` }); };
  const tree = { holding: 0, gmbh: 1, ltd: 2, inc: 3, archive: 4, closed: 5 };       // the rows of the demo workspace, all groups open

  // ── a window of a desktop ──────────────────────────────────────────────────
  let s = await state();
  check('it starts with the demo workspace: 4 projects in 2 groups (6 rows), no book open', s.projects === 4 && s.rows === 6 && s.books === 0 && s.active === -1 && s.lines === -1, JSON.stringify(s));
  check('the page is painted', (await look()).colours > 8);
  check('the canvas fills the window under the bar of the site', (await box()).width >= 1399 && (await box()).height > 700, JSON.stringify(await box()));
  await snap('workbench-start');

  // a click on a project opens its book; the book is a ledger of its own size
  await click(TREE, tree.ltd);
  s = await state();
  check('a click on a project opens its book: 250 000 journal lines, the row is selected', s.books === 1 && s.active === 0 && s.lines === 250000 && s.selected === tree.ltd, JSON.stringify(s));
  await snap('workbench-book');
  await click(TREE, tree.inc);

  // the command palette: Ctrl+K, a search over what the workbench can do, Enter does it
  const measureBefore = await ex('activeMeasure');
  await page.keyboard.press('Control+k'); await page.waitForTimeout(150);
  check('Ctrl+K opens the command palette, which lists every command', (await ex('paletteOpen')) && (await ex('paletteHits')) > 20, String(await ex('paletteHits')));
  await type('measure budget');
  check('typing narrows the list to the one command', (await ex('paletteHits')) === 1, String(await ex('paletteHits')));
  await press('Enter');
  check('Enter does it and closes the palette: the ledger on show is on the Budget measure', !(await ex('paletteOpen')) && (await ex('activeMeasure')) === 1 && measureBefore !== 1, `${measureBefore} -> ${await ex('activeMeasure')}`);
  await page.keyboard.press('Control+k'); await page.waitForTimeout(100);
  await press('Escape');
  check('Escape closes it and does nothing', !(await ex('paletteOpen')) && (await ex('activeMeasure')) === 1);

  s = await state();
  check('a second project opens a second book, on show', s.books === 2 && s.active === 1 && s.lines === 120000, JSON.stringify(s));
  await click(TREE, tree.ltd);
  s = await state();
  check('a click on a project that is open shows its book, it does not make another', s.books === 2 && s.active === 0 && s.lines === 250000, JSON.stringify(s));
  await click(TAB, 1);
  s = await state();
  check('a click on a tab shows the book and selects its project in the tree', s.active === 1 && s.selected === tree.inc, JSON.stringify(s));
  await click(CLOSE, 1);
  s = await state();
  check('the close mark of a tab closes that book; the other is on show', s.books === 1 && s.active === 0 && s.lines === 250000, JSON.stringify(s));
  await click(CLOSE, 0);
  s = await state();
  check('the last book closed: the page says no book is open', s.books === 0 && s.active === -1 && s.lines === -1, JSON.stringify(s));

  // groups fold
  const caret = async () => page.mouse.click(...(await at(240, await ex('probeY', TREE, tree.holding))));   // the caret of the first row is at x = 240 of the canvas
  await caret();
  await page.waitForTimeout(250);
  check('the caret of a group folds it: its three projects go', (await ex('rowsShown')) === 3, String(await ex('rowsShown')));
  await caret();
  await page.waitForTimeout(250);
  check('and opens it again', (await ex('rowsShown')) === 6);

  // rename
  await click(TREE, tree.inc);
  check('the name of the selected entry', (await name()) === 'Acme Inc', await name());
  await click(TOOL, RENAME);
  check('the Rename tool starts a name: it holds the old one, and the field is on show', (await ex('renaming')) === 8 && (await where(NAME, 0)) !== null, String(await ex('renaming')));
  await press('Backspace');
  check('Backspace takes the whole of a selected name away', (await ex('renaming')) === 0, String(await ex('renaming')));
  await type('Acme Z'); await typeChar('ü'); await type('rich');
  check('what is typed goes into the name', (await ex('renaming')) === 11, String(await ex('renaming')));
  await typeChar('@', true);
  check('so does a character of AltGr (the @ of a German keyboard)', (await ex('renaming')) === 12, String(await ex('renaming')));
  await press('Backspace');
  // the name is a line of text with a caret: the arrows and Home move it, a character goes in at it, Ctrl and the arrows go by word
  await press('Home'); await press('ArrowRight');
  check('Home and the arrow move the caret in the name', (await ex('renameCaret')) === 1 && (await ex('renameAnchor')) === 1, `${await ex('renameCaret')} ${await ex('renameAnchor')}`);
  await type('x');
  check('a character goes in at the caret, not at the end', (await ex('renaming')) === 12 && (await ex('renameCaret')) === 2, `${await ex('renaming')} ${await ex('renameCaret')}`);
  await press('Backspace');
  check('Backspace takes the character before the caret', (await ex('renaming')) === 11 && (await ex('renameCaret')) === 1, `${await ex('renaming')} ${await ex('renameCaret')}`);
  await page.keyboard.press('Control+ArrowRight'); await page.waitForTimeout(80);
  check('Ctrl+Right goes to the start of the next word', (await ex('renameCaret')) === 5, String(await ex('renameCaret')));
  await page.keyboard.press('Control+ArrowLeft'); await page.waitForTimeout(80);
  check('Ctrl+Left goes back to the start of the word before', (await ex('renameCaret')) === 0, String(await ex('renameCaret')));
  await page.keyboard.down('Shift'); await press('End'); await page.keyboard.up('Shift');
  check('Shift and End select to the end of the name', (await ex('renameCaret')) === 11 && (await ex('renameAnchor')) === 0, `${await ex('renameCaret')} ${await ex('renameAnchor')}`);
  await press('ArrowRight');
  check('an arrow ends the selection at its end', (await ex('renameCaret')) === 11 && (await ex('renameAnchor')) === 11);
  await press('Enter');
  check('Enter keeps it: the entry has the new name', (await ex('renaming')) === -1 && (await name()) === 'Acme Zürich', `${await ex('renaming')} ${await name()}`);
  await press('F2');
  await press('Escape');
  check('F2 starts a name too, and Escape leaves it as it was', (await ex('renaming')) === -1 && (await name()) === 'Acme Zürich');

  // delete asks first
  await click(TOOL, DELETE);
  check('Delete asks before it deletes: two buttons, and nothing is gone', (await ex('deleting')) && (await where(CONFIRM, 1)) !== null && (await ex('projects')) === 4, String(await ex('projects')));
  await snap('workbench-delete');
  await press('Escape');
  check('Escape says no', !(await ex('deleting')) && (await ex('projects')) === 4);
  await click(TOOL, DELETE);
  await click(CONFIRM, 1);
  check('the safe button says no too', !(await ex('deleting')) && (await ex('projects')) === 4);
  await click(TOOL, DELETE);
  await click(CONFIRM, 0);
  s = await state();
  check('the Delete button deletes: the project and its book are gone, the group is selected', s.projects === 3 && s.rows === 5 && s.selected === tree.holding, JSON.stringify(s));

  // add, arrange
  await click(TOOL, NEW_PROJECT);
  s = await state();
  check('New project adds one into the selected group, selected, its book on show, and waits for its name (the default one, selected)', s.projects === 4 && s.books === 1 && (await ex('renaming')) === 11 && s.lines === 100000, `${JSON.stringify(s)} ${await ex('renaming')}`);
  await type('Gamma');
  check('what is typed replaces the default name', (await ex('renaming')) === 5, String(await ex('renaming')));
  await press('Enter');
  check('the name is kept', (await name()) === 'Gamma', await name());
  const row = await ex('selectedRow');
  await click(TOOL, UP);
  check('Move up moves it one place up', (await ex('selectedRow')) === row - 1, `${row} -> ${await ex('selectedRow')}`);
  await click(TOOL, DOWN);
  check('Move down puts it back', (await ex('selectedRow')) === row);
  await click(TOOL, OUTDENT);
  const out = await ex('selectedRow');
  check('Move out of its group puts it beside the groups: another place in the tree, the same entry', out !== row && (await ex('rowsShown')) === 6 && (await name()) === 'Gamma', `${row} -> ${out}`);
  await click(TOOL, INDENT);
  check('Move into the group above puts it into the group above it (the last one: the end of the tree, a place other than the one it started in)', (await ex('selectedRow')) === out && out !== row && (await name()) === 'Gamma' && (await ex('projects')) === 4, `${row}, ${out} -> ${await ex('selectedRow')}`);
  await click(TOOL, NEW_GROUP);
  check('New group adds a group in the group of the selected project, and waits for its name', (await ex('renaming')) === 9 && (await ex('rowsShown')) === 7, `${await ex('renaming')} ${await ex('rowsShown')}`);
  await press('Escape');
  await snap('workbench-arranged');

  // the keyboard: the tree walks with the arrows, Enter picks
  await click(TREE, tree.gmbh);
  await press('ArrowDown'); await press('Enter');
  check('the arrows and Enter walk the tree and open the book', (await ex('booksOpen')) >= 1, JSON.stringify(await state()));

  // wheel over the tree scrolls it without moving anything else, and a pointer over the canvas leaves no errors
  const t = await where(TREE, 0);
  await page.mouse.move(t[0], t[1]);
  await page.mouse.wheel(0, 300);
  await page.waitForTimeout(200);
  check('the page is still painted after all this', (await look()).colours > 8);
  check('no errors in the page console', errors.length === 0, errors.join(' | '));

  // ── a phone: one pane at a time, the tree or the book, and a way back ──────
  const booksBefore = await ex('booksOpen');
  await page.setViewportSize({ width: 390, height: 800 });
  await page.waitForTimeout(500);
  check('on a phone a book that is on show has the window, with the way back to the tree', (await where(BACK, 0)) !== null && (await where(TREE, 0)) === null, `${await ex('probeX', BACK, 0)}`);
  await snap('workbench-phone-book');
  await click(BACK, 0);
  check('the way back shows the tree, and the books stay open', (await where(BACK, 0)) === null && (await where(TREE, 0)) !== null && (await ex('booksOpen')) === booksBefore, String(await ex('booksOpen')));
  await snap('workbench-phone-tree');
  let r = 0;
  while ((await ex('probeX', TREE, r)) >= 0) r++;
  check('the rows of the tree are on show', r >= 5, String(r));
  check('so are the tools, to be hit by a finger', (await where(TOOL, RENAME)) !== null && (await where(TOOL, OUTDENT)) !== null);
  await click(TREE, 1);
  check('a tap on a project opens its book, and the way back is on show', (await where(BACK, 0)) !== null && (await where(TREE, 0)) === null, JSON.stringify(await state()));
  check('no errors on the phone', errors.length === 0, errors.join(' | '));
} finally { await browser.close(); server.close(); }
const failed = failures();
console.log(failed ? `\n${failed} check(s) failed` : '');
process.exit(failed ? 1 : 0);
