// End-to-end: the accounting grid, compiled from F# to WasmGC (dist/AccountingGrid.wasm), runs in a real Chromium.  It draws everything on one canvas, so it is driven by
// pointer, wheel and key events at canvas coordinates; what it holds is read from the counts the module exports, and what it shows from the canvas.
//   bash build/build.sh && node tests/e2e/grid.mjs
import { readFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { serve, launch, checker } from '@fsharp-wasm/runtime/testing';

const { server, base } = await serve(fileURLToPath(new URL('../..', import.meta.url)));
const { check, failures } = checker();
const { browser, page, errors } = await launch();
await page.context().grantPermissions(['clipboard-read', 'clipboard-write']);
const shot = process.env.GRID_SHOTS ?? '';

try {
  await page.setViewportSize({ width: 1400, height: 1500 });             // tall enough that the page does not scroll when the canvas takes the focus
  await page.goto(`${base}/web/`);
  await page.waitForFunction(() => /Loaded|✗|Error/.test(document.getElementById('status')?.textContent ?? ''), null, { timeout: 60000 }).catch(() => {});
  await page.waitForFunction(() => window.__module?.exports?.lines, null, { timeout: 60000 });
  const ex = (name) => page.evaluate((n) => window.__module.exports[n](), name);
  const counts = async () => ({ rows: await ex('rowsShown'), cols: await ex('colsShown'), tabs: await ex('tabCount'), active: await ex('activeTab'), r: await ex('selectedRow'), c: await ex('selectedCol') });
  await page.waitForTimeout(600);
  const box = await page.locator('#gfx').boundingBox();
  const at = (x, y) => [box.x + x, box.y + y];
  const look = () => page.evaluate(() => {                                          // a sample of the pixels, and how many colours there are
    const c = document.getElementById('gfx');
    const d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data;
    const px = []; const colours = new Set();
    for (let i = 0; i < d.length; i += 4 * 17) { px.push(d[i], d[i + 1], d[i + 2]); colours.add((d[i] << 16) | (d[i + 1] << 8) | d[i + 2]); }
    return { px, colours: colours.size };
  });
  const differs = (a, b) => a.length !== b.length || a.some((v, i) => Math.abs(v - b[i]) > 3);
  const changed = async (name, act) => { const before = (await look()).px; await act(); await page.waitForTimeout(300); check(name, differs((await look()).px, before)); };
  const press = async (key) => { await page.keyboard.press(key); await page.waitForTimeout(80); };
  const GRID_X = 16, GRID_Y = 224, HEAD_W = 240, HEAD_H = 32, ROW_H = 28, COL_W = 136;       // the layout of the page (Layout.gridRect, Grid.metrics); the tabs are at y = 186
  const cell = (r, c) => at(GRID_X + HEAD_W + c * COL_W + COL_W / 2, GRID_Y + HEAD_H + r * ROW_H + ROW_H / 2);
  const rowHeader = (r, x = 14) => at(GRID_X + x, GRID_Y + HEAD_H + r * ROW_H + ROW_H / 2);
  const colHeader = (c, x = 12) => at(GRID_X + HEAD_W + c * COL_W + x, GRID_Y + HEAD_H / 2);

  check('the module holds a million journal lines', (await ex('lines')) === 1000000, String(await ex('lines')));
  console.log(`  (a million lines made in ${(await ex('generatedMs')).toFixed(1)} ms, the cube built in ${(await ex('pivotMs')).toFixed(1)} ms)`);
  const start = await counts();
  check('it starts with the total, the classes and the groups (18 rows) and the years and quarters (11 columns), and three tabs: the pivot, the history and the charts', start.rows === 18 && start.cols === 11 && start.tabs === 3 && start.r === -1, JSON.stringify(start));
  check('the page is painted', (await look()).colours > 12);
  if (shot) await page.screenshot({ path: `${shot}/grid-start.png` });

  // a click on a cell selects it; the same click again opens the lines behind it as a tab
  await page.mouse.click(...cell(1, 2));
  await page.waitForTimeout(200);
  let s = await counts();
  check('a click on a cell selects it', s.r === 1 && s.c === 2, JSON.stringify(s));
  await press('ArrowDown'); await press('ArrowRight');
  s = await counts();
  check('the arrow keys move the selection', s.r === 2 && s.c === 3, JSON.stringify(s));
  // the caret of a group row opens it (Product sales is row 2: Total, Revenue, Product sales ...)
  const before = (await counts()).rows;
  await page.mouse.click(...rowHeader(2, 30));
  await page.waitForTimeout(250);
  check('a click on the caret of a group opens it: its five accounts appear', (await counts()).rows === before + 5, JSON.stringify(await counts()));
  await page.mouse.click(...rowHeader(2, 30));
  await page.waitForTimeout(250);
  check('and the same click folds it again', (await counts()).rows === before);
  // a column: the caret of FY 2025 (column 1) folds its quarters
  const colsBefore = (await counts()).cols;
  await page.mouse.click(...colHeader(1, 14));
  await page.waitForTimeout(250);
  check('a click on the caret of a column folds it to its total (the four quarters go)', (await counts()).cols === colsBefore - 4, JSON.stringify(await counts()));
  await page.mouse.click(...colHeader(1, 14));
  await page.waitForTimeout(250);
  check('and opens it again', (await counts()).cols === colsBefore);
  // the keyboard: Space folds the row of the selection, Shift+Space the column
  await page.mouse.click(...cell(1, 2));
  await press('Space');
  check('Space folds the row of the selected cell', (await counts()).rows < before, JSON.stringify(await counts()));
  await press('Space');
  await page.keyboard.down('Shift'); await press('Space'); await page.keyboard.up('Shift');
  check('Shift and Space open the column of the selected cell (a quarter: its three months appear)', (await counts()).cols === colsBefore + 3, JSON.stringify(await counts()));
  await page.keyboard.down('Shift'); await press('Space'); await page.keyboard.up('Shift');
  // the lines behind a cell
  await page.mouse.click(...cell(1, 2));
  await press('Enter');
  s = await counts();
  check('Enter opens the lines behind the cell as a tab, and it is on show', s.tabs === 4 && s.active === 3, JSON.stringify(s));
  if (shot) await page.screenshot({ path: `${shot}/grid-tab.png` });
  await press('ArrowDown'); await press('ArrowDown');
  s = await counts();
  check('with a tab on show the keys move its table, not the pivot', s.r === 1 && s.c === 2, JSON.stringify(s));
  // the tab strip is at y = 186: the pivot tab first, then the history, the charts, then the lines; a click on the first one goes back
  await page.mouse.click(...at(16 + 40, 186 + 18));
  await page.waitForTimeout(200);
  s = await counts();
  check('a click on the Pivot tab shows the pivot table again', s.active === 0 && s.tabs === 4, JSON.stringify(s));
  // the buttons: the second pivot, a measure, Fold all
  await changed('the second pivot (cost centres by periods) is another table', async () => { await page.mouse.click(...at(330, 54 + 17)); });
  check('it is the second pivot, and it has the regions and their centres (1 + 3 + 7 rows)', (await ex('pivot')) === 1 && (await counts()).rows === 1 + 3 + 7, JSON.stringify(await counts()));
  await page.mouse.click(...at(120, 54 + 17));
  await page.waitForTimeout(250);
  check('the first pivot again', (await ex('pivot')) === 0 && (await counts()).tabs === 3);
  await changed('another measure (Budget) is another table', async () => { await page.mouse.click(...at(16 + 64 + 100, 98 + 17)); });
  check('the measure is Budget', (await ex('measure')) === 1, String(await ex('measure')));
  // wheel: scrolling moves the table
  await page.mouse.click(...at(box.width - 150, 98 + 17));        // "Open all" is the left one of the two buttons at the right edge
  await page.waitForTimeout(250);
  check('Open all opens every group: 83 rows, 35 columns', (await counts()).rows === 1 + 4 + 13 + 65 && (await counts()).cols === 1 + 2 + 8 + 24, JSON.stringify(await counts()));
  await page.mouse.move(...cell(3, 3));
  const top = await ex('offsetY');
  await page.mouse.wheel(0, 300);                                  // three notches down (a browser says 100 pixels to a notch)
  await page.waitForTimeout(300);
  const down = await ex('offsetY');
  check('the wheel down scrolls the table down, 36 px a notch', Math.abs((down - top) - 108) < 1, `${top} -> ${down}`);
  await page.mouse.wheel(0, -100);
  await page.waitForTimeout(300);
  check('the wheel up scrolls it back, a notch', Math.abs((await ex('offsetY')) - (down - 36)) < 1, `${down} -> ${await ex('offsetY')}`);
  await page.keyboard.down('Shift'); await page.mouse.wheel(0, 200); await page.keyboard.up('Shift');
  await page.waitForTimeout(300);
  check('Shift and the wheel scroll sideways', (await ex('offsetX')) > 0 && Math.abs((await ex('offsetY')) - (down - 36)) < 1, `x ${await ex('offsetX')}, y ${await ex('offsetY')}`);
  if (shot) await page.screenshot({ path: `${shot}/grid-scrolled.png` });

  // the plan: with everything open on the Budget measure, a leaf by a leaf is a cell that is written (row 3: 4000 Domestic, column 3: January 2025)
  await page.mouse.wheel(0, -1000);
  await page.keyboard.down('Shift'); await page.mouse.wheel(0, -1000); await page.keyboard.up('Shift');
  await page.waitForTimeout(300);
  const ledgerBudget = await ex('budgetTotal');
  check('nothing is written yet: no plan cell, no step', (await ex('planCells')) === 0 && (await ex('planSteps')) === 0 && !(await ex('planEditing')));
  await page.mouse.click(...cell(3, 3));
  await page.waitForTimeout(200);
  await page.keyboard.type('900');
  check('typing into a leaf cell starts writing it: three characters were typed', (await ex('planEditing')) && (await ex('planEditLength')) === 3, String(await ex('planEditLength')));
  if (shot) await page.screenshot({ path: `${shot}/grid-editing.png` });
  // the line being written has a caret and a selection, as any text field has
  const caret = async () => [await ex('planCaret'), await ex('planAnchor')];
  check('the caret is at the end of what was typed, nothing is selected', JSON.stringify(await caret()) === '[3,3]', JSON.stringify(await caret()));
  await press('ArrowLeft'); await press('ArrowLeft');
  check('the arrows move the caret', JSON.stringify(await caret()) === '[1,1]', JSON.stringify(await caret()));
  await page.keyboard.type('5');
  check('a character goes in at the caret: four characters, the caret after the new one', (await ex('planEditLength')) === 4 && JSON.stringify(await caret()) === '[2,2]', `${await ex('planEditLength')} ${JSON.stringify(await caret())}`);
  await press('Home');
  await page.keyboard.down('Shift'); await press('End'); await page.keyboard.up('Shift');
  check('Shift and End select to the end of the line', JSON.stringify(await caret()) === '[4,0]', JSON.stringify(await caret()));
  await page.keyboard.press('Control+c'); await page.waitForTimeout(250);
  check('Ctrl+C puts the selected text on the clipboard', (await page.evaluate(() => navigator.clipboard.readText())) === '9500', JSON.stringify(await page.evaluate(() => navigator.clipboard.readText())));
  await page.keyboard.press('Control+x'); await page.waitForTimeout(250);
  check('Ctrl+X takes it away: the line is empty', (await ex('planEditLength')) === 0 && JSON.stringify(await caret()) === '[0,0]', `${await ex('planEditLength')} ${JSON.stringify(await caret())}`);
  await page.keyboard.press('Control+v'); await page.waitForTimeout(300);
  check('Ctrl+V puts it back at the caret', (await ex('planEditLength')) === 4, String(await ex('planEditLength')));
  await page.keyboard.press('Control+a'); await page.waitForTimeout(80);
  check('Ctrl+A selects all of it', JSON.stringify(await caret()) === '[4,0]', JSON.stringify(await caret()));
  await page.keyboard.type('900');
  check('a character replaces the selection', (await ex('planEditLength')) === 3 && JSON.stringify(await caret()) === '[3,3]', `${await ex('planEditLength')} ${JSON.stringify(await caret())}`);
  await press('Enter');
  check('Enter keeps it: one cell of the plan, one step on the tape, the total of the budget moved', !(await ex('planEditing')) && (await ex('planCells')) === 1 && (await ex('planSteps')) === 1 && (await ex('budgetTotal')) !== ledgerBudget,
    `${await ex('planCells')} cells, ${await ex('planSteps')} steps, ${ledgerBudget} -> ${await ex('budgetTotal')}`);
  check('the step says what it did: the cell changed, the engine reached at least the cell and the cube, and no more ran than was reached', (await ex('lastChanged')) >= 1 && (await ex('lastReached')) >= 2 && (await ex('lastRan')) <= (await ex('lastReached')),
    `changed ${await ex('lastChanged')}, ran ${await ex('lastRan')} of ${await ex('lastReached')}`);
  const written = await ex('budgetTotal');
  await page.keyboard.press('F2');
  await page.keyboard.press('Control+A').catch(() => {});
  for (let i = 0; i < 6; i++) await page.keyboard.press('Backspace');
  await page.keyboard.type('=Actual*2');
  await press('Enter');
  check('a formula that reads the ledger by name is a step too: the cell is twice what was booked', (await ex('planSteps')) === 2 && (await ex('budgetTotal')) !== written, `${written} -> ${await ex('budgetTotal')}`);
  await page.keyboard.press('Control+z'); await page.waitForTimeout(150);
  check('Ctrl+Z takes the last step back (a step of its own on the tape)', Math.abs((await ex('budgetTotal')) - written) < 1e-6 && (await ex('planSteps')) === 3, `${await ex('budgetTotal')} vs ${written}, ${await ex('planSteps')} steps`);
  await page.keyboard.press('Control+z'); await page.waitForTimeout(150);
  check('and Ctrl+Z again takes the first back: the ledger\'s budget', Math.abs((await ex('budgetTotal')) - ledgerBudget) < 1e-6, `${await ex('budgetTotal')} vs ${ledgerBudget}`);
  await page.keyboard.press('Control+y'); await page.waitForTimeout(150);
  check('Ctrl+Y does it again', Math.abs((await ex('budgetTotal')) - written) < 1e-6, `${await ex('budgetTotal')} vs ${written}`);
  // ranges: Shift and the arrows, a drag, Shift and a click; a block copied as the text a spreadsheet copies, pasted, filled, emptied, and each of them one undo
  const cellsBefore = await ex('planCells');
  const stepsBeforeRange = await ex('planSteps');
  await page.mouse.click(...cell(1, 1)); await page.waitForTimeout(150);
  check('a click selects one cell', (await ex('rangeCount')) === 1, String(await ex('rangeCount')));
  await page.keyboard.down('Shift'); await press('ArrowDown'); await press('ArrowRight'); await page.keyboard.up('Shift');
  check('Shift and the arrows stretch it into a range of two lines by two columns', (await ex('rangeCount')) === 4, String(await ex('rangeCount')));
  await press('ArrowDown');
  check('a move without Shift leaves the range', (await ex('rangeCount')) === 1, String(await ex('rangeCount')));
  const [dx0, dy0] = cell(4, 1); const [dx1, dy1] = cell(6, 3);
  await page.mouse.move(dx0, dy0); await page.mouse.down(); await page.mouse.move(dx1, dy1, { steps: 8 }); await page.mouse.up(); await page.waitForTimeout(150);
  check('a drag from one cell to another selects the rectangle between them: three lines by three columns', (await ex('rangeCount')) === 9, String(await ex('rangeCount')));
  if (shot) await page.screenshot({ path: `${shot}/grid-range.png` });
  await page.keyboard.down('Shift'); await page.mouse.click(...cell(7, 4)); await page.keyboard.up('Shift'); await page.waitForTimeout(150);
  check('Shift and a click stretches it from where the drag started: four lines by four columns', (await ex('rangeCount')) === 16, String(await ex('rangeCount')));
  await page.keyboard.press('Control+c'); await page.waitForTimeout(250);
  const block = await page.evaluate(() => navigator.clipboard.readText());
  const blockRows = block.split('\r\n').filter((l) => l !== '');
  check('Ctrl+C puts the range on the clipboard as a spreadsheet copies it: four lines of four cells with tabs between', blockRows.length === 4 && blockRows.every((l) => l.split('\t').length === 4), JSON.stringify(block).slice(0, 120));
  await page.mouse.click(...cell(1, 1)); await page.waitForTimeout(150);
  await page.keyboard.press('Control+v'); await page.waitForTimeout(300);
  check('Ctrl+V writes the block into the plan from the selected cell as one step, and the block is the selection', (await ex('planSteps')) === stepsBeforeRange + 1 && (await ex('planCells')) > cellsBefore && (await ex('rangeCount')) === 16,
    `${await ex('planSteps')} steps, ${await ex('planCells')} cells, ${await ex('rangeCount')} selected`);
  const cellsPasted = await ex('planCells');
  // fill down from a line that is a cell of the plan (the one the typing above used): its first cell goes into the two below
  await page.mouse.click(...cell(3, 3)); await page.waitForTimeout(100);
  await page.keyboard.down('Shift'); await press('ArrowDown'); await press('ArrowDown'); await page.keyboard.up('Shift');
  const stepsBeforeFill = await ex('planSteps');
  await page.keyboard.press('Control+d'); await page.waitForTimeout(250);
  check('Ctrl+D fills the first line of the range down over the rest: one step', (await ex('planSteps')) === stepsBeforeFill + 1 && (await ex('planCells')) > cellsPasted, `${await ex('planSteps')} vs ${stepsBeforeFill}, ${await ex('planCells')} vs ${cellsPasted}`);
  await page.keyboard.press('Control+z'); await page.waitForTimeout(150);
  check('and one undo takes the fill back', (await ex('planCells')) === cellsPasted, String(await ex('planCells')));
  await page.keyboard.down('Shift'); await press('ArrowDown'); await press('ArrowRight'); await press('ArrowRight'); await page.keyboard.up('Shift');
  await press('Delete');
  check('Delete empties the cells of the range in one step', (await ex('planCells')) < cellsPasted, `${cellsPasted} -> ${await ex('planCells')}`);
  await page.keyboard.press('Control+z'); await page.waitForTimeout(150);
  check('and one undo brings them all back', (await ex('planCells')) === cellsPasted, String(await ex('planCells')));
  await page.keyboard.press('Control+z'); await page.waitForTimeout(150);
  check('the paste is undone by one undo too: the plan is what it was before the range', (await ex('planCells')) === cellsBefore, `${await ex('planCells')} vs ${cellsBefore}`);
  await page.mouse.click(...cell(3, 3)); await page.waitForTimeout(150);
  // the ledger: the booked amount of a journal line, corrected in the tab of its lines (the same document, the same tape, the same undo)
  await press('Enter');
  check('Enter opens the lines behind the cell of the plan in a tab', (await ex('activeTab')) >= 2, String(await ex('activeTab')));
  await press('ArrowDown'); await press('ArrowRight'); await press('ArrowRight'); await press('ArrowRight');
  check('the booked amount of a line is selected', await ex('lineSelected'));
  const stepsBefore = await ex('planSteps');
  const actualBefore = await ex('actualTotal');
  const lineBefore = await ex('lineAmount');
  await page.keyboard.type('1234.5');
  check('typing starts correcting it', await ex('lineEditing'));
  await press('Enter');
  check('Enter keeps it: one line corrected, one step on the tape, the amount is the line\'s', !(await ex('lineEditing')) && (await ex('corrections')) === 1 && (await ex('planSteps')) === stepsBefore + 1 && Math.abs((await ex('lineAmount')) - 1234.5) < 1e-9, `${await ex('corrections')} ${await ex('planSteps')} ${await ex('lineAmount')}`);
  check('the grand total of what was booked moved by exactly the difference', Math.abs((await ex('actualTotal')) - (actualBefore - lineBefore + 1234.5)) < 1e-4, `${actualBefore} -> ${await ex('actualTotal')}`);
  if (shot) await page.screenshot({ path: `${shot}/grid-correct.png` });
  await page.keyboard.press('Control+z'); await page.waitForTimeout(150);
  check('Ctrl+Z takes the correction back: the ledger\'s amount and total again', (await ex('corrections')) === 0 && Math.abs((await ex('actualTotal')) - actualBefore) < 1e-4 && Math.abs((await ex('lineAmount')) - lineBefore) < 1e-9, `${await ex('corrections')} ${await ex('actualTotal')} vs ${actualBefore}`);
  await page.keyboard.press('Control+y'); await page.waitForTimeout(150);
  check('and Ctrl+Y does it again', (await ex('corrections')) === 1 && Math.abs((await ex('lineAmount')) - 1234.5) < 1e-9);
  // the history: a tab of its own that lists the steps
  await page.mouse.click(...at(16 + 125, 186 + 18));
  await page.waitForTimeout(250);
  check('the History tab shows the tape', (await ex('activeTab')) === 1, String(await ex('activeTab')));
  if (shot) await page.screenshot({ path: `${shot}/grid-history.png` });
  // the charts: the same ledger drawn.  The choices are at the top of the tab (y = 224), the chart below them
  const choose = async (x, y = 224 + 17) => { await page.mouse.click(...at(x, y)); await page.mouse.move(...at(900, 100)); await page.waitForTimeout(250); };
  await choose(188, 186 + 18);
  check('the Charts tab shows the money flow', (await ex('activeTab')) === 2 && (await ex('chart')) === 0, `${await ex('activeTab')} ${await ex('chart')}`);
  const flow = await look();
  if (shot) await page.screenshot({ path: `${shot}/grid-flow.png` });
  await choose(166);
  const accounts = await look();
  check('the choice of the accounts draws their treemap', (await ex('chart')) === 1 && differs(flow.px, accounts.px), String(await ex('chart')));
  await choose(244);
  check('the choice of the places draws the map', (await ex('chart')) === 2 && differs(accounts.px, (await look()).px), String(await ex('chart')));
  await choose(479);
  check('and a year is chosen beside it', (await ex('chartYear')) === 2, String(await ex('chartYear')));
  if (shot) await page.screenshot({ path: `${shot}/grid-places.png` });
  const tabsBefore = await ex('tabCount');
  await choose(968, 427);                                                                // the dot of Tokyo
  check('a press on a place opens its journal lines in a tab', (await ex('tabCount')) === tabsBefore + 1 && (await ex('activeTab')) === tabsBefore, `${await ex('tabCount')} ${await ex('activeTab')}`);
  // a touch screen: a finger.  A swipe moves the table (a mouse would have selected a range), on a phone and on a screen as wide as a desk
  const touch = async (width, height, query = '') => {
    const context = await browser.newContext({ viewport: { width, height }, hasTouch: true, isMobile: true });
    const at = await context.newPage();
    at.on('pageerror', (e) => errors.push(e.message));
    await at.goto(`${base}/web/${query}`);
    await at.waitForFunction(() => window.__module?.exports?.lines, null, { timeout: 90000 });
    await at.waitForTimeout(600);
    await at.locator('#gfx').scrollIntoViewIfNeeded();
    const screen = await at.locator('#gfx').boundingBox();
    const cdp = await context.newCDPSession(at);
    const finger = (type, ...points) => cdp.send('Input.dispatchTouchEvent', { type, touchPoints: points.map(([x, y]) => ({ x: screen.x + x, y: screen.y + y })) });
    const swipe = async ([x0, y0], [x1, y1]) => {
      await finger('touchStart', [x0, y0]);
      for (let k = 1; k <= 7; k++) await finger('touchMove', [x0 + (x1 - x0) * k / 7, y0 + (y1 - y0) * k / 7]);
      await finger('touchEnd');
      await at.waitForTimeout(300);
    };
    return { context, page: at, width: screen.width, swipe,
             held: (name) => at.evaluate((n) => window.__module.exports[n](), name),
             tap: async (x, y) => { await at.touchscreen.tap(screen.x + x, screen.y + y); await at.waitForTimeout(300); },
             typing: () => at.evaluate(() => document.activeElement?.tagName === 'INPUT') };
  };

  const phone = await touch(390, 844);
  await phone.swipe([250, 560], [250, 360]);
  // the swipe is longer than what the table has left to show: it stops at its end
  check('on a phone a swipe scrolls the table and selects nothing', (await phone.held('offsetY')) > 100 && (await phone.held('selectedRow')) === -1, `${await phone.held('offsetY')} ${await phone.held('selectedRow')}`);
  await phone.tap(100, 71);                                                              // the list of pivots, then its second row (rows of 44 px)
  await phone.tap(100, 54 + 34 + 4 + 4 + 44 + 22);
  check('the pivot is chosen from the list', (await phone.held('pivot')) === 1, String(await phone.held('pivot')));
  const open = await phone.held('rowsShown');
  await phone.tap(phone.width - 16 - 22, 71);
  check('and fold all folds the table to its total', (await phone.held('rowsShown')) < open, `${open} ${await phone.held('rowsShown')}`);
  if (shot) await phone.page.screenshot({ path: `${shot}/grid-phone.png` });
  // the booked amount of a line is corrected with the keyboard of the screen: the total's lines, across to their Actual column, a tap on an amount
  const tabs = await phone.held('tabCount'), total = [phone.width - 16 - 68, 224 + 32 + 14];
  await phone.tap(...total);
  await phone.tap(...total);
  check('two taps on a cell open its lines, and no keyboard', (await phone.held('tabCount')) === tabs + 1 && !(await phone.typing()), String(await phone.held('tabCount')));
  for (let i = 0; i < 3; i++) await phone.swipe([300, 420], [130, 420]);
  await phone.tap(200, 224 + 32 + 14);
  check('a tap on a booked amount opens the on-screen keyboard', await phone.typing());
  await phone.page.keyboard.type('12');
  await phone.page.keyboard.press('Enter');
  await phone.page.waitForTimeout(300);
  check('and what is typed there is the correction', (await phone.held('corrections')) === 1 && Math.abs((await phone.held('lineAmount')) - 12) < 1e-9, `${await phone.held('corrections')} ${await phone.held('lineAmount')}`);
  await phone.context.close();

  // `?keyboard=second-tap`: the first tap selects, a tap on the selected cell writes it
  const later = () => touch(390, 844, '?keyboard=second-tap');
  const writes = async (at, x, y, what, held) => {
    await at.tap(x, y);
    const quiet = !(await at.typing());
    await at.tap(x, y);
    check(`where the second tap writes, the first tap on ${what} opens no keyboard and the second writes it`, quiet && (await at.typing()) && (await at.held(held)), `${quiet} ${await at.typing()} ${await at.held(held)}`);
    await at.page.keyboard.type('12');                                                  // over the old text, which is selected
    await at.page.keyboard.press('Enter');
    await at.page.waitForTimeout(300);
  };
  const plan = await later();
  await plan.tap(122, 115);                                                              // Budget, open all, and across to a month
  await plan.tap(plan.width - 16 - 68, 71);
  for (let i = 0; i < 2; i++) await plan.swipe([340, 400], [172, 400]);
  await writes(plan, 300, 410, 'a cell of the plan', 'planEditing');        // rows of a phone: 44 px
  check('and what is typed is in the plan', (await plan.held('planCells')) === 1, String(await plan.held('planCells')));
  // what a finger has no key for is a button beside the bar: undo and redo after a step, cancel and keep while writing
  const first = [plan.width - 16 - 68, 159], second = [plan.width - 16 - 22, 159];
  if (shot) await plan.page.screenshot({ path: `${shot}/grid-phone-written.png` });
  await plan.tap(...first);
  check('the undo button takes the step back', (await plan.held('planCells')) === 0, String(await plan.held('planCells')));
  await plan.tap(...second);
  check('and the redo button does it again', (await plan.held('planCells')) === 1, String(await plan.held('planCells')));
  await plan.tap(300, 410);
  await plan.tap(300, 410);
  await plan.page.keyboard.type('99');
  await plan.page.waitForTimeout(300);
  if (shot) await plan.page.screenshot({ path: `${shot}/grid-phone-writing.png` });
  const steps = await plan.held('planSteps');
  await plan.tap(...first);
  check('the cancel button throws away what is being written, and the keyboard closes', !(await plan.held('planEditing')) && !(await plan.typing()) && (await plan.held('planSteps')) === steps, `${await plan.held('planEditing')} ${await plan.typing()}`);
  await plan.tap(300, 410);                                                             // the cell is still the selected one: one tap writes it
  await plan.page.keyboard.type('34');
  await plan.tap(...second);
  check('and the keep button keeps it', !(await plan.held('planEditing')) && (await plan.held('planSteps')) === steps + 1, `${await plan.held('planSteps')} ${steps}`);
  await plan.context.close();
  const lines = await later();
  for (let i = 0; i < 2; i++) await lines.tap(lines.width - 16 - 68, 224 + 32 + 14);     // the total's lines: the second tap on a sum still opens them
  for (let i = 0; i < 3; i++) await lines.swipe([300, 420], [130, 420]);
  await writes(lines, 200, 224 + 32 + 14, 'a booked amount', 'lineEditing');
  check('and what is typed is the correction', (await lines.held('corrections')) === 1 && Math.abs((await lines.held('lineAmount')) - 12) < 1e-9, `${await lines.held('corrections')} ${await lines.held('lineAmount')}`);
  await lines.context.close();

  // `?columns=actual`: the amount stands first in the lines, in reach without a swipe
  const amounts = await touch(390, 844, '?columns=actual');
  for (let i = 0; i < 2; i++) await amounts.tap(amounts.width - 16 - 68, 224 + 32 + 14);
  if (shot) await amounts.page.screenshot({ path: `${shot}/grid-phone-amounts.png` });
  await amounts.tap(200, 224 + 32 + 14);
  check('where the address puts Actual first, an amount is tapped without a swipe', (await amounts.held('lineSelected')) && (await amounts.typing()), `${await amounts.held('lineSelected')} ${await amounts.typing()}`);
  await amounts.page.keyboard.type('12');
  await amounts.page.keyboard.press('Enter');
  await amounts.page.waitForTimeout(300);
  check('and corrected there', (await amounts.held('corrections')) === 1 && Math.abs((await amounts.held('lineAmount')) - 12) < 1e-9, `${await amounts.held('corrections')} ${await amounts.held('lineAmount')}`);
  await amounts.context.close();

  const tablet = await touch(1000, 700);
  await tablet.swipe([500, 480], [500, 320]);
  check('on a touch screen as wide as a desk a swipe scrolls the table too', (await tablet.held('offsetY')) > 100 && (await tablet.held('selectedRow')) === -1, `${await tablet.held('offsetY')} ${await tablet.held('selectedRow')}`);
  await tablet.context.close();
  // the ledger as a file: one that is opened takes the place of the made-up one, and is saved again line for line
  const columns = 'account,cost centre,date,amount,budget';
  const journal = [columns, 'Income:Sales:400 Goods,North:Kiel,2030-01-31,1000.5,900', 'Spend:Rent:620 Office,North:Kiel,2030-02-01,-200,-210.25', ''].join('\r\n');
  const choosing = page.waitForEvent('filechooser', { timeout: 120000 });             // listened for long before the click: asked for with it, the dialog can be missed
  await page.reload();
  await page.waitForFunction(() => window.__module?.exports?.lines, null, { timeout: 60000 });
  await page.waitForTimeout(800);
  const page1 = await page.locator('#gfx').boundingBox();
  const button = (fromRight) => [page1.x + page1.width - fromRight, page1.y + 24];       // "Open a ledger" and "Save the ledger", beside the heading
  await page.mouse.click(...button(217));
  await (await choosing).setFiles({ name: 'ledger.csv', mimeType: 'text/csv', buffer: Buffer.from(journal) });
  await page.waitForFunction(() => window.__module.exports.lines() === 2, null, { timeout: 10000 }).catch(() => {});
  check('a file that is opened is the ledger: its two lines and their budget', (await ex('lines')) === 2 && Math.abs((await ex('budgetTotal')) - 689.75) < 1e-9, `${await ex('lines')} ${await ex('budgetTotal')}`);
  if (shot) await page.screenshot({ path: `${shot}/grid-opened.png` });
  const downloading = page.waitForEvent('download');
  await page.mouse.click(...button(82));
  const saved = readFileSync(await (await downloading).path(), 'utf8');
  check('and saved it is the same file', saved === journal, JSON.stringify(saved));
  check('no errors in the page console', errors.length === 0, errors.join(' | '));
} finally { await browser.close(); server.close(); }
const failed = failures();
console.log(failed ? `\n${failed} check(s) failed` : '');
process.exit(failed ? 1 : 0);
