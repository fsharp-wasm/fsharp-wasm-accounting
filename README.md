# fsharp-wasm-accounting

<!-- status -->
[![CI](https://github.com/fsharp-wasm/fsharp-wasm-accounting/actions/workflows/ci.yml/badge.svg?branch=develop)](https://github.com/fsharp-wasm/fsharp-wasm-accounting/actions/workflows/ci.yml) · [Status of every repository](https://fsharp-wasm.github.io/status/)
<!-- /status -->

<!-- platform -->
> **Part of the [fsharp-wasm platform](https://fsharp-wasm.github.io/projects/)**: applications. Builds on [core](https://github.com/fsharp-wasm/fsharp-wasm-core), [graphics](https://github.com/fsharp-wasm/fsharp-wasm-graphics), [gui](https://github.com/fsharp-wasm/fsharp-wasm-gui), [runtime](https://github.com/fsharp-wasm/fsharp-wasm-runtime).
> [All projects](https://fsharp-wasm.github.io/projects/) · [Roadmap](https://fsharp-wasm.github.io/docs/roadmap/) · [Tests](https://fsharp-wasm.github.io/tests/) · [Benchmarks](https://fsharp-wasm.github.io/benchmarks/) · [Live demos](https://fsharp-wasm.github.io/demos/)

An accounting grid: a ledger of **one million journal lines** as a pivot table that **folds its rows and columns to their totals**, turns (accounts, cost centres, periods), shows
Actual, Budget and the variance between them, and opens **the lines behind any cell as a tab** of its own. Written in F# and compiled to WebAssembly GC by
[fsharp-wasm](https://github.com/fsharp-wasm/fsharp-wasm); the whole interface is drawn by the module onto one `<canvas>`, and JavaScript only forwards pointer, wheel, key and size events.

![The pivot table: accounts by periods, every class and group a total](docs/images/accounting-grid.png)

![The journal lines behind a cell, in a tab](docs/images/accounting-grid-lines.png)

## The forecast

A second application beside the grid (2026-12-31): the **financial forecast of a company**, `web/forecast.html`. Pick a kind of company (products and stock, or services), its
name and first year, and its income statement, balance sheet, cash flow and key values stand as one table: rows are a tree, three years of months fold into quarters and years,
scenarios are one tap, and the page says in which month the cash runs out. A tap on a number writes it from that month on (in a scenario, for that scenario only), a tap on a result edits its formula by the names of the rows, and every step can be taken back. **Set up** configures a row (name, name in formulas, what it is, how it is shown and folded, shown on top, its place in the outline), the company and its time, and the scenarios. **Overview** draws the result, the cash, the scenarios and the bridge from revenue to net income, with the budget's line beside what it budgets (the figures of `src/Forecast.Charts`, below). **Budget** is where it stands: a draft is sent for review, approved by who may approve (a switch in Set up → Company for now) or returned; what is in review or approved is not changed, and every move is on a journal with its day (`FSharp.Wasm.Persist.Journal`). What was last approved is the budget: the scales beside the table show every row and period as its difference to it (the key values and the overview too). **Actuals** takes the months that are over from a CSV file (`row,month,value`, e.g. `Rent,2027-01,3200`): an actual stands in its month in place of the plan, what follows reads it, and each is set against the budget (or the plan) as a variance; they come in also into an approved budget. **Set up → Company** also downloads the whole forecast as CSV. The forecast is kept in the browser (`FSharp.Wasm.Store`, as the grid keeps its plan; `?store=` chooses another). Made for a phone first. The model, the formulas and the templates are `FSharp.Wasm.Forecast` of
[core](https://github.com/fsharp-wasm/fsharp-wasm-core); the app is `src/Forecast` (a TEA program on `FSharp.Gui`) and `src/Forecast.Browser` (the module).

```bash
bash build/build.sh forecast && bash build/serve.sh
```

`FSharp.Wasm.Forecast` is not in a release yet: until it is, build against the latest layers (`eval "$(bash ../fsharp-wasm-core/tools/fw/latest.sh --export)"`).

## The charts

The **Charts** tab draws the same ledger (2026-12-25), in **Actual** or in **Budget** as chosen above the table (a variance is no quantity to draw; Actual is shown), for both years or one:

- **Money flow**: the groups of revenue into one, out of it the classes of costs and their groups, and what was missing (the loss) or is left (the profit). A Sankey diagram.
- **Accounts**: every account as large as what was booked on it, inside its group and class. A treemap.
- **Places**: the cost centres on a world map, each as large as its costs. The map shows the ledger's budget and the booked amounts; the plan is by account and month, so it is not in it.

A **press on a part** (a band, a block, a place) opens its journal lines as a tab, as a cell of the table does. The figures are those of `FSharp.Graphics.Figures`, drawn on the page by `Chart.figureWith` of `FSharp.Gui.Charts`; what
they show is taken from the cubes by `src/Accounting/Report.fs`, which draws nothing and is tested against the totals of the table.

![The money flow of the ledger as a Sankey diagram](docs/images/accounting-charts.png)

A frame while the pointer moves over a chart, measured 2026-12-25 in a headless Chromium without a GPU (300 frames each, one run): money flow 0.5 ms median (1.5 ms at the 95th percentile), accounts 0.6 ms (1.4 ms), the map 3.9 ms (7.2 ms).
The charts and the world map made the grid's module larger: 1.53 MB, 402 KB with gzip (measured 2026-12-26; before the charts: 636 KB and 217 KB, which includes the newer versions of the libraries underneath).

## The workbench: a tree of projects

`web/workbench.html` puts the same ledger into the application shell of [`FSharp.Gui`](https://github.com/fsharp-wasm/fsharp-wasm-gui): on the left a **tree of projects** (groups, and the companies in them), on the right
the **books** that are open, one tab each, every one the whole grid above with a ledger of its own. A click on a project opens its book (made from the project's seed, so the same project is the same ledger every time) and a
click on the project again shows it; closing a tab closes the book, not the project.

- The tools above the tree work on what is selected: **New project**, **New group** (into the selected group, or beside the selected project), **Rename** (**F2**), **Delete** (**Delete**; it asks first, and **Escape** says no),
  and **Move up**, **Move down**, **Move into the group above**, **Move out of its group**. Every tool is on a toolbar, so Left, Right, Home and End walk them; each one that cannot work now is off.
- A name that is asked for starts out selected: the first character typed replaces it. A name, a cell of the plan and a corrected amount are one kind of line of text (`TextBuf` of `FSharp.Wasm.Edit`): the arrows, **Home** and **End** move the caret, **Shift** extends a selection, **Ctrl** with the arrows, **Backspace** and **Delete** goes by word, **Ctrl+A** selects all, **Ctrl+C**, **Ctrl+X** and **Ctrl+V** use the clipboard (a paste into a selected cell that is not being written keeps it as one step of the plan), and a press or a drag in the text places the caret or selects. The cell that is written is drawn in its cell, and again in the bar above the table. The module hears text as text (an umlaut, `@` on a German keyboard), not as keys.
- On a phone (a window narrower than 640 px) there is one pane at a time, the tree or the book, with a way back from the book; a target is as large as a finger (44 px). The page of a ledger (the single page too) then has one control a row: the pivot in a list, the measures in one frame, open all and fold all as two icons; tabs that do not fit move so that the one on show is in the middle. A page between 640 px and about 830 px has this layout too, without the touch theme.
- On a touch screen of any width a finger drags the table and a tap does what a click does (a mouse selects a range by dragging, as ever); a tap on a cell that can be written (a plan cell, a booked amount) opens the keyboard of the screen.
- What a finger has no key for is a button beside the bar above the table: **cancel** and **keep** while a cell is written, **undo** and **redo** once there is a step.  The hints there speak of taps.  On a phone, and on a screen whose own pointer is a finger (a tablet), the rows of the tables are 44 px.
- When that happens is a setting (`Settings.TypeOn`; in the browser `?keyboard=second-tap` in the address): with the first tap, as above, a second one opens the lines behind the cell; with the second tap the first only selects, and the second writes the cell, its old value selected so that typing replaces it (the lines behind a plan cell are then opened from the Actual measure).
- The columns of the lines behind a cell stand in an order that is a setting too (`Settings.LineColumns`; `?columns=actual` or `?columns=actual,account`): the columns named come first and the others follow, none is hidden. `actual` first puts the amount that is corrected in reach on a phone.  Settings go together: `?keyboard=second-tap&columns=actual`.
- The workspace is a value (`Workspace`: ids that are never used again, unique names among neighbours, the move of a group into itself refused) and the window is another (`Workbench`), so both are tested without a browser.

![The workbench: the tree of projects, the book of one of them in a tab](docs/images/accounting-workbench.png)

## A ledger from a file

**Open a ledger** reads a CSV of journal lines and shows it in the place of the made-up one: the same pivots, charts, corrections and plan. **Save the ledger** writes the open one in the same form, which is the easiest
way to get an example. The first line names the columns, in any order:

```csv
account,cost centre,date,amount,budget
Revenue:Product sales:4000 Domestic,EMEA:Berlin,2025-01-31,1000.50,900
Operating expenses:Premises:6100 Rent,EMEA:Berlin,2025-02-01,-200,-210.25
```

- `account` is a path with the levels separated by colons (as ledger-cli writes it), at least two levels; accounts go by their number or name, and lines sit on leaves only.
- `date` is `2026-03-31` or `31.03.2026`; the table shows whole years, from the first to the last that occurs.
- `amount` is what was booked, income positive and costs negative (that is what tells a class of revenue from one of costs). `cost centre` (a path too) and `budget` may be left out.
- Semicolons with a decimal comma, as a German spreadsheet writes, are read as well. A thousands separator is refused, not guessed.
- A file that is none of this changes nothing, and the status line says why, with the line.

The plan of an opened ledger is kept apart, under a key made from the file's text: the same file brings its plan back, and no plan is ever written over another ledger. The file itself is not kept; after a reload it is
opened again. What is saved are the journal lines (with their corrections) and the budget they carry, not the plan written over it. The code is `src/Accounting/JournalFile.fs`.

## What it costs

Measured 2027-01-02 in a headless Chromium **without a GPU** (software rasterisation; `node tests/perf/grid.mjs`, three runs, the figures are those of the two that agree), on the
four-core machine this was developed on. A GPU draws faster; compare before and after on one machine, not across machines.

| | |
|---|---|
| making the million lines (an account, a cost centre, a month, an amount, a budget) | 30 ms |
| turning the table: the cube built again from all million lines | 4 ms |
| the lines behind one cell | 4 ms |
| the lines behind the grand total, all million of them, found | 9 to 13 ms |
| **Save the ledger**: a million lines as a CSV of 78 MB | 1.9 s |
| **Open a ledger**: that file read and shown | 3.0 to 3.1 s, 2.3 s of it reading |
| a number kept in a plan cell (every group open): the module's update, with its totals and formulas | 0.1 ms median, 0.2 ms at the 95th percentile; undo the same (0.1 ms is the step of the browser's clock) |
| a frame while scrolling the pivot table (83 rows × 35 columns open): the callback | 2.3 ms median, 3.1 ms at the 95th percentile; 1.0 ms of it is the module, the rest the browser's Canvas 2D |
| a frame while scrolling the million lines (a table of 1 000 000 rows) | 1.8 ms median, 2.5 ms at the 95th percentile; 0.9 ms the module's |
| the module | 1.5 MB, 412 KB gzipped: 522 KB code, 431 KB data, 398 KB names of functions (`fsharp-wasm --stripNames` leaves those out: 1.09 MB, 286 KB gzipped) |

Why it is fast: a hierarchy is a tree over ordered leaves, so every group is a **contiguous range**, and the cube keeps its matrix of leaves as **prefix sums**: the total of any group of rows over any
group of columns is four reads, however large the groups are. Turning the table is one pass over the lines. The grid draws only what is in its window, so a table of a million rows
costs a frame the same as one of eighty. See [`FSharp.Wasm.Frame`](https://github.com/fsharp-wasm/fsharp-wasm-core) and the `Grid` of [`FSharp.Gui`](https://github.com/fsharp-wasm/fsharp-wasm-gui).

## Use it

- Click the **caret** of a row or a column that is a total to open or fold it; **Open all** and **Fold all** do the same to everything. The total at the top folds the whole table to one line.
- **Arrow keys**, Page Up/Down, Home and End move; **Space** folds the row of the cell, **Shift+Space** the column; **Enter** (or a second click) opens the lines behind the cell as a tab;
  the **wheel** scrolls, with **Shift** sideways.
- **Plan the budget**: on the **Budget** measure of accounts by periods (either way round), select a cell that is one account in one month and type (or **F2**): a number, or a formula that reads other cells (`=A1*2`,
  `=SUM(A1:C1)`) and the ledger by name (`=Actual*1.1`, `=Budget+100`). A cell opens with what was written into it, or with the ledger's budget in whole cents, and one that is kept as it was opened writes nothing. **Enter** and **Tab** keep it, **Escape** throws it away, **Delete** empties the cell, **Ctrl+Z** and **Ctrl+Y** take a step back and do it again.
  Every total above the cell moves by the difference and the variance follows; a formula marks its cell `ƒ`, a typed number `•`. The **History** tab lists the steps, newest first, with what the engine did for each:
  how many calcs it reached, how many ran, how many it left alone because they came out the same, and how many came out with another value.
- **Ranges**: **Shift** with the arrows, **Shift+click** and a **drag** select the rectangle between two cells. **Ctrl+C** puts it on the clipboard as a spreadsheet does (tabs between the cells, a plan cell as what it
  was written as, a formula as the formula), so a block goes to and from a spreadsheet; **Ctrl+V** writes a block into the plan from the selected cell (a total in its way is left out), one value over a range fills it; **Delete**
  and **Ctrl+X** empty the cells of the range; **Ctrl+D** fills the first line of the range down over the rest, **Ctrl+R** the first column right (a lone cell takes what is above it). Each is **one step** on the tape,
  so one **Ctrl+Z** takes a whole block back. A formula is filled as it is written and reads the cell it lands in (`=Actual*1.1`).
- **Ctrl+K** opens the **command palette** of the workbench (the explorer's tools, undo and redo, the table and the measure, fill, open and fold all, close the book), with the key of each command shown.
- **Correct the ledger**: in the tab of the lines behind a cell, select the **Actual** amount of a journal line and type (or **F2**) a number; **Enter** keeps it, **Escape** throws it away, **Delete**
  takes the correction back to what the ledger said. A corrected amount is marked `•`, and the formula bar says what the ledger had. It is a step of the same document as the budget: it is on the tape and
  in the History tab, **Ctrl+Z** and **Ctrl+Y** take it back and do it again, and one flush of the engine runs it: the cube is built again from the lines (one pass), the formulas that read `Actual` are
  calculated again, and the plan is written over the new cube. Every total above the line moves by the difference.
- **Pivot** turns the table; **Measure** shows Actual, Budget, Variance (Actual − Budget of the totals) or Variance % (of the budget). A division by zero is a dash.

## Build and run

```bash
npm install                              # the browser glue (@fsharp-wasm/runtime) and Playwright

bash build/test.sh                       # the tests, under .NET
bash build/build.sh                      # compile to WebAssembly GC: dist/AccountingGrid.wasm and dist/AccountingWorkbench.wasm (or: build.sh grid | workbench)
bash build/serve.sh                      # http://127.0.0.1:8080/web/ (the grid) and /web/workbench.html (the workbench)
node tests/e2e/grid.mjs                  # the grid driven in Chromium
node tests/e2e/workbench.mjs             # the workbench driven in Chromium
node tests/perf/grid.mjs                 # what it costs, as above
```

The layers are packages at one version (`FwVersion` in `Directory.Build.targets`), the compiler is the .NET tool of `.config/dotnet-tools.json`, the browser glue the npm package of `package.json`. To build against the
latest state of the layers checked out beside this repository (AGENTS.md of the compiler repository, section 16):

```bash
eval "$(bash ../fsharp-wasm-core/tools/fw/latest.sh --export)"
bash ../fsharp-wasm-core/tools/fw/latest.sh link      # after npm install: the glue of the runtime checkout
```

| path | what it is |
|---|---|
| `src/Accounting` | the application as a library: `Ledger` (a chart of accounts, cost centres, periods and the lines, made from a seed), `Planning` (the plan as a graph: a document, the cells as a sheet, the cube as a calc), `Report` (what the charts show), `Model` (pivots, folding, tabs, keys, editing), `View` (`page` is a ledger as a page of a window, `view` the single page), `App`, `Workspace` (the tree of projects as a value), `Workbench` (the shell, the explorer, the books) |
| `src/Accounting.Browser`, `src/Accounting.Workbench.Browser` | the modules: the exports that `runtime/gfx.js` calls, and the counts and places the tests read |
| `tests/Accounting.Tests` | the ledger, the model, the workspace, the workbench and the scene, under .NET |
| `src/Accounting.Desktop` | the workbench in a native window, and without one for a script; what is kept goes to files |
| `tests/e2e/grid.mjs`, `tests/e2e/workbench.mjs`, `tests/e2e/persist.mjs`, `tests/e2e/workbench-persist.mjs`, `tests/e2e/persist-surreal.mjs`, `tests/perf/grid.mjs` | the compiled modules in Chromium: what they do, what the grid costs |

## On the desktop

`src/Accounting.Desktop` is the workbench as a program under .NET (2026-12-24): a native window (`FSharp.Graphics.Host.Window` of fsharp-wasm-graphics: Silk.NET, GLFW and the Skia canvas, the keyboard and the mouse
made into the events a browser's page gets, under the same names) around the same `Workbench`, and what a person did kept in a directory of files (`FSharp.Wasm.Store.Files`: the arrangement as `workbench.doc`, the plan of each
book as `plan%2F<id>.doc`) by the same `Keep.WorkbenchKeeper` that the browser page uses.

```bash
dotnet run --project src/Accounting.Desktop -c Release -- --dir ~/accounting-data
```

Without a window (a machine without a display, a test): `--script FILE --shot OUT.png` runs a script of events (`click`, `key`, `type`, `chord`, `wait`; see `Script.fs`) and writes what is on the screen as a PNG; the same directory
opened again shows the book and the plan that the script left (`tests/Accounting.Tests`, "The desktop host"). The window itself is run too, in a virtual display (Xvfb with Mesa's software GL; `tests/desktop/window.sh`, in CI): the mouse and the keyboard of X open a book from the tree, choose the measure from the command
palette and write a plan cell, the window is closed by the message of a window manager, the files hold the plan, and a second start opens them and leaves them as they were. What was seen on a screen is that, on software GL;
a real GPU, a window manager, a high-DPI display, the clipboard of the system and a Wayland session were not tried. (Skia crashed when the window was opened until 2026-12-25: it asks for the EGL functions by name and a GLX
context answers every name with a stub; `FSharp.Graphics.Host.Window` refuses the names of EGL now.) The universal shell with a web view (`fsharp-wasm-embedded`, which would run the compiled module and not this program) is not built.

## Not yet

- A ledger is read from a file (above), not from a server, and only by the single page: a book of the workbench is made up (a seed makes the same lines every time).
- The workspace (the tree, the names, which books are open) is in the browser's memory and gone with the page; keeping it belongs to the offline data layer of the platform, which is not there yet.
- A range of cells cannot be selected with a finger.
- A tablet has the layout of a desktop (its targets are a finger's).  A laptop with a touch screen keeps the small rows.
- The finger and the keyboard of the screen are checked in Chromium with touch events (`tests/e2e/grid.mjs`), not on a device.
- The arrow keys walk the tree beyond the part that is on show without scrolling to the row.
- Only the Budget measure of accounts by periods is written; a plan by cost centre (the cells are per account and month) is not there.
- What a person did is kept (2026-12-24, `FSharp.Wasm.Store`): the plan of the single page as the log of its steps, and of the workbench its tree and its names, the books that are open and the one on show, and the plan of
  each book as a document of its own (`plan/<id>`; a book that is closed keeps its plan and gets it back when it is opened again, a project that is deleted takes it with it). It is written a moment after the last change and
  when the page is hidden, and a reload takes it again, the undo included. **Where** is chosen by the address of the page: the browser's `localStorage` (the default), `?store=indexeddb`, or `?store=surreal&surreal=http://host:8000&ns=…&db=…`
  with a bearer token in `token` (a token in an address is for a development server). `tests/e2e/persist-surreal.mjs` runs both pages against SurrealDB in a real browser: the documents are in the database and not in the browser's
  storage, a wrong token is told and nothing is written over what could not be read. The same `Keep` (the hosts' part, in `src/Accounting/Keep.fs`) runs under .NET over a directory of files (`FSharp.Wasm.Store.Files`; tested), and
  the desktop shell that would host it (`fsharp-wasm-embedded`) is not built. There is no sign-in and no server of ours: SurrealDB is checked against the embedded engine of its Node package, not a server over the network, and
  not with an account that may only read and write; two tabs of one browser write the same keys and the last write wins.
- The plan is one mutable graph that the models of a run share (an earlier model sees the later steps): the loop only moves forward, and the tape and the undo are what go back.
- The totals of a group can be a sum, an average, the first or the last of its leaves; a minimum and a maximum are not there.
- A screen reader is told the one cell that is selected (the grid's value), not the cells: a table of a million rows cannot be in the accessibility tree. The overlay for tables belongs to the accessibility layer of the platform, which is not finished.
- Sums are floating point (exact to the cent for totals up to about 10^11).

## Contributing

Welcome. [CONTRIBUTING](https://github.com/fsharp-wasm/.github/blob/develop/CONTRIBUTING.md) is the organisation's guide and [AGENTS.md](AGENTS.md) says how the platform is worked on (the compiler comes first: a fault found here
is fixed in the compiler, not worked around here).

- **Run the tests:** `bash build/test.sh` (under .NET); `node tests/e2e/grid.mjs`, `workbench.mjs`, `persist.mjs`, `workbench-persist.mjs` and `persist-surreal.mjs` for the compiled modules in Chromium.
- **A good first contribution:** A measure or a formula over the ledger, with a test against a hand-computed answer. Issues labelled [`good first issue`](https://github.com/fsharp-wasm/fsharp-wasm-accounting/labels/good%20first%20issue) are the places to start.
- **A change** goes to `develop` as a pull request, with a test that fails without it. Open an issue first for anything larger than a fix.

## License

[Apache-2.0](LICENSE).

## The charts of the forecast

`src/Forecast.Charts` (namespace `ForecastApp.Plots`) holds the charts of a forecast as data: revenue and EBITDA by quarter, cash by month with the month it runs out, the bridge from revenue to net income of a year, and the cash of every scenario. `Numbers` reads the numbers off a book, `Figures` turns them into a `Spec` of FSharp.Graphics.Plot, and `Board` keeps the charts on the data graph (FSharp.Graphics.Charts.Live), so that they move to new numbers. The entry point is `board.Scene(key, spec, colors, w, h)`, with `board.Advance now` in the host's frame (true: draw again).
