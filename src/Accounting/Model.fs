namespace Accounting

open FSharp.Math
open FSharp.Wasm.Frame
open FSharp.Wasm.Formula
open FSharp.Wasm.Data
open FSharp.Wasm.Edit
open FSharp.Wasm.Elmish
open FSharp.Gui

/// Two dimensions of the ledger set against each other.
type Pivot = { Title: string; RowDim: int; ColDim: int }

module Pivots =
    let all : Pivot[] =
        [| { Title = "Accounts × Periods"; RowDim = Ledger.Accounts; ColDim = Ledger.Periods }
           { Title = "Cost centres × Periods"; RowDim = Ledger.Centres; ColDim = Ledger.Periods }
           { Title = "Periods × Accounts"; RowDim = Ledger.Periods; ColDim = Ledger.Accounts }
           { Title = "Accounts × Cost centres"; RowDim = Ledger.Accounts; ColDim = Ledger.Centres } |]

/// The lines behind one cell of the pivot, in a tab of their own.
type Detail =
    { Id: string
      Title: string
      /// the positions of the journal lines
      Entries: int[]
      Grid: Grid.State }

/// A cell of the plan being written: the budget of an account in a month (their leaves), and the text typed so far, with its caret and its selection.
type Edit =
    { Account: int; Period: int; Buf: TextBuf }
    member e.Text = e.Buf.Text

/// A booked amount being corrected: the journal line (its position in the ledger), and the text typed so far, with its caret and its selection.
type LineEdit =
    { Line: int; Buf: TextBuf }
    member e.Text = e.Buf.Text

/// When a finger starts to write a cell (a plan cell, the booked amount of a line).  A mouse writes by typing either way.
[<RequireQualifiedAccess>]
type TypeOn =
    /// the tap that selects the cell opens the keyboard of the screen; a tap on the selected cell opens what is behind it, as a click does
    | FirstTap
    /// the first tap selects; a tap on the selected cell writes it
    | SecondTap

module TypeOn =
    /// The setting as a host writes it (the address of a page): "second-tap", else the first tap.
    let ofName (name: string) : TypeOn = if name = "second-tap" then TypeOn.SecondTap else TypeOn.FirstTap

/// A column of the lines behind a cell.
[<RequireQualifiedAccess>]
type LineColumn =
    | Account
    | CostCentre
    | Reference
    | Actual
    | Budget

module LineColumn =
    let standard : LineColumn[] = [| LineColumn.Account; LineColumn.CostCentre; LineColumn.Reference; LineColumn.Actual; LineColumn.Budget |]

    let title (column: LineColumn) : string =
        match column with
        | LineColumn.Account -> "Account"
        | LineColumn.CostCentre -> "Cost centre"
        | LineColumn.Reference -> "Reference"
        | LineColumn.Actual -> "Actual"
        | LineColumn.Budget -> "Budget"

    let private name (column: LineColumn) : string =
        match column with
        | LineColumn.CostCentre -> "centre"
        | other -> (title other).ToLower()

    /// The order as a host writes it, "actual,account": the columns named come first, in that order, and the others follow as they stand.  None is lost, and an unknown name is passed over.
    let ofNames (names: string) : LineColumn[] =
        let named =
            names.Split(',')
            |> Array.choose (fun n -> standard |> Array.tryFind (fun c -> name c = n.Trim().ToLower()))
            |> Array.distinct
        Array.append named (standard |> Array.filter (fun c -> not (Array.contains c named)))

/// What a host may set of a ledger.
type Settings =
    { TypeOn: TypeOn
      /// the columns of the lines behind a cell, in their order
      LineColumns: LineColumn[] }

module Settings =
    let standard : Settings = { TypeOn = TypeOn.FirstTap; LineColumns = LineColumn.standard }

    /// The settings that the address of a page asks for, `?keyboard=second-tap&columns=actual`: `param` reads a parameter of it, "" when it is not there.
    let ofQuery (param: string -> string) : Settings = { TypeOn = TypeOn.ofName (param "keyboard"); LineColumns = LineColumn.ofNames (param "columns") }

/// What a step of the plan did, for the status line: the cell, how many cells came out with another value (the cell itself, and what reads it), and what the engine did for it: how many
/// calcs the step reached and how many of those it ran (the rest came out the same and were left alone).
type Recalc = { Cell: string; Changed: int; Reached: int; Ran: int }

type Model =
    { Facts: Facts
      /// the day of the month of every journal line (`Journal`)
      Days: byte[]
      /// "" for the made-up ledger, else what tells the file that was opened from another (`JournalFile.fingerprint`)
      Source: string
      Pivot: int
      /// the cube as the table shows it: the facts for the two dimensions with the plan written over the Budget measure (a snapshot of `G.Cube` after the last step)
      Cube: Cube
      /// the plan as a graph: the text of the cells, the formulas, the cube, the tape and the undo.  It is changed only by `update`.
      G: Planning
      /// the cell being written, when there is one
      Editing: Edit option
      /// the booked amount of a journal line being corrected, when there is one
      Correcting: LineEdit option
      /// how many steps are on the tape: what tells a model after a step from one before it
      Steps: int
      /// the steps of the plan, the newest first: what is saved (`PlanLog`) and what replaying gives the plan back
      Log: PlanOp list
      /// how many steps the log holds (a stamp that an autosave can ask for every frame without walking the list)
      Logged: int
      /// something to tell that is no step: a saved plan that could not be read
      Notice: string
      LastRecalc: Recalc option
      /// the index of the measure shown: Actual, Budget, Variance, Variance %
      Measure: int
      /// which nodes of the two trees are open, by node number (node 0, the total, included)
      RowOpen: bool[]
      ColOpen: bool[]
      /// the nodes that are shown, in order
      Rows: int[]
      Cols: int[]
      Main: Grid.State
      /// the table of the steps on the tape
      HistoryGrid: Grid.State
      Details: Detail list
      /// "pivot", "history", "charts", or the id of a detail
      Tab: string
      /// the chart on show in the Charts tab, and of which year (an index of `Report.years`)
      Chart: Chart
      Year: int
      /// where the pointer is over the chart (local to it)
      ChartPointer: Vec2 option
      /// the list of pivots is open (a page too narrow for their buttons has them in a list)
      PivotMenu: bool
      /// the costs of the cost centres for the map, with the version of the ledger's corrections they were built from
      Costs: (int * Cube) option
      Viewport: Vec2
      Settings: Settings
      /// whether the screen's own pointer is a finger, as the host first said it: the rows of the tables go by it, and do not change under a later touch
      Thumb: bool voption
      /// Shift is held: the host's `UiState` tracks it (one state for everything on the canvas), and tells the table with `UiMsg(UiMsg.Shift _)`
      Shift: bool
      /// what making the lines and building the cube took, in milliseconds (the host measures)
      GenMs: float
      CubeMs: float }

type Msg =
    | UiMsg of UiMsg
    | Resize of Vec2
    /// what the host sets
    | Configure of Settings
    | SetPivot of int
    | TogglePivots
    | SetMeasure of int
    /// a row or a column that is a total, by its place among the lines that are shown: open it or fold it
    | ToggleRow of int
    | ToggleCol of int
    /// open every group (true), or fold everything to the first level (false)
    | Fold of bool
    | GridState of tab: string * Grid.State
    | OpenCell of row: int * col: int
    | Select of string
    | Close of string
    | Key of string
    /// start writing the plan cell that is selected (with its text, or with this text instead)
    | BeginEdit of string option
    | EditText of string
    /// a text from the clipboard: into the line that is being written, or, in a cell of the plan, written as it is
    | Pasted of string
    /// the text that was saved for this plan (the host loaded it): its steps are taken again on a plan that has had none
    | Restore of string
    /// something for the status line that the host knows (the plan could not be saved); "" takes it away
    | Notify of string
    /// ask the person for a journal file (`Services.OpenFile`)
    | AskLedger
    /// the text of the journal file that was chosen
    | OpenLedger of text: string
    /// hand the journal as a file to the person (`Services.SaveFile`)
    | SaveLedger
    /// the caret goes to this place of the line that is being written (a press in it), and with `true` the selection is extended to it (a drag)
    | Caret of int * bool
    | CommitEdit
    | CancelEdit
    | Undo
    | Redo
    | ShowChart of Chart
    | ShowYear of int
    | ChartPointer of Vec2 option
    /// a part of the chart was pressed: the names of the data it is about
    | ChartPick of string[]

/// What the program asks of its host (`Cmd.Call`).
module Services =
    /// request: what the file dialog offers; the reply is the text of the file that was chosen
    [<Literal>]
    let OpenFile = "file.open"
    /// request: the text of the file to hand to the person
    [<Literal>]
    let SaveFile = "file.save"

module Layout =
    let pad = 16.0f
    let titleY = 12.0f
    /// the buttons beside the heading of the single page
    let filesY = 8.0f
    let pivotsY = 54.0f
    let measuresY = 98.0f
    /// the bar that shows the plan cell that is selected and the text being typed into it
    let formulaY = 142.0f
    let tabsY = 186.0f
    let statusH = 30.0f

    /// Where the table is, for a canvas of `viewport`.
    let gridRect (viewport: Vec2) : Rect =
        let y = tabsY + 38.0f
        Rect.create pad y (max 200.0f (viewport.X - 2.0f * pad)) (max 120.0f (viewport.Y - y - statusH - pad))

    /// A page narrower than this is a phone's: its rows are as high as a thumb.  (Narrower than a book beside the tree of a small desktop window, which a mouse works.)
    let private phoneBelow = 480.0f

    /// A table of `rows` by `cols` in its place on a canvas of `viewport`: the row header no wider than leaves room for one column beside it, so that a narrow page shows figures and not
    /// only their names, and on a phone or for a `thumb` rows that a thumb hits.
    let frame (viewport: Vec2) (thumb: bool) (metrics: Grid.Metrics) (rows: int) (cols: int) : Grid.Frame =
        let r = gridRect viewport
        { Rows = rows; Cols = cols; Width = r.W; Height = r.H
          Metrics =
            { metrics with
                HeaderWidth = min metrics.HeaderWidth (max 120.0f (r.W - metrics.ColWidth))
                RowHeight = if thumb || viewport.X < phoneBelow then max metrics.RowHeight 44.0f else metrics.RowHeight } }

    /// The totals of a million lines are nine digits and two decimals: a column wide enough for them.
    let mainMetrics : Grid.Metrics = { Grid.metrics with ColWidth = 136.0f }

    /// The lines behind a cell are wider columns and a narrow row header (the date).
    let detailMetrics : Grid.Metrics = { Grid.metrics with ColWidth = 150.0f; HeaderWidth = 120.0f }

    /// The steps on the tape: the step is the line header, so it is wide, and four small columns say what the engine did for it.
    let historyMetrics : Grid.Metrics = { Grid.metrics with ColWidth = 110.0f; HeaderWidth = 340.0f }
    let historyColumns = [| "Reached"; "Ran"; "Left alone"; "Changed" |]

module Model =

    let private measureNames = [| "Actual"; "Budget"; "Variance"; "Variance %" |]
    let measureName (i: int) : string = measureNames.[i]
    /// The name where there is little room.
    let measureShort (i: int) : string = [| "Actual"; "Budget"; "Var."; "Var. %" |].[i]
    let measureCount = measureNames.Length

    /// Open as far as the levels given: the total and the first `levels` levels.
    let private openTo (tree: Hierarchy) (levels: int) : bool[] = tree.Nodes |> Array.map (fun n -> n.Level < levels)

    /// The nodes that are shown: the total, and below it what is open.  A total that is folded is one line.
    let private visible (tree: Hierarchy) (isOpen: bool[]) : int[] =
        if isOpen.[0] then Array.append [| 0 |] (Hierarchy.visible tree (fun i -> isOpen.[i])) else [| 0 |]

    let private frameOf (m: Model) = Layout.frame m.Viewport (m.Thumb = ValueSome true)

    let mainFrame (m: Model) : Grid.Frame = frameOf m Layout.mainMetrics m.Rows.Length m.Cols.Length

    /// The steps on the tape, the newest first.
    let historyFrame (m: Model) : Grid.Frame = frameOf m Layout.historyMetrics m.Steps Layout.historyColumns.Length

    let detailFrame (m: Model) (d: Detail) : Grid.Frame = frameOf m Layout.detailMetrics d.Entries.Length m.Settings.LineColumns.Length

    let private nodeLabel (tree: Hierarchy) (id: int) : string = if id = 0 then "Total" else tree.Nodes.[id].Label

    // ── the plan: what a person writes into the budget of an account in a month ──
    module Plan =
        /// The grids that show the plan are the ones of accounts and months, either way round; the others show the budget of the ledger.
        let pivotHasPlan (pivot: int) : bool = pivot = 0 || pivot = 2

        /// The account and the month (their leaves) of the cell at a place of the grid, when that is a cell of the plan: the Budget measure, a leaf on both axes.
        let leafAt (m: Model) (r: int) (c: int) : (int * int) option =
            if m.Tab = "pivot" && m.Measure = 1 && pivotHasPlan m.Pivot && r >= 0 && c >= 0 && r < m.Rows.Length && c < m.Cols.Length && m.Rows.[r] <> 0 && m.Cols.[c] <> 0 then
                let rn = m.Cube.RowTree.Nodes.[m.Rows.[r]]
                let cn = m.Cube.ColTree.Nodes.[m.Cols.[c]]
                if rn.Children.Length = 0 && cn.Children.Length = 0 then (if m.Pivot = 0 then Some (rn.Lo, cn.Lo) else Some (cn.Lo, rn.Lo)) else None
            else None

        /// The cell of the plan that is selected, when there is one.
        let selected (m: Model) : (int * int) option =
            match m.Main.Selected with
            | Some (r, c) -> leafAt m r c
            | None -> None

        /// The cells of the plan inside the range that is selected, with their place in the table: row, column, account, month.  A range of other cells (the totals, the other measures) has none.
        let inRange (m: Model) : (int * int * int * int) list =
            match Grid.span m.Main with
            | Some(r0, c0, r1, c1) when m.Tab = "pivot" ->
                [ for r in r0 .. r1 do
                    for c in c0 .. c1 do
                        match leafAt m r c with
                        | Some(account, period) -> yield (r, c, account, period)
                        | None -> () ]
            | _ -> []

        let cellName (m: Model) (account: int) (period: int) : string =
            Ledger.leafLabel m.Facts Ledger.Accounts account + " · " + Ledger.leafLabel m.Facts Ledger.Periods period

    // ── the ledger: the booked amount of a journal line, corrected in the tab of the lines ──
    module Lines =
        /// The reference of a journal line, as its tab shows it.
        let reference (line: int) : string = "INV-" + string (100000 + line)

        /// The journal line whose booked amount (the Actual column) is selected in the tab that is on show.
        let selected (m: Model) : int option =
            match m.Details |> List.tryFind (fun d -> d.Id = m.Tab) with
            | Some d ->
                (match d.Grid.Selected with
                 | Some (r, c) when r >= 0 && r < d.Entries.Length && c >= 0 && c < m.Settings.LineColumns.Length && m.Settings.LineColumns.[c] = LineColumn.Actual -> Some d.Entries.[r]
                 | _ -> None)
            | None -> None

    // ── the lines and the cells, as the grid asks for them ──
    module Table =
        let rowLine (m: Model) (i: int) : Grid.Line =
            let n = m.Cube.RowTree.Nodes.[m.Rows.[i]]
            { Label = nodeLabel m.Cube.RowTree n.Id; Level = n.Level + 1; Group = n.Children.Length > 0; Open = m.RowOpen.[n.Id] }

        let colLine (m: Model) (i: int) : Grid.Line =
            let n = m.Cube.ColTree.Nodes.[m.Cols.[i]]
            { Label = nodeLabel m.Cube.ColTree n.Id; Level = n.Level + 1; Group = n.Children.Length > 0; Open = m.ColOpen.[n.Id] }

        let cell (m: Model) (r: int) (c: int) : Grid.Cell =
            match Plan.leafAt m r c with
            | Some (account, period) when Planning.source m.G account period <> "" ->
                // a cell of the plan: its value (a formula is marked ƒ, a number that was typed •), or the error it is
                let at = Planning.cellAt account period
                let marked = (if m.G.Sheet.Formula(at).IsSome then "ƒ " else "• ")
                (match m.G.Sheet.Peek(at) with
                 | Number n -> { Text = marked + Format.amount n; Muted = false; Left = false }
                 | v -> { Text = marked + Value.toText v; Muted = false; Left = false })
            | _ ->
                let v = Cube.value m.Cube m.Measure m.Rows.[r] m.Cols.[c]
                { Text = Format.amount v; Muted = (v = 0.0); Left = false }

        /// The step in line `i` of the history (the newest is the first): its number and what was done.
        let historyRow (tape: FSharp.Wasm.Graph.Entry[]) (i: int) : Grid.Line =
            let e = tape.[tape.Length - 1 - i]
            { Label = string e.Number + "  " + e.Label + (if e.Remote then "  (from elsewhere)" else ""); Level = 0; Group = false; Open = false }

        let historyCol (c: int) : Grid.Line = { Label = Layout.historyColumns.[c]; Level = 0; Group = false; Open = false }

        /// What the engine did for a step: the calcs it reached, how many of them ran, how many it left alone because they came out the same, and how many came out with another value.
        let historyCell (tape: FSharp.Wasm.Graph.Entry[]) (r: int) (c: int) : Grid.Cell =
            let f = tape.[tape.Length - 1 - r].Flushed
            let n = match c with 0 -> f.Reached | 1 -> f.Ran | 2 -> f.Reached - f.Ran | _ -> f.Changed
            { Text = string n; Muted = (n = 0); Left = false }

        let detailRow (m: Model) (d: Detail) (i: int) : Grid.Line =
            { Label = Ledger.dateOf m.Facts m.Days.[d.Entries.[i]] d.Entries.[i]; Level = 0; Group = false; Open = false }

        let detailCol (m: Model) (c: int) : Grid.Line = { Label = LineColumn.title m.Settings.LineColumns.[c]; Level = 0; Group = false; Open = false }

        let detailCell (m: Model) (d: Detail) (r: int) (c: int) : Grid.Cell =
            let line = d.Entries.[r]
            let f = m.Facts
            match m.Settings.LineColumns.[c] with
            | LineColumn.Account -> { Text = Ledger.leafLabel f Ledger.Accounts f.Dimensions.[Ledger.Accounts].Leaf.[line]; Muted = false; Left = true }
            | LineColumn.CostCentre -> { Text = Ledger.leafLabel f Ledger.Centres f.Dimensions.[Ledger.Centres].Leaf.[line]; Muted = false; Left = true }
            | LineColumn.Reference -> { Text = Lines.reference line; Muted = true; Left = true }
            | LineColumn.Actual -> { Text = (if Planning.isCorrected m.G line then "• " else "") + Format.amount f.Values.[0].[line]; Muted = false; Left = false }
            | LineColumn.Budget -> { Text = Format.amount f.Values.[1].[line]; Muted = true; Left = false }

    let private clampSelection (rows: int) (cols: int) (s: Grid.State) : Grid.State =
        match s.Selected with
        | Some(r, c) when rows > 0 && cols > 0 -> { s with Selected = Some(min r (rows - 1), min c (cols - 1)) }
        | Some _ -> { s with Selected = None }
        | None -> s

    /// The lines and columns that are shown again, after something was opened, folded or turned; the table keeps its place where it still has one.
    let private reflow (m: Model) : Model =
        let m1 = { m with Rows = visible m.Cube.RowTree m.RowOpen; Cols = visible m.Cube.ColTree m.ColOpen }
        { m1 with Main = Grid.clamp (mainFrame m1) (clampSelection m1.Rows.Length m1.Cols.Length m1.Main) }

    /// A table is held inside its window: after the window changed size, and after a tab was opened.
    let private fit (m: Model) : Model =
        let m1 = { m with Main = Grid.clamp (mainFrame m) m.Main; HistoryGrid = Grid.clamp (historyFrame m) m.HistoryGrid }
        { m1 with Details = m1.Details |> List.map (fun d -> { d with Grid = Grid.clamp (detailFrame m1 d) d.Grid }) }

    /// The table turned to another pivot: the graph has built the cube for the new axes (and written the plan over it), the lines are the first levels again.
    let private turned (m: Model) (pivot: int) : Model =
        let cube = m.G.Cube.Peek
        reflow
            { m with
                Pivot = pivot
                Cube = cube
                Editing = None
                RowOpen = openTo cube.RowTree 1
                ColOpen = openTo cube.ColTree 1
                Main = Grid.start
                Details = []
                Tab = "pivot" }

    /// The application over a journal that took `genMs` to make or to read.
    let private over (journal: Journal) (genMs: float) (clock: unit -> float) : Model =
        let t1 = clock ()
        let g = Planning.create journal.Facts Ledger.formulas
        let cube = g.Cube.Peek
        let t2 = clock ()
        let m =
            { Facts = journal.Facts
              Days = journal.Days
              Source = ""
              Pivot = 0
              Cube = cube
              G = g
              Editing = None
              Correcting = None
              Steps = 0
              Log = []
              Logged = 0
              Notice = ""
              LastRecalc = None
              Measure = 0
              RowOpen = openTo cube.RowTree 1
              ColOpen = openTo cube.ColTree 1
              Rows = [||]
              Cols = [||]
              Main = Grid.start
              HistoryGrid = Grid.start
              Details = []
              Tab = "pivot"
              Chart = Flow
              Year = 0
              ChartPointer = None
              Settings = Settings.standard
              Thumb = ValueNone
              PivotMenu = false
              Costs = None
              Viewport = Vec2.create 1280.0f 800.0f
              Shift = false
              GenMs = genMs
              CubeMs = t2 - t1 }
        reflow m

    /// A fresh application over `lines` journal lines made from `seed` (a ledger of its own: two seeds are two companies).  `clock` reads milliseconds (the host's `Gfx.now`, a Stopwatch under .NET):
    /// it times the two steps that cost something.
    let initWith (lines: int) (seed: uint32) (clock: unit -> float) : Model * Cmd<Msg> =
        let t0 = clock ()
        let journal = Ledger.journal lines seed
        over journal (clock () - t0) clock, Cmd.none

    /// The ledger of the single-page grid: the seed that its screenshots and tests have always had.
    let init (lines: int) (clock: unit -> float) : Model * Cmd<Msg> = initWith lines 20261123u clock

    let private shortened (s: string) : string = if s.Length > 18 then s.Substring(0, 17) + "…" else s

    /// Lines in a tab of their own (the tab that is already open for them, when there is one).  At most six tabs of lines are kept: the oldest goes.
    let private openLines (m: Model) (id: string) (row: string) (col: string) (entries: unit -> int[]) : Model =
        if m.Details |> List.exists (fun d -> d.Id = id) then { m with Tab = id }
        else
            let d = { Id = id; Title = shortened row + " · " + shortened col; Entries = entries (); Grid = Grid.start }
            let kept = if m.Details.Length >= 6 then List.tail m.Details else m.Details
            { m with Details = kept @ [ d ]; Tab = id }

    /// The lines behind a cell.
    let private openCell (m: Model) (r: int) (c: int) : Model =
        if r >= m.Rows.Length || c >= m.Cols.Length then m
        else
            let p = Pivots.all.[m.Pivot]
            let rowNode = m.Rows.[r]
            let colNode = m.Cols.[c]
            openLines m ("d" + string m.Pivot + ":" + string rowNode + ":" + string colNode) (nodeLabel m.Cube.RowTree rowNode) (nodeLabel m.Cube.ColTree colNode)
                (fun () -> Facts.entries m.Facts p.RowDim rowNode p.ColDim colNode)

    /// The lines behind a part of the chart that is on show.
    let private openPart (m: Model) (names: string[]) : Model =
        match Report.picked m.Facts m.Chart names with
        | Some(dim, node) ->
            let period = Report.period m.Facts.Dimensions.[Ledger.Periods].Tree m.Year
            { openLines m ("c" + string dim + ":" + string node + ":" + string period) m.Facts.Dimensions.[dim].Tree.Nodes.[node].Label (Report.years m.Facts).[m.Year]
                  (fun () -> Report.lines m.Facts dim node period) with ChartPointer = None }
        | None -> m

    /// The costs of the cost centres are built when the map is on show and the ledger has been corrected since (or they were never built).
    let private charted (m: Model) : Model =
        let version = m.G.Ledger.Peek
        match m.Tab, m.Chart, m.Costs with
        | "charts", Places, Some(built, _) when built = version -> m
        | "charts", Places, _ -> { m with Costs = Some(version, Report.costs m.Facts) }
        | _ -> m

    let private closeTab (m: Model) (id: string) : Model =
        let rest = m.Details |> List.filter (fun d -> d.Id <> id)
        { m with Details = rest; Tab = (if m.Tab = id then "pivot" else m.Tab) }

    let private toggle (isOpen: bool[]) (node: int) : bool[] = isOpen |> Array.mapi (fun i o -> if i = node then not o else o)

    // ── writing the plan: every step is a step on the tape of the graph ──

    /// The text a cell starts with when it is opened for editing: what was written into it, or the budget of the ledger in whole cents.
    let private startText (m: Model) (account: int) (period: int) : string =
        let written = Planning.source m.G account period
        if written <> "" then written else Format.editable (Cube.leaf m.G.Base.Peek 1 account period)

    let private beginEdit (m: Model) (initial: string option) : Model =
        match Plan.selected m with
        | Some (account, period) ->
            { m with Editing = Some { Account = account; Period = period; Buf = (match initial with Some t -> TextBuf.insert t TextBuf.empty | None -> TextBuf.create (startText m account period)) } }
        | None -> m

    /// The model after a step of the graph: the cube it made, the step on the tape, and what the engine did for it (the status line says it).
    let private stepped (m: Model) (cell: string) (result: (FSharp.Wasm.Graph.Applied * int) option) : Model =
        match result with
        | None -> m
        | Some (a, changed) ->
            { m with
                Cube = m.G.Cube.Peek
                Steps = (Planning.tape m.G).Length
                LastRecalc = Some { Cell = cell; Changed = changed; Reached = a.Flushed.Reached; Ran = a.Flushed.Ran } }

    /// The model after a step that is logged: `stepped`, and the step is the newest of the log (nothing is logged when the graph took no step).
    let private logged (op: PlanOp) (m: Model) (cell: string) (result: (FSharp.Wasm.Graph.Applied * int) option) : Model =
        let next = stepped m cell result
        if result.IsSome then { next with Log = op :: next.Log; Logged = next.Logged + 1 } else next

    /// Keep what was typed: one step on the tape (nothing when it is what the cell holds).
    let private commitEdit (m: Model) : Model =
        match m.Editing with
        | Some e ->
            let cell = Plan.cellName m e.Account e.Period
            // a cell that is kept as it was opened is no step: the budget of the ledger is not written over itself
            if Planning.source m.G e.Account e.Period = e.Text || startText m e.Account e.Period = e.Text then { m with Editing = None }
            else
                let label = cell + " = " + e.Text
                logged (WriteCells(label, [ (e.Account, e.Period, e.Text) ])) { m with Editing = None } cell (Some (Planning.write m.G label e.Account e.Period e.Text))
        | None -> m

    /// The label of the last step on the tape: what undo and redo name in the status line.
    let private lastLabel (m: Model) : string =
        match Array.tryLast (Planning.tape m.G) with
        | Some entry -> entry.Label
        | None -> ""

    let private undoEdit (m: Model) : Model =
        let r = Planning.undo m.G
        logged UndoStep { m with Editing = None; Correcting = None } (lastLabel m) r

    let private redoEdit (m: Model) : Model =
        let r = Planning.redo m.G
        logged RedoStep { m with Editing = None; Correcting = None } (lastLabel m) r

    /// Write texts into cells of the plan as one step on the tape.  A cell that already holds the text is left alone; with nothing left to write there is no step.  `what` is how the status line and the
    /// tape name it.
    let private writeCells (m: Model) (what: string) (cells: (int * int * string) list) : Model =
        match cells |> List.filter (fun (account, period, text) -> Planning.source m.G account period <> text) with
        | [] -> m
        | changed -> logged (WriteCells(what, changed)) m what (Some(Planning.writeMany m.G what changed))

    /// Empty the cells of the plan that are selected, a range at once: the ledger's budget is there again.
    let private clearPlanCells (m: Model) : Model =
        match Plan.inRange m with
        | [ (_, _, account, period) ] -> writeCells m (Plan.cellName m account period + " cleared") [ (account, period, "") ]
        | cells -> writeCells m (sprintf "%d cells cleared" cells.Length) [ for (_, _, account, period) in cells -> (account, period, "") ]

    /// What the cell at a place of the table says as plain text, for the clipboard: a cell of the plan what was written into it (or the budget of the ledger as a number), another cell its number.
    let private plainText (m: Model) (r: int) (c: int) : string =
        match Plan.leafAt m r c with
        | Some(account, period) -> startText m account period
        | None -> Format.editable (Cube.value m.Cube m.Measure m.Rows.[r] m.Cols.[c])

    /// A range of the table as the text a spreadsheet copies: a line for every row, a tab between the cells.
    let private rangeText (m: Model) : string option =
        match Grid.span m.Main with
        | Some(r0, c0, r1, c1) when m.Tab = "pivot" && Grid.selectedCount m.Main > 1 ->
            Some(Csv.writeWith '\t' [| for r in r0 .. r1 -> [| for c in c0 .. c1 -> plainText m r c |] |])
        | _ -> None

    /// Fill what the first row of the range holds down over the rest of it, or what is to the left of the first column to the right (a lone cell takes what is above it, or to its left): one step.
    /// A formula is copied as it is written: it names the cell it stands in (`Actual`, `Budget`), so it reads the cell it is filled into.
    let private fill (down: bool) (m: Model) : Model =
        match Grid.span m.Main with
        | Some(r0, c0, r1, c1) when m.Tab = "pivot" ->
            let single = r0 = r1 && c0 = c1
            let source (r: int) (c: int) : string option =
                match Plan.leafAt m r c with
                | Some(account, period) -> Some(startText m account period)
                | None -> None
            let cells =
                [ for r in r0 .. r1 do
                    for c in c0 .. c1 do
                        let fromR, fromC = if down then ((if single then r - 1 else r0), c) else (r, (if single then c - 1 else c0))
                        if (r, c) <> (fromR, fromC) && fromR >= 0 && fromC >= 0 then
                            match source fromR fromC, Plan.leafAt m r c with
                            | Some text, Some(account, period) -> yield (account, period, text)
                            | _ -> () ]
            writeCells m (sprintf "Filled %d cells %s" cells.Length (if down then "down" else "right")) cells
        | _ -> m

    // ── correcting the ledger: every correction of a booked amount is a step on the same tape ──

    /// What the ledger holds as the booked amount of a journal line now, as the text a correction starts with.
    let private amountText (m: Model) (line: int) : string = Format.editable m.Facts.Values.[0].[line]

    let private beginCorrection (m: Model) (initial: string option) : Model =
        match Lines.selected m with
        | Some line -> { m with Correcting = Some { Line = line; Buf = (match initial with Some t -> TextBuf.insert t TextBuf.empty | None -> TextBuf.create (amountText m line)) } }
        | None -> m

    /// Keep what was typed: one step on the tape, nothing when it is the amount that the line has.  Text that is not a number stays open, to be written again.  An amount is in whole cents.
    let private commitCorrection (m: Model) : Model =
        match m.Correcting with
        | Some e ->
            (match Numbers.parseFloat (e.Text.Trim()) with
             | Some typed ->
                let amount = floor (typed * 100.0 + 0.5) / 100.0
                if amount = m.Facts.Values.[0].[e.Line] then { m with Correcting = None }
                else
                    let label = Lines.reference e.Line + " Actual = " + Format.amount amount
                    logged (CorrectLine(label, e.Line, amount)) { m with Correcting = None } label (Some (Planning.correct m.G label e.Line amount))
             | None -> m)
        | None -> m

    /// Take the correction of the selected line back: the ledger's amount stands again, as a step that can be undone.
    let private uncorrectLine (m: Model) : Model =
        match Lines.selected m with
        | Some line when Planning.isCorrected m.G line ->
            let label = Lines.reference line + " Actual back to the ledger"
            logged (UncorrectLine(label, line)) m label (Some (Planning.uncorrect m.G label line))
        | _ -> m

    /// What a key does while a booked amount is being corrected: the keys of the line of text, Enter keeps it, Escape throws it away.
    let private correctKey (m: Model) (e: LineEdit) (k: string) : Model =
        match k with
        | "Enter" -> commitCorrection m
        | "Escape" -> { m with Correcting = None }
        | _ -> (match TextBuf.key m.Shift k e.Buf with Some b -> { m with Correcting = Some { e with Buf = b } } | None -> m)

    /// What a key does while a cell is being written: the keys of the line of text, Enter and Tab keep it, Escape throws it away.
    let private editKey (m: Model) (e: Edit) (k: string) : Model =
        match k with
        | "Enter" -> commitEdit m
        | "Escape" -> { m with Editing = None }
        | "Tab" ->
            let m1 = commitEdit m
            (match Grid.key (mainFrame m1) false "Right" m1.Main with
             | Grid.Moved s -> { m1 with Main = s }
             | _ -> m1)
        | _ -> (match TextBuf.key m.Shift k e.Buf with Some b -> { m with Editing = Some { e with Buf = b } } | None -> m)

    /// What goes on the clipboard for a copy: the selected text of the line that is being written; with none being written, the text of the selected cell (what it was written as, or the
    /// budget of the ledger) or the amount of the selected line.  `None` when there is nothing to copy.
    let clipboardText (m: Model) : string option =
        let nonEmpty (t: string) = if t = "" then None else Some t
        match m.Editing, m.Correcting with
        | Some e, _ -> nonEmpty (TextBuf.selected e.Buf)
        | None, Some c -> nonEmpty (TextBuf.selected c.Buf)
        | None, None ->
            match Plan.selected m with
            | Some (account, period) -> (match rangeText m with Some t -> Some t | None -> nonEmpty (startText m account period))
            | None -> (match rangeText m with Some t -> Some t | None -> (match Lines.selected m with Some line -> nonEmpty (amountText m line) | None -> None))

    /// A block of text from the clipboard (what a spreadsheet copies: lines of cells with tabs between them) goes into the cells of the plan from the first cell of the selection on, a cell of the
    /// plan for every cell of the block, as one step; the cells of the block that fall on a total or another measure are left out.  One value pasted over a range fills the range.  The block is
    /// then the selection.
    let private pasteBlock (m: Model) (text: string) : Model =
        match Csv.parseWith '\t' text, Grid.span m.Main with
        | Ok records, Some(r0, c0, r1, c1) when records.Length > 0 ->
            let one = records.Length = 1 && records.[0].Length = 1
            let place =
                if one then [ for r in r0 .. r1 do for c in c0 .. c1 -> (r, c, records.[0].[0]) ]
                else [ for i in 0 .. records.Length - 1 do for j in 0 .. records.[i].Length - 1 -> (r0 + i, c0 + j, records.[i].[j]) ]
            let cells = [ for (r, c, t) in place do match Plan.leafAt m r c with Some(account, period) -> yield (account, period, t.Trim()) | None -> () ]
            let rows = records.Length
            let cols = records |> Array.map (fun r -> r.Length) |> Array.max
            let landed = writeCells m (sprintf "Pasted %d cells" cells.Length) cells
            if one then landed
            else
                let last = (min (m.Rows.Length - 1) (r0 + rows - 1), min (m.Cols.Length - 1) (c0 + cols - 1))
                { landed with Main = { landed.Main with Selected = Some last; Anchor = (if last = (r0, c0) then None else Some(r0, c0)) } }
        | _ -> m

    /// A text from the clipboard.  Into the line that is being written it goes at the caret (as one line); a cell of the plan that is selected and not being written takes it as it is, as one
    /// step on the tape: the cell holds what was pasted, as if it had been typed and kept.
    let private paste (m: Model) (text: string) : Model =
        match m.Editing, m.Correcting with
        | Some e, _ -> { m with Editing = Some { e with Buf = TextBuf.insert text e.Buf } }
        | None, Some c -> { m with Correcting = Some { c with Buf = TextBuf.insert text c.Buf } }
        | None, None when m.Tab = "pivot" && (text.Contains "\t" || text.Contains "\n" || Grid.selectedCount m.Main > 1) -> pasteBlock m text
        | None, None ->
            let t = (TextBuf.line text).Trim()
            if t = "" then m
            elif (Plan.selected m).IsSome then commitEdit (beginEdit m (Some t))
            elif (Lines.selected m).IsSome then commitCorrection (beginCorrection m (Some t))
            else m

    // ── the saved plan ──

    /// Whether a step names cells and lines that this ledger has: a saved plan of another ledger is refused, not replayed into a crash.
    let private fits (m: Model) (op: PlanOp) : bool =
        let accounts = m.Facts.Dimensions.[Ledger.Accounts].Tree.Leaves
        let periods = m.Facts.Dimensions.[Ledger.Periods].Tree.Leaves
        match op with
        | WriteCells(_, cells) -> cells |> List.forall (fun (a, p, _) -> a >= 0 && a < accounts && p >= 0 && p < periods)
        | CorrectLine(_, line, _) | UncorrectLine(_, line) -> line >= 0 && line < m.Facts.Count
        | UndoStep | RedoStep -> true

    /// One step of a saved plan, taken again exactly as it was (so that it is logged again too).
    let private replayOp (m: Model) (op: PlanOp) : Model =
        match op with
        | WriteCells(label, cells) -> logged op m label (Some(Planning.writeMany m.G label cells))
        | CorrectLine(label, line, amount) -> logged op m label (Some(Planning.correct m.G label line amount))
        | UncorrectLine(label, line) -> logged op m label (Some(Planning.uncorrect m.G label line))
        | UndoStep -> logged op m (lastLabel m) (Planning.undo m.G)
        | RedoStep -> logged op m (lastLabel m) (Planning.redo m.G)

    /// A saved plan, opened: the plan, the tape and the undo come out as they were.  It is refused with a reason when it cannot be read, when it is of another ledger, or when a step has been taken
    /// already (what the person did while it was loading is not thrown away).
    let private restore (m: Model) (text: string) : Model =
        if not m.Log.IsEmpty then { m with Notice = "The saved plan was not opened: a step had been taken already." }
        else
            match PlanLog.decode text with
            | Error e -> { m with Notice = "The saved plan could not be read: " + e + "." }
            | Ok ops ->
                match ops |> List.tryFindIndex (fun op -> not (fits m op)) with
                | Some i -> { m with Notice = "The saved plan is of another ledger: its step " + string (i + 1) + " names a cell or a line that this one has not." }
                | None -> ops |> List.fold replayOp { m with Notice = ""; Editing = None; Correcting = None }

    /// What a key does to the table that is on show.
    let private gridKey (m: Model) (k: string) : Model =
        if m.Tab = "pivot" then
            match Grid.key (mainFrame m) m.Shift k m.Main with
            | Grid.Moved s -> { m with Main = s }
            | Grid.ToggleRow r -> reflow { m with RowOpen = toggle m.RowOpen m.Rows.[r] }
            | Grid.ToggleCol c -> reflow { m with ColOpen = toggle m.ColOpen m.Cols.[c] }
            | Grid.Open(r, c) -> openCell m r c
            | Grid.Ignored -> m
        elif m.Tab = "history" then
            match Grid.key (historyFrame m) m.Shift k m.HistoryGrid with
            | Grid.Moved s -> { m with HistoryGrid = s }
            | _ -> m
        else
            match m.Details |> List.tryFind (fun d -> d.Id = m.Tab) with
            | Some d ->
                (match Grid.key (detailFrame m d) m.Shift k d.Grid with
                 | Grid.Moved s -> { m with Details = m.Details |> List.map (fun x -> if x.Id = d.Id then { x with Grid = s } else x) }
                 | _ -> m)
            | None -> m

    /// A key: writing into the plan when a cell of it is being written or is selected (F2 or a character opens it, Delete empties it, Ctrl+Z and Ctrl+Y undo and redo), the same for the booked amount of a journal line
    /// in a tab of lines (Delete takes the correction back), the table's own keys otherwise.
    let private key (m: Model) (k: string) : Model =
        match m.Editing, m.Correcting with
        | Some e, _ -> editKey m e k
        | None, Some c -> correctKey m c k
        | None, None ->
            match k with
            | "Undo" -> undoEdit m
            | "Redo" -> redoEdit m
            | "F2" -> if (Lines.selected m).IsSome then beginCorrection m None else beginEdit m None
            | "Ctrl+D" -> fill true m
            | "Ctrl+R" -> fill false m
            | "Ctrl+X" when (Plan.selected m).IsSome -> clearPlanCells m
            | "Delete" when (Plan.selected m).IsSome -> clearPlanCells m
            | "Delete" when (Lines.selected m).IsSome -> uncorrectLine m
            | _ when k.Length = 1 && k <> " " && (Plan.selected m).IsSome -> beginEdit m (Some k)
            | _ when k.Length = 1 && k <> " " && (Lines.selected m).IsSome -> beginCorrection m (Some k)
            | _ -> gridKey m k

    /// What the host sets.  Columns in another order take the selection in the tabs of lines with them: the cell that was selected is another one now.
    let private configure (settings: Settings) (m: Model) : Model =
        if settings.LineColumns = m.Settings.LineColumns then { m with Settings = settings }
        else
            { m with
                Settings = settings
                Correcting = None
                Details = m.Details |> List.map (fun d -> { d with Grid = { d.Grid with Selected = None; Anchor = None } }) }

    /// The ledger of a file in the place of the one that is open: a plan of its own, the page's size and settings kept.
    let private openLedger (clock: unit -> float) (text: string) (m: Model) : Model =
        let t0 = clock ()
        match JournalFile.read text with
        | Error why -> { m with Notice = "The ledger could not be read: " + why + "." }
        | Ok journal ->
            let next = over journal (clock () - t0) clock
            fit { next with Source = JournalFile.fingerprint text; Viewport = m.Viewport; Settings = m.Settings; Thumb = m.Thumb; Shift = m.Shift }

    /// The program's step.  `clock` reads milliseconds: a turn of the table is timed (it builds the cube again, one pass over the lines).
    let update (clock: unit -> float) (m: Model) (msg: Msg) : Model * Cmd<Msg> =
        // whatever else is done closes the list of pivots
        let m =
            match msg with
            | TogglePivots | UiMsg _ | Resize _ | ChartPointer _ -> m
            | _ when m.PivotMenu -> { m with PivotMenu = false }
            | _ -> m
        let next =
            match msg with
            | TogglePivots -> { m with PivotMenu = not m.PivotMenu }
            | UiMsg(UiMsg.Shift v) -> { m with Shift = v }
            | UiMsg(UiMsg.Finger f) when m.Thumb.IsNone -> { m with Thumb = ValueSome f }
            | UiMsg _ -> m
            | Resize size -> fit { m with Viewport = size }
            | SetPivot p ->
                if p = m.Pivot then m
                else
                    let t0 = clock ()
                    let d = Pivots.all.[p]
                    Planning.turn m.G d.RowDim d.ColDim
                    let t1 = clock ()
                    { turned m p with CubeMs = t1 - t0 }
            | SetMeasure i -> { m with Measure = i; Editing = None }
            | Configure s -> configure s m
            | ToggleRow i -> if i < m.Rows.Length then reflow { m with RowOpen = toggle m.RowOpen m.Rows.[i] } else m
            | ToggleCol i -> if i < m.Cols.Length then reflow { m with ColOpen = toggle m.ColOpen m.Cols.[i] } else m
            | Fold openAll ->
                let all (tree: Hierarchy) = tree.Nodes |> Array.mapi (fun i _ -> openAll || i = 0)
                reflow { m with RowOpen = all m.Cube.RowTree; ColOpen = all m.Cube.ColTree }
            | GridState(tab, s) ->
                // moving to another cell keeps what was written
                if tab = "pivot" then (let m1 = (if m.Editing.IsSome && s.Selected <> m.Main.Selected then commitEdit m else m) in { m1 with Main = s })
                elif tab = "history" then { m with HistoryGrid = s }
                else
                    // moving to another cell keeps what was corrected
                    let moved = m.Details |> List.exists (fun d -> d.Id = tab && d.Grid.Selected <> s.Selected)
                    let m1 = if m.Correcting.IsSome && moved then commitCorrection m else m
                    { m1 with Details = m1.Details |> List.map (fun d -> if d.Id = tab then { d with Grid = s } else d) }
            | OpenCell(r, c) -> openCell m r c
            | Select id -> { m with Tab = id }
            | Close id -> closeTab m id
            | Key k -> key m k
            | BeginEdit initial -> beginEdit m initial
            | EditText t -> (match m.Editing with Some e -> { m with Editing = Some { e with Buf = TextBuf.create t } } | None -> m)
            | Pasted t -> paste m t
            | Restore text -> restore m text
            | Notify text -> { m with Notice = text }
            | Caret(i, extend) ->
                (match m.Editing, m.Correcting with
                 | Some e, _ -> { m with Editing = Some { e with Buf = TextBuf.moveTo i extend e.Buf } }
                 | None, Some c -> { m with Correcting = Some { c with Buf = TextBuf.moveTo i extend c.Buf } }
                 | None, None -> m)
            | CommitEdit -> commitEdit m
            | CancelEdit -> { m with Editing = None }
            | Undo -> undoEdit m
            | Redo -> redoEdit m
            | ShowChart chart -> { m with Chart = chart; ChartPointer = None }
            | ShowYear year -> { m with Year = year; ChartPointer = None }
            | ChartPointer at -> { m with ChartPointer = at }
            | ChartPick names -> openPart m names
            | OpenLedger text -> openLedger clock text m
            | AskLedger | SaveLedger -> m
        let asked =
            match msg with
            | AskLedger -> Cmd.call Services.OpenFile ".csv,text/csv" OpenLedger
            | SaveLedger -> Cmd.call Services.SaveFile (JournalFile.write { Facts = m.Facts; Days = m.Days }) (fun _ -> Notify "")
            | _ -> Cmd.none
        charted next, asked
