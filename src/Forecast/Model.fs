/// The state of the forecast and what a message does to it.  The `Forecast` is one mutable book over an immutable `Model` (FSharp.Wasm.Forecast): what a view shows of it
/// (folded rows, open columns, the scenario) is kept here.
namespace ForecastApp

open FSharp.Math
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Wasm.Forecast
open FSharp.Wasm.Persist

/// How deep the time axis stands open.
type Depth =
    | Years
    | Quarters
    | Months

/// The charts of the overview (their figures are those of `ForecastApp.Plots`).
[<RequireQualifiedAccess>]
type ChartKind =
    | Result
    | Cash
    | Scenarios
    | Bridge

type Page =
    | Table
    | Overview
    | PlanActual
    | SetUp
    | Checks

/// What the first page asks before a forecast is made.
type Setup = { Template: string; Name: TextBuf; Year: int }

/// The cell that is opened: the row by its code and the column by its key, so that folding does not move it.
type Target =
    { Code: string
      Col: string
      Writing: Cells.Writing option
      Buf: TextBuf }

/// The cash below zero: the first month it is, how much is missing at the worst and in which month that is.
type Shortfall =
    { First: string
      Need: float
      Lowest: string }

/// What a step back returns to.
type Step =
    { Model: FSharp.Wasm.Forecast.Model
      Budget: Forecast option
      Journal: Journal<Cycle.Event> }

/// What is kept of a sheet from one visit to the next.
type Kept =
    { Model: FSharp.Wasm.Forecast.Model
      Scenario: int
      Pinned: string list
      Period: int option
      /// The approved budget: the model and the scenario it was approved in
      Budget: (FSharp.Wasm.Forecast.Model * int) option
      Journal: Cycle.Event list
      Approver: bool }

type Sheet =
    { Forecast: Forecast
      /// Codes of the rows that are folded
      Folded: Set<string>
      /// Keys of the columns that are open
      Open: Set<string>
      Grid: Grid.State
      Page: Page
      ScenarioOpen: bool
      /// Found when the book changes, not on every frame
      Problems: Problem[]
      /// The first month that ends with less than no cash, as its column says it
      Shortfall: Shortfall option
      /// The year the key values stand for; None follows the chosen cell
      Period: int option
      Target: Target option
      /// Why what was typed was not taken
      Message: string
      /// The models before each change and the ones that were taken back: a model is a value, so a step is one
      Past: Step list
      Future: Step list
      /// The budget as it was last approved, which the forecast is compared with, and whether the table shows the differences
      Budget: Forecast option
      Variance: bool
      /// The months that are over, against the budget (or the plan without them), and where their table is scrolled to
      Variances: Variance[]
      VarianceGrid: Grid.State
      /// The moves of the budget's life, and whether this person may approve
      Journal: Journal<Cycle.Event>
      Approver: bool
      Section: Config.Section
      /// The code of the row that is being set up
      Subject: string option
      Form: Form.State
      /// The field that was not taken, and why ("" none; a button's refusal has no field)
      Refused: string * string
      /// The codes of the rows whose numbers stand on top of the table
      Pinned: string list
      SetupOffset: float32
      Chart: ChartKind
      /// The series of the chart that are switched off, and where the pointer is over it
      Hidden: string list
      Pointer: Vec2 option
      /// The cash of every scenario by month, found when a number changes: a book each
      Compare: Plots.Balances }

type State =
    { Setup: Setup
      Sheet: Sheet option
      /// The start page is on show although there is a forecast: it stays until another is created
      Starting: bool
      /// What the host has to say: the forecast cannot be saved, or what was saved cannot be read
      Notice: string
      Viewport: Vec2
      Drawer: bool }

type Msg =
    | UiMsg of UiMsg
    | Resize of Vec2
    | PickTemplate of string
    | NameText of string
    | NameCaret of int * bool
    | SetYear of int
    | Create
    | Restart
    | Back
    | Restore of Kept
    /// A move asked for; the host says when (`Advance`)
    | Request of Cycle.Move
    | Advance of Cycle.Event
    | ToggleVariance
    | Notify of string
    | Show of Page
    | Drawer of bool
    | ToggleRow of int
    | ToggleCol of int
    | SetDepth of Depth
    | FoldAll of bool
    | GridState of Grid.State
    | ToggleScenarios
    | Scenario of int
    | OpenCell of row: int * col: int
    | EditText of string
    | EditCaret of int * bool
    | Apply
    | Cancel
    | Undo
    | Redo
    | Configure of code: string
    | SetSection of Config.Section
    | FormState of Form.State
    | Commit of field: string * value: string
    | RowAction of Config.RowAction
    | CopyScenario
    | DeleteScenario
    | SetupScrolled of float32
    | PickChart of ChartKind
    | ToggleSeries of string
    | ChartPointer of Vec2 option
    | Download
    /// A file of actuals asked for, its text when it has come, and all actuals forgotten
    | ImportActuals
    | Imported of text: string
    | DropActuals
    | VarianceScrolled of Grid.State
    | Key of name: string * shift: bool
    | Typed of string

module State =
    let months = 36

    let init (year: int) : State =
        { Setup = { Template = "products"; Name = TextBuf.create "My company"; Year = year }
          Sheet = None
          Starting = false
          Notice = ""
          Viewport = Vec2.create 1200.0f 800.0f
          Drawer = false }

    /// The rows and the columns that are on show, as their indices in the forecast.
    let rows (s: Sheet) : int[] = Row.visible s.Forecast.Model.Rows (fun code -> Set.contains code s.Folded)
    /// The opening column is there when a row on show has an opening to say: the statements of a period have none.
    let cols (s: Sheet) : int[] =
        let visible = Layout.visible s.Forecast.Layout (fun key -> Set.contains key s.Open)
        if rows s |> Array.exists (fun r -> s.Forecast.Model.Rows.[r].Opening <> "") then visible
        else visible |> Array.filter (fun c -> s.Forecast.Layout.Cols.[c].Span <> Span.Opening)

    let private openAt (l: Layout) (depth: Depth) : Set<string> =
        match depth with
        | Years -> Set.empty
        | Quarters -> Set.ofList [ for y in 0 .. l.Years - 1 -> l.Cols.[Layout.yearCol l y].Key ]
        | Months ->
            Set.ofList
                [ for y in 0 .. l.Years - 1 -> l.Cols.[Layout.yearCol l y].Key
                  for q in 0 .. l.Quarters - 1 -> l.Cols.[Layout.quarterCol l q].Key ]

    /// The sections a new forecast shows folded: the statements a person reads first are open.
    let private foldedAtStart = [ "Drivers"; "Stock"; "BalanceSheet"; "CashFlow" ]

    /// What has to be found anew when a number changes.
    let private compare (f: Forecast) : Plots.Balances =
        Plots.Numbers.balances [| for i in 0 .. f.Model.Scenarios.Length - 1 -> f.Model.Scenarios.[i].Name, Forecast.create f.Model i |]

    let private checkedSheet (s: Sheet) : Sheet =
        let f = s.Forecast
        let shortfall =
            match f.Codes.TryGetValue "cash" with
            | true, row ->
                let cash = [| for m in 1 .. f.Layout.Months -> m, Forecast.number f row (Layout.monthCol m) |]
                let label (month: int) = f.Layout.Cols.[Layout.monthCol month].Label
                cash
                |> Array.tryFind (fun (_, x) -> x < -0.5)
                |> Option.map (fun (first, _) ->
                    let lowest, x = cash |> Array.minBy snd
                    { First = label first; Need = -x; Lowest = label lowest })
            | _ -> None
        let variances =
            if f.Model.Actuals.Length = 0 then [||]
            else
                let plan = s.Budget |> Option.defaultWith (fun () -> Forecast.create { f.Model with Actuals = [||] } f.Scenario)
                Actuals.against plan f
        { s with Problems = Forecast.problems f; Shortfall = shortfall; Compare = compare f; Variances = variances }

    /// A sheet of a model, looked at as a newly opened one is.
    let private sheetOf (compact: bool) (model: FSharp.Wasm.Forecast.Model) (scenario: int) : Sheet =
        let f = Forecast.create model scenario
        // a phone shows the years; a wider window has the quarters of the first year too
        let opened = if compact then Set.empty else Set.ofList [ f.Layout.Cols.[Layout.yearCol f.Layout 0].Key ]
        { Forecast = f
          Folded = Set.ofList foldedAtStart
          Open = opened
          Grid = Grid.start
          Page = Table
          ScenarioOpen = false
          Problems = [||]
          Shortfall = None
          Period = None
          Target = None
          Message = ""
          Past = []
          Future = []
          Budget = None
          Variance = false
          Variances = [||]
          VarianceGrid = Grid.start
          Journal = Journal.empty
          Approver = true
          Section = Config.ThisRow
          Subject = None
          Form = Form.start
          Refused = "", ""
          Pinned = [ "Revenue"; "EBITDAMargin"; "NetIncome"; "Cash" ]
          SetupOffset = 0.0f
          Chart = ChartKind.Result
          Hidden = []
          Pointer = None
          Compare = Plots.Numbers.balances [||] }
        |> checkedSheet

    /// A new forecast; the one that was open is a step back from it.
    let private create (compact: bool) (m: State) : State =
        let name = m.Setup.Name.Text.Trim()
        let made = sheetOf compact (Templates.make m.Setup.Template (if name = "" then "My company" else name) m.Setup.Year months) 0
        let past = match m.Sheet with Some old -> { Model = old.Forecast.Model; Budget = old.Budget; Journal = old.Journal } :: old.Past | None -> []
        { m with Sheet = Some { made with Past = past }; Starting = false }

    let private toggle (key: string) (set: Set<string>) : Set<string> = if Set.contains key set then Set.remove key set else Set.add key set

    let private onSheet (change: Sheet -> Sheet) (m: State) : State = { m with Sheet = m.Sheet |> Option.map change }

    /// The cell at a place of the table, opened: a number is selected whole, so that typing replaces it; a formula is gone on with.
    let private openCell (r: int) (c: int) (s: Sheet) : Sheet =
        let vr = rows s
        let vc = cols s
        if r >= vr.Length || c >= vc.Length then { s with Target = None }
        else
            let f = s.Forecast
            let row, col = vr.[r], vc.[c]
            // an actual is what it is, and a locked budget is not written into
            let writing = if Cycle.locked s.Journal || (Forecast.actual f row col).IsSome then None else Cells.writing f row col
            let buf =
                match writing with
                | Some(Cells.From _ as w) -> TextBuf.selectedAll (Cells.text f row w)
                | Some w -> TextBuf.create (Cells.text f row w)
                | None -> TextBuf.empty
            { s with Target = Some { Code = f.Model.Rows.[row].Code; Col = f.Layout.Cols.[col].Key; Writing = writing; Buf = buf }; Message = "" }

    /// The row and the column of the opened cell, by their indices in the forecast.
    let placeOf (s: Sheet) (t: Target) : (int * int) option =
        match s.Forecast.Codes.TryGetValue(t.Code.ToLowerInvariant()), s.Forecast.Layout.Cols |> Array.tryFindIndex (fun c -> c.Key = t.Col) with
        | (true, r), Some c -> Some(r, c)
        | _ -> None

    /// What is folded moves the lines under the selection: it is let go.
    let private unselected (s: Sheet) : Sheet = { s with Grid = { s.Grid with Selected = None; Anchor = None }; Target = None; Message = "" }

    /// A changed forecast taken as a step: what was before can be had again.
    let private taken (before: FSharp.Wasm.Forecast.Model) (next: Forecast) (s: Sheet) : Sheet =
        checkedSheet { s with Forecast = next; Target = None; Message = ""; Refused = "", ""; Past = { Model = before; Budget = s.Budget; Journal = s.Journal } :: List.truncate 99 s.Past; Future = [] }

    let private apply (s: Sheet) : Sheet =
        match s.Target with
        | Some({ Writing = Some w } as t) ->
            match placeOf s t with
            | Some(r, _) ->
                let before = s.Forecast.Model
                match Cells.write s.Forecast r w t.Buf.Text with
                | Ok next -> taken before next s
                | Error why -> { s with Message = why }
            | None -> s
        | _ -> s

    /// The row that is being set up, by its index.
    let subject (s: Sheet) : int option =
        s.Subject |> Option.bind (fun code -> match s.Forecast.Codes.TryGetValue(code.ToLowerInvariant()) with | true, r -> Some r | _ -> None)

    /// What the form of the set-up page holds.
    let fields (s: Sheet) : Form.Field list =
        let m = s.Forecast.Model
        match s.Section, subject s with
        | Config.ThisRow, Some r -> Config.rowFields m r (List.contains m.Rows.[r].Code s.Pinned)
        | Config.ThisRow, None -> []
        | Config.Company, _ -> List.append (Config.companyFields m) [ Config.periodField s.Forecast.Layout s.Period; Config.approverField s.Approver ]
        | Config.Scenarios, _ -> Config.scenarioFields m s.Forecast.Scenario

    /// A changed model taken if it is sound, else the reason at the field that asked for it.
    let private changed (field: string) (change: Result<FSharp.Wasm.Forecast.Model, string>) (s: Sheet) : Sheet =
        let before = s.Forecast.Model
        let scenario = s.Forecast.Scenario
        match change with
        | Ok next when obj.ReferenceEquals(next, before) -> { s with Refused = "", "" }
        | Ok _ when Cycle.locked s.Journal -> { s with Refused = "", "The budget is locked: return it to draft to change it." }
        | Ok next ->
            match Cells.sound next (min scenario (next.Scenarios.Length - 1)) with
            | Ok f -> taken before f s
            | Error why -> { s with Refused = field, why }
        | Error why -> { s with Refused = field, why }

    let private commit (field: string) (value: string) (s: Sheet) : Sheet =
        let m = s.Forecast.Model
        match s.Section, subject s with
        | Config.ThisRow, Some r when field = "pin" ->
            let code = m.Rows.[r].Code
            { s with Pinned = (if value = "Yes" then List.append (List.filter ((<>) code) s.Pinned) [ code ] else List.filter ((<>) code) s.Pinned) }
        | Config.ThisRow, Some r ->
            let old = m.Rows.[r].Code
            let next = changed field (Config.setRow m r (Forecast.number s.Forecast r (Layout.monthCol 1)) field value) s
            // a new name in the formulas is the same row
            if field = "code" && fst next.Refused = "" then
                let code = value.Trim()
                { next with Subject = Some code; Pinned = next.Pinned |> List.map (fun c -> if c = old then code else c) }
            else next
        // what the key values stand for is how the sheet is looked at, not a part of the model
        | Config.Company, _ when field = "period" -> { s with Period = Config.periodOf s.Forecast.Layout value }
        | Config.Company, _ when field = "approver" -> { s with Approver = (value = "Yes") }
        | Config.Company, _ -> changed field (Config.setCompany m field value) s
        | Config.Scenarios, _ -> changed field (Config.renameScenario m s.Forecast.Scenario value) s
        | _ -> s

    let private rowAction (action: Config.RowAction) (s: Sheet) : Sheet =
        let m = s.Forecast.Model
        match (match subject s with Some r -> Some r | None when action = Config.AddSection -> Some 0 | None -> None) with
        | Some r ->
            match Config.act m r action with
            | Ok(next, code) ->
                let moved = changed "" (Ok next) s
                if fst moved.Refused = "" && snd moved.Refused = "" then { moved with Subject = Some code; Form = Form.start } else moved
            | Error why -> { s with Refused = "", why }
        | None -> s

    /// The scenarios changed and one of them looked at.
    let private scenarios (next: FSharp.Wasm.Forecast.Model) (look: int) (s: Sheet) : Sheet =
        let moved = changed "" (Ok next) s
        checkedSheet { moved with Forecast = Forecast.useScenario moved.Forecast look; Form = Form.start }

    /// Back and forth between the models: a book is made of the one that is taken.
    let private step (back: bool) (s: Sheet) : Sheet =
        match (if back then s.Past else s.Future) with
        | [] -> s
        | to' :: rest ->
            let now = { Model = s.Forecast.Model; Budget = s.Budget; Journal = s.Journal }
            let scenario = min s.Forecast.Scenario (to'.Model.Scenarios.Length - 1)
            let moved =
                { s with
                    Forecast = (if obj.ReferenceEquals(to'.Model, s.Forecast.Model) then s.Forecast else Forecast.create to'.Model scenario)
                    Budget = to'.Budget; Variance = s.Variance && to'.Budget.IsSome; Journal = to'.Journal
                    Target = None; Message = ""; Refused = "", ""; Form = Form.start }
            checkedSheet (if back then { moved with Past = rest; Future = now :: s.Future } else { moved with Future = rest; Past = now :: s.Past })

    /// A move of the budget's life.  It is a milestone: no step back goes past it.  What is approved is the budget from then on.
    let private advance (e: Cycle.Event) (s: Sheet) : Sheet =
        if not (List.contains e.Move (Cycle.moves s.Approver s.Journal)) then s
        elif e.Move = Cycle.Submit && s.Problems.Length > 0 then { s with Message = "Clear the checks before it is sent for review." }
        else
            checkedSheet
                { s with
                    Journal = Journal.append [] e s.Journal
                    Budget = (if e.Move = Cycle.Approve then Some(Forecast.create s.Forecast.Model s.Forecast.Scenario) else s.Budget)
                    Past = []; Future = []; Target = None; Message = ""; Refused = "", ""; Form = Form.start }

    /// Actuals are what happened, not a part of the plan: they come in whether the budget is locked or not.
    let private known (actuals: Actual[]) (s: Sheet) : Sheet =
        match Cells.sound { s.Forecast.Model with Actuals = actuals } s.Forecast.Scenario with
        | Ok f -> taken s.Forecast.Model f s
        | Error why -> { s with Message = why }

    let private imported (text: string) (s: Sheet) : Sheet =
        match Actuals.ofCsv s.Forecast.Model text with
        | Ok incoming -> known (Actuals.merge s.Forecast.Model.Actuals incoming) s
        | Error why -> { s with Message = why.[0] + (if why.Length > 1 then " (and " + string (why.Length - 1) + " more)" else "") }

    let private typing (change: TextBuf -> TextBuf) (s: Sheet) : Sheet =
        { s with Target = s.Target |> Option.map (fun t -> { t with Buf = change t.Buf }); Message = "" }

    /// The keys that the table and the widgets leave: Escape closes what is open, Enter takes what is written, the rest write it.
    let private onKey (name: string) (shift: bool) (s: Sheet) : Sheet =
        match name, s.Target with
        | _ when s.Page = SetUp ->
            match Form.key (fields s) shift name s.Form with
            | Form.Stay form -> { s with Form = form }
            | Form.Commit(field, value, form) -> commit field value { s with Form = form }
            | Form.Ignored -> s
        | "Escape", _ when s.ScenarioOpen -> { s with ScenarioOpen = false }
        | "Escape", _ -> { s with Target = None; Message = "" }
        | "Enter", _ -> apply s
        | _, Some t ->
            match TextBuf.key shift name t.Buf with
            | Some buf -> typing (fun _ -> buf) s
            | None -> s
        | _ -> s

    let update (compact: bool) (m: State) (msg: Msg) : State =
        match msg with
        // saving a file is the host's (see `App.create`)
        | UiMsg _
        | Download
        | ImportActuals
        | Request _ -> m
        | Imported text -> m |> onSheet (imported text)
        | DropActuals -> m |> onSheet (known [||])
        | VarianceScrolled g -> m |> onSheet (fun s -> { s with VarianceGrid = g })
        | Resize size -> { m with Viewport = size }
        | PickTemplate id -> { m with Setup = { m.Setup with Template = id } }
        | NameText t -> { m with Setup = { m.Setup with Name = TextBuf.create (TextBuf.line t) } }
        | NameCaret(i, extend) -> { m with Setup = { m.Setup with Name = TextBuf.moveTo i extend m.Setup.Name } }
        | SetYear y -> { m with Setup = { m.Setup with Year = max 1990 (min 2100 y) } }
        | Create -> create compact m
        | Restart -> { m with Starting = true; Drawer = false }
        | Back -> { m with Starting = false }
        | Restore kept ->
            let restored = sheetOf compact kept.Model kept.Scenario
            let approved = kept.Budget |> Option.map (fun (model, scenario) -> Forecast.create model scenario)
            let sheet = { restored with Pinned = kept.Pinned; Period = kept.Period; Budget = approved; Journal = Cycle.journal kept.Journal; Approver = kept.Approver }
            { m with Sheet = Some sheet; Starting = false; Notice = "" }
        | Advance e -> m |> onSheet (advance e)
        | ToggleVariance -> m |> onSheet (fun s -> { s with Variance = not s.Variance && s.Budget.IsSome })
        | Notify text -> { m with Notice = text }
        | Show page -> { onSheet (fun s -> { s with Page = page; ScenarioOpen = false; Form = Form.start; Refused = "", "" }) m with Drawer = false }
        | Drawer isOpen -> { m with Drawer = isOpen }
        | ToggleRow i ->
            m |> onSheet (fun s ->
                let visible = rows s
                if i < visible.Length then unselected { s with Folded = toggle s.Forecast.Model.Rows.[visible.[i]].Code s.Folded } else s)
        | ToggleCol i ->
            m |> onSheet (fun s ->
                let visible = cols s
                if i < visible.Length then unselected { s with Open = toggle s.Forecast.Layout.Cols.[visible.[i]].Key s.Open } else s)
        | SetDepth d -> m |> onSheet (fun s -> unselected { s with Open = openAt s.Forecast.Layout d })
        | FoldAll fold ->
            m |> onSheet (fun s ->
                let all = s.Forecast.Model.Rows
                let groups = [ for i in 0 .. all.Length - 1 do if Row.hasChildren all i then all.[i].Code ]
                unselected { s with Folded = if fold then Set.ofList groups else Set.empty })
        | GridState g ->
            // a cell that is newly selected is opened; a scroll leaves what is open as it is
            m |> onSheet (fun s ->
                let next = { s with Grid = g }
                match g.Selected with
                | Some(r, c) when g.Selected <> s.Grid.Selected -> openCell r c next
                | _ -> next)
        | OpenCell(r, c) -> m |> onSheet (openCell r c)
        | EditText t -> m |> onSheet (typing (fun _ -> TextBuf.create (TextBuf.line t)))
        | EditCaret(i, extend) -> m |> onSheet (typing (TextBuf.moveTo i extend))
        | Apply -> m |> onSheet apply
        | Cancel -> m |> onSheet (fun s -> { s with Target = None; Message = "" })
        | Configure code -> m |> onSheet (fun s -> { s with Page = SetUp; Section = Config.ThisRow; Subject = Some code; Form = Form.start; Target = None; Refused = "", ""; SetupOffset = 0.0f })
        | SetSection section -> m |> onSheet (fun s -> { s with Section = section; Form = Form.start; Refused = "", ""; SetupOffset = 0.0f })
        | PickChart choice -> m |> onSheet (fun s -> { s with Chart = choice; Hidden = []; Pointer = None })
        | ToggleSeries name -> m |> onSheet (fun s -> { s with Hidden = (if List.contains name s.Hidden then List.filter ((<>) name) s.Hidden else name :: s.Hidden) })
        | ChartPointer at -> m |> onSheet (fun s -> { s with Pointer = at })
        | SetupScrolled offset -> m |> onSheet (fun s -> { s with SetupOffset = offset })
        | FormState form -> m |> onSheet (fun s -> { s with Form = form })
        | Commit(field, value) -> m |> onSheet (commit field value)
        | RowAction action -> m |> onSheet (rowAction action)
        | CopyScenario ->
            m |> onSheet (fun s -> scenarios (Config.copyScenario s.Forecast.Model s.Forecast.Scenario) s.Forecast.Model.Scenarios.Length s)
        | DeleteScenario -> m |> onSheet (fun s -> scenarios (Config.removeScenario s.Forecast.Model s.Forecast.Scenario) 0 s)
        | Undo -> m |> onSheet (step true)
        | Redo -> m |> onSheet (step false)
        | ToggleScenarios -> m |> onSheet (fun s -> { s with ScenarioOpen = not s.ScenarioOpen })
        | Scenario i ->
            m |> onSheet (fun s ->
                checkedSheet { s with Forecast = Forecast.useScenario s.Forecast i; ScenarioOpen = false; Target = None; Message = "" })
        | Key(name, shift) ->
            match m.Sheet with
            | Some _ when not m.Starting -> m |> onSheet (onKey name shift)
            | _ when name = "Enter" -> create compact m
            | _ ->
                match TextBuf.key shift name m.Setup.Name with
                | Some buf -> { m with Setup = { m.Setup with Name = buf } }
                | None -> m
        | Typed text ->
            match m.Sheet with
            | Some _ when not m.Starting -> m |> onSheet (fun s -> if s.Page = SetUp then { s with Form = Form.typed text s.Form } else typing (TextBuf.typed text) s)
            | _ -> { m with Setup = { m.Setup with Name = TextBuf.typed text m.Setup.Name } }
