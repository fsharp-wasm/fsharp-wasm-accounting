/// The pages of the forecast: the start (a kind of company, its name, its first year), and in the app shell the table, the key values and the checks.
module ForecastApp.View

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Graphics.Plot
open FSharp.Wasm.Forecast
open FSharp.Wasm.Data
open FSharp.Wasm.Icons

/// The platform's theme; on a phone everything is made for a finger.
let themeFor (window: Vec2) : Theme = if Shell.isCompact window then Theme.roomy Brand.light else Brand.light

let private icon (g: Icon) : Color -> Scene = fun c -> FSharp.Graphics.Icons.IconScene.view Toolbar.iconSize c g

let private text (ui: Ui<'m>) (size: float32) (color: Color) (s: string) : Scene = Text(s, Ui.textStyle ui size color)

let private ground (color: Color) (w: float32) (h: float32) : Scene = rectangle { bounds 0.0f 0.0f w h; fill color }

/// One choice of a few: buttons side by side, the chosen one filled.
let private segmented (ui: Ui<Msg>) (id: string) (choices: (string * 'a) list) (chosen: 'a -> bool) (pick: 'a -> unit) : Scene * float32 =
    Button.row ui
        [ for (label, v) in choices ->
            id + "/" + label,
            { Button.make label (fun () -> pick v) with Variant = (if chosen v then Button.Primary else Button.Secondary) } ]

// ---- the start --------------------------------------------------------------------------------------------------------------------------------------------------------------------

let private templates : (string * string * string)[] =
    [| "products", "Products and stock", "Units, price, cost, stock days"
       "service", "Service company", "People, hours, utilisation, rate" |]

let private card (ui: Ui<Msg>) (w: float32) (id: string) (title: string) (hint: string) (chosen: bool) : Scene =
    let th = ui.Theme
    let h = 68.0f
    let body =
        Group [ rectangle { bounds 0.0f 0.0f w h; radius th.Radius; fill (if chosen then th.SurfaceRaised else th.Surface)
                            stroke (if chosen then th.Accent else th.Border) (if chosen then 2.0f else 1.0f) }
                shift 16.0f 12.0f (text ui (th.FontSize + 2.0f) th.Text title)
                shift 16.0f 40.0f (text ui (th.FontSize - 1.0f) th.TextMuted (Ui.ellipsis ui (th.FontSize - 1.0f) (w - 32.0f) hint)) ]
    Ui.semantic ui id Role.Button title (fun s -> { s with Selected = chosen })
        (function SemanticAction.Activate -> ui.Send(PickTemplate id) | _ -> ())
        (Ui.interactive ui id (fun () -> ui.Send(PickTemplate id)) body)

let private start (ui: Ui<Msg>) (window: Vec2) (m: State) : Scene =
    let th = ui.Theme
    let w = min 440.0f (window.X - 32.0f)
    let x = (window.X - w) * 0.5f
    let s = m.Setup
    let cards =
        Group [ for i in 0 .. templates.Length - 1 do
                    let (id, title, hint) = templates.[i]
                    shift 0.0f (float32 i * 80.0f) (card ui w id title hint (s.Template = id)) ]
    let nameField =
        TextField.viewEditing ui "company" "Company name" (fun t -> ui.Send(NameText t)) (fun i extend -> ui.Send(NameCaret(i, extend)))
            { Value = s.Name.Text; Placeholder = "Company name"; Width = w; Height = 0.0f; Caret = s.Name.Caret; Anchor = s.Name.Anchor; Active = false }
    let less = Button.view ui "year-less" { Button.make "−" (fun () -> ui.Send(SetYear(s.Year - 1))) with Variant = Button.Secondary; Width = ValueSome 56.0f }
    let more = Button.view ui "year-more" { Button.make "+" (fun () -> ui.Send(SetYear(s.Year + 1))) with Variant = Button.Secondary; Width = ValueSome 56.0f }
    let create = Button.view ui "create" { Button.make "Create forecast" (fun () -> ui.Send Create) with Width = ValueSome w }
    let top = max 16.0f ((window.Y - 500.0f) * 0.4f)
    Group [ ground th.Background window.X window.Y
            shift x top (
                Group [ text ui 26.0f th.Text "New forecast"
                        shift 0.0f 38.0f (text ui th.FontSize th.TextMuted (Ui.ellipsis ui th.FontSize w "Three years: profit, balance sheet, cash."))
                        shift 0.0f 76.0f cards
                        shift 0.0f 248.0f (text ui th.FontSize th.TextMuted "Company name")
                        shift 0.0f 272.0f nameField
                        shift 0.0f 336.0f (text ui th.FontSize th.TextMuted "First year")
                        shift 0.0f 360.0f less
                        shift 80.0f (360.0f + (th.ControlHeight - th.FontSize * 1.2f) * 0.5f) (text ui (th.FontSize + 2.0f) th.Text (string s.Year))
                        shift 136.0f 360.0f more
                        shift 0.0f 428.0f create
                        match m.Sheet with
                        | Some sheet ->
                            shift 0.0f (438.0f + th.ControlHeight)
                                (Button.view ui "back" { Button.make ("Back to " + sheet.Forecast.Model.Name) (fun () -> ui.Send Back) with Variant = Button.Ghost; Width = ValueSome w })
                        | None -> Empty
                        if m.Notice <> "" then shift 0.0f -26.0f (text ui th.FontSize th.Danger (Ui.ellipsis ui th.FontSize w m.Notice)) ]) ]

// ---- the table ---------------------------------------------------------------------------------------------------------------------------------------------------------------------

let private rowLine (s: Sheet) (i: int) : Grid.Line =
    let rows = s.Forecast.Model.Rows
    let r = rows.[i]
    { Label = r.Label; Level = r.Level; Group = Row.hasChildren rows i; Open = not (Set.contains r.Code s.Folded) }

let private colLine (s: Sheet) (i: int) : Grid.Line =
    let c = s.Forecast.Layout.Cols.[i]
    let level =
        match c.Span with
        | Span.Quarter -> 1
        | Span.Month -> 2
        | _ -> 0
    { Label = c.Label; Level = level; Group = (c.Span = Span.Year || c.Span = Span.Quarter); Open = Set.contains c.Key s.Open }

/// A cell as the sheet looks at it: its number, or how far that is from the budget.
let private shownAt (s: Sheet) (r: int) (c: int) : string =
    match s.Variance, s.Budget with
    | true, Some budget ->
        match Cells.against budget s.Forecast r c with
        | Some x -> Cells.signed s.Forecast.Model.Rows.[r].Display x
        | None -> "–"
    | _ -> Forecast.show s.Forecast r c

let private cell (s: Sheet) (r: int) (c: int) : Grid.Cell =
    let shown = if s.Forecast.Model.Rows.[r].Kind = Kind.Header then "" else shownAt s r c
    { Text = shown; Muted = (shown = "–"); Left = false }

let private grid (ui: Ui<Msg>) (s: Sheet) (w: float32) (h: float32) : Scene =
    let rows = State.rows s
    let cols = State.cols s
    let compact = w < Shell.compactBelow
    let metrics : Grid.Metrics =
        if compact then { RowHeight = 44.0f; HeaderHeight = 44.0f; ColWidth = 96.0f; HeaderWidth = min 180.0f (w * 0.46f) }
        else { RowHeight = max 30.0f ui.Theme.Target; HeaderHeight = 36.0f; ColWidth = 112.0f; HeaderWidth = 300.0f }
    let frame : Grid.Frame = { Rows = rows.Length; Cols = cols.Length; Width = w; Height = h; Metrics = metrics }
    // what a driver holds is typed, so it is marked: the other numbers follow from it.  Against the budget, what differs is marked
    let mark (r: int) (c: int) =
        if s.Variance then
            let shown = (cell s rows.[r] cols.[c]).Text
            if shown <> "" && shown <> "–" then ValueSome(Color.withAlpha 0.10f ui.Theme.Accent) else ValueNone
        elif (Forecast.actual s.Forecast rows.[r] cols.[c]).IsSome then ValueSome(Color.withAlpha 0.18f ui.Theme.Success)
        elif s.Forecast.Model.Rows.[rows.[r]].Kind = Kind.Driver then ValueSome(Color.withAlpha 0.10f ui.Theme.Accent)
        else ValueNone
    Grid.viewMarked ui "grid" ("Forecast of " + s.Forecast.Model.Name) None ignore None mark
        { Frame = frame
          State = Grid.clamp frame s.Grid
          Corner = (if s.Variance then "vs budget" else "")
          Row = fun i -> rowLine s rows.[i]
          Col = fun i -> colLine s cols.[i]
          Cell = fun r c -> cell s rows.[r] cols.[c]
          OnState = fun g -> ui.Send(GridState g)
          OnToggleRow = fun i -> ui.Send(ToggleRow i)
          OnToggleCol = fun i -> ui.Send(ToggleCol i)
          OnOpen = fun r c -> ui.Send(OpenCell(r, c)) }

/// The year the key values stand for: the one chosen in the settings, else the one of the selected column, else the first.
let private yearOf (s: Sheet) : int =
    let cols = State.cols s
    match s.Period, s.Grid.Selected with
    | Some y, _ -> min y (s.Forecast.Layout.Years - 1)
    | None, Some(_, c) when c < cols.Length ->
        let col = s.Forecast.Layout.Cols.[cols.[c]]
        if col.First = 0 then 0 else (col.First - 1) / 12
    | _ -> 0

let private valueOf (s: Sheet) (code: string) (col: int) : string =
    match s.Forecast.Codes.TryGetValue(code.ToLowerInvariant()) with
    | true, r -> shownAt s r col
    | _ -> "–"

/// What a person wants to know first: a tile each, the name at the left and the number at the right, or under each other where there is room.
let private strip (ui: Ui<Msg>) (s: Sheet) (w: float32) : Scene * float32 =
    let th = ui.Theme
    let year = yearOf s
    let col = Layout.yearCol s.Forecast.Layout year
    let label = s.Forecast.Layout.Cols.[col].Label
    let rows = s.Forecast.Model.Rows
    let tiles =
        [| for code in s.Pinned do
             match s.Forecast.Codes.TryGetValue(code.ToLowerInvariant()) with
             | true, r -> yield rows.[r].Label + " " + label + (if s.Variance then " vs budget" else ""), rows.[r].Code
             | _ -> () |]
        |> Array.truncate 8
    let stacked = w >= Shell.compactBelow
    let across = if stacked then 4 else 2
    let gap = 6.0f
    let tw = (w - float32 (across - 1) * gap) / float32 across
    let h = if stacked then 58.0f else 44.0f
    let small = th.FontSize - 4.0f
    let large = th.FontSize + (if stacked then 4.0f else 0.0f)
    let tile (i: int) =
        let (title, code) = tiles.[i]
        let shown = valueOf s code col
        let inside =
            if stacked then
                [ shift 12.0f 8.0f (text ui small th.TextMuted (Ui.ellipsis ui small (tw - 24.0f) title))
                  shift 12.0f 28.0f (text ui large th.Text shown) ]
            else
                // on a phone: the name in two words' room above, the number below, close
                [ shift 10.0f 5.0f (text ui small th.TextMuted (Ui.ellipsis ui small (tw - 20.0f) title))
                  shift 10.0f 22.0f (text ui large th.Text shown) ]
        shift (float32 (i % across) * (tw + gap)) (float32 (i / across) * (h + gap))
            (Semantic(Semantics.create ("key/" + code) Role.StaticText (title + ": " + shown),
                      Group (rectangle { bounds 0.0f 0.0f tw h; radius th.Radius; fill th.Surface; stroke th.Border 1.0f } :: inside)))
    let lines = (tiles.Length + across - 1) / across
    Group [ for i in 0 .. tiles.Length - 1 -> tile i ], max 0.0f (float32 lines * h + float32 (lines - 1) * gap)

/// The opened cell: what it is, a field to write it in, and why it was not taken.  It stands where the key values stand, so that the table stays where it is.
let private editBar (ui: Ui<Msg>) (s: Sheet) (t: Target) (w: float32) : Scene * float32 =
    let th = ui.Theme
    match State.placeOf s t with
    | None -> Empty, 0.0f
    | Some(r, c) ->
        let small = th.FontSize - 2.0f
        let line (color: Color) (message: string) = text ui small color (Ui.ellipsis ui small w message)
        let close = Toolbar.item "cancel" "Close" (icon Lucide.x) true (fun () -> ui.Send Cancel)
        let setUp = Toolbar.item "configure" "Set up this row" (icon Lucide.settings) true (fun () -> ui.Send(Configure t.Code))
        let tools =
            match t.Writing with
            | Some _ -> [ Toolbar.item "apply" "Set" (icon Lucide.check) true (fun () -> ui.Send Apply); setUp; close ]
            | None -> [ setUp; close ]
        let toolsW = Toolbar.width ui tools
        let field =
            match t.Writing with
            | Some _ ->
                TextField.viewEditing ui "cell-value" (Cells.title s.Forecast r t.Writing) (fun v -> ui.Send(EditText v)) (fun i extend -> ui.Send(EditCaret(i, extend)))
                    { Value = t.Buf.Text; Placeholder = ""; Width = w - toolsW - th.Gap; Height = 0.0f; Caret = t.Buf.Caret; Anchor = t.Buf.Anchor; Active = false }
            | None -> Empty
        let bar (y: float32) = shift (w - toolsW) y (Toolbar.view ui "cell-tools" "The cell" tools)
        match t.Writing with
        // a sum has nothing to write: what it is, on one line
        | None ->
            let label = s.Forecast.Model.Rows.[r].Label
            let title =
                if (Forecast.actual s.Forecast r c).IsSome then label + ": actual"
                elif Cycle.locked s.Journal then label + ": locked"
                else Cells.title s.Forecast r None
            Group [ shift 0.0f ((Toolbar.toolSize ui - small * 1.2f) * 0.5f) (line th.TextMuted title); bar 0.0f ], Toolbar.toolSize ui
        | Some _ ->
            Group [ line th.TextMuted (Cells.title s.Forecast r t.Writing)
                    shift 0.0f 22.0f field
                    bar (22.0f + (th.ControlHeight - Toolbar.toolSize ui) * 0.5f)
                    if s.Message <> "" then shift 0.0f (26.0f + th.ControlHeight) (line th.Danger s.Message) ],
            22.0f + th.ControlHeight + (if s.Message <> "" then 24.0f else 0.0f)

let private depthOf (s: Sheet) : Depth option =
    let l = s.Forecast.Layout
    if s.Open.IsEmpty then Some Years
    elif s.Open.Count = l.Years && Seq.forall (fun (k: string) -> k.StartsWith "Y") s.Open then Some Quarters
    elif s.Open.Count = l.Years + l.Quarters then Some Months
    else None

let private table (ui: Ui<Msg>) (s: Sheet) (w: float32) (h: float32) : Scene =
    let th = ui.Theme
    let pad = if w < Shell.compactBelow then 8.0f else 16.0f
    let inner = w - 2.0f * pad
    let narrow = w < Shell.compactBelow
    let depth = depthOf s
    let depths, depthsW =
        segmented ui "depth" [ "Years", Years; "Quarters", Quarters; "Months", Months ] (fun d -> depth = Some d) (fun d -> ui.Send(SetDepth d))
    let compare =
        [ if s.Budget.IsSome then
              Toolbar.item "variance" "Show the difference to the budget" (icon Lucide.scale) true (fun () -> ui.Send ToggleVariance) ]
    let folds =
        [ Toolbar.item "undo" "Undo" (icon Lucide.undo2) (not s.Past.IsEmpty) (fun () -> ui.Send Undo)
          Toolbar.item "redo" "Redo" (icon Lucide.redo2) (not s.Future.IsEmpty) (fun () -> ui.Send Redo)
          Toolbar.item "open-all" "Open every section" (icon Lucide.chevronsUpDown) true (fun () -> ui.Send(FoldAll false))
          Toolbar.item "fold-all" "Fold every section" (icon Lucide.chevronsDownUp) true (fun () -> ui.Send(FoldAll true)) ]
    // on a phone the scenario keeps its width: the comparison stands beside the depths, which have room
    let folds = if narrow then folds else folds @ compare
    let foldsW = Toolbar.width ui folds
    let names = s.Forecast.Model.Scenarios |> Array.map (fun sc -> sc.Name) |> List.ofArray
    let scenarios =
        Dropdown.viewNamed ui "scenario" "Scenario"
            { Options = names; Selected = s.Forecast.Scenario; Open = s.ScenarioOpen; Width = min 220.0f (inner - foldsW - th.Gap)
              OnToggle = (fun () -> ui.Send ToggleScenarios); OnSelect = fun i -> ui.Send(Scenario i) }
    let line = th.ControlHeight + 8.0f
    // on a phone the depth has a line of its own
    let depthsY = if narrow then pad + line else pad
    let depthsX = if narrow then pad else pad + 220.0f + th.Gap
    let barsH = if narrow then 2.0f * line else line
    let keys, keysH =
        match s.Target with
        | Some t -> editBar ui s t inner
        | None -> strip ui s inner
    let gridY = pad + barsH + keysH + 8.0f
    Group [ ground th.Background w h
            shift pad gridY (grid ui s inner (max 0.0f (h - gridY - pad)))
            shift pad (pad + barsH) keys
            shift depthsX depthsY depths
            (if narrow && not compare.IsEmpty then
                 shift (w - pad - Toolbar.width ui compare) (depthsY + (th.ControlHeight - Toolbar.toolSize ui) * 0.5f) (Toolbar.view ui "compare" "Comparison" compare)
             else Empty)
            shift (w - pad - foldsW) (pad + (th.ControlHeight - Toolbar.toolSize ui) * 0.5f) (Toolbar.view ui "folds" "Steps and sections" folds)
            // the list of the scenarios lies over what is below it
            shift pad pad scenarios ]

// ---- key values and checks -------------------------------------------------------------------------------------------------------------------------------------------------------------

let private keyRows : (string * string)[] =
    [| "Revenue", "Revenue"; "Gross margin", "GrossMargin"; "EBITDA", "EBITDA"; "EBITDA margin", "EBITDAMargin"
       "Net income", "NetIncome"; "Net margin", "NetMargin"; "Cash, year end", "Cash"; "Loan, year end", "Loan" |]

/// The figure of the chosen chart, with the budget's line beside what it budgets where both cover the same time.
let private figure (ui: Ui<Msg>) (s: Sheet) : Spec =
    let f = s.Forecast
    let budget = s.Budget |> Option.filter (fun b -> b.Layout.Months = f.Layout.Months)
    match s.Chart with
    | ChartKind.Result ->
        let spec = Plots.Figures.performance (Plots.Numbers.performance f)
        match budget with
        | Some b -> spec |> Plot.line "Budgeted revenue" (Plots.Numbers.performance b).Revenue
        | None -> spec
    | ChartKind.Cash ->
        let books = [| yield f.Model.Scenarios.[f.Scenario].Name, f
                       match budget with
                       | Some b -> yield "Budget", b
                       | None -> () |]
        Plots.Figures.cash ui.Theme.Danger (Plots.Numbers.balances books)
    | ChartKind.Scenarios -> Plots.Figures.scenarios s.Compare
    | ChartKind.Bridge -> Plots.Figures.bridge (Plots.Numbers.bridge f (yearOf s))

/// A chart of the quarters, and under it the key values by year.
let private overview (ui: Ui<Msg>) (s: Sheet) (w: float32) (h: float32) : Scene =
    let th = ui.Theme
    let l = s.Forecast.Layout
    let compact = w < Shell.compactBelow
    let pad = if compact then 8.0f else 16.0f
    let inner = w - 2.0f * pad
    let header = if compact then min 160.0f (w * 0.44f) else 240.0f
    let metrics : Grid.Metrics =
        { RowHeight = 40.0f; HeaderHeight = 36.0f; ColWidth = max 84.0f (min 160.0f ((inner - header) / float32 l.Years)); HeaderWidth = header }
    let picks, _ = segmented ui "chart" [ "Result", ChartKind.Result; "Cash", ChartKind.Cash; "Scenarios", ChartKind.Scenarios; "Bridge", ChartKind.Bridge ] (fun c -> c = s.Chart) (fun c -> ui.Send(PickChart c))
    let chartY = pad + th.ControlHeight + 8.0f
    // the chart has the larger half of a phone, and a bit more on a desk
    let chartH = max 180.0f ((h - chartY) * (if compact then 0.52f else 0.6f))
    let gridY = chartY + chartH + 8.0f
    let frame : Grid.Frame = { Rows = keyRows.Length; Cols = l.Years; Width = inner; Height = max 0.0f (h - gridY - pad); Metrics = metrics }
    Group [ ground th.Background w h
            shift pad pad picks
            shift pad chartY
                (Chart.view ui s.Hidden s.Pointer (fun at -> ui.Send(ChartPointer at)) (fun name -> ui.Send(ToggleSeries name)) (figure ui s) inner chartH)
            shift pad gridY
                (Grid.view ui "key-values" "Key values by year"
                    { Frame = frame; State = Grid.start; Corner = (if s.Variance then "vs budget" else s.Forecast.Model.Scenarios.[s.Forecast.Scenario].Name)
                      Row = fun i -> { Label = fst keyRows.[i]; Level = 0; Group = false; Open = false }
                      Col = fun y -> { Label = l.Cols.[Layout.yearCol l y].Label; Level = 0; Group = false; Open = false }
                      Cell = fun r y -> { Text = valueOf s (snd keyRows.[r]) (Layout.yearCol l y); Muted = false; Left = false }
                      OnState = ignore; OnToggleRow = ignore; OnToggleCol = ignore; OnOpen = fun _ _ -> () }) ]

// ---- parts under each other -----------------------------------------------------------------------------------------------------------------------------------------------------------

/// Each part below the one before, as high as it is drawn.
let private stacked (ui: Ui<Msg>) (parts: Scene list) : Scene =
    let placed, _ =
        parts
        |> List.fold (fun (placed, y) part ->
            let at = shift 0.0f y part
            let _, size = Ui.normalize ui part
            at :: placed, y + size.Y + 10.0f) ([], 0.0f)
    Group(List.rev placed)

let private wideButton (ui: Ui<Msg>) (width: float32) (id: string) (label: string) (variant: Button.Variant) (msg: Msg) : Scene =
    Button.view ui id { Button.make label (fun () -> ui.Send msg) with Variant = variant; Width = ValueSome width }

/// The day of a moment, as it is written in books.
let private day (ms: float) : string =
    let y, m, d = Dates.civil (int (floor (ms / 86_400_000.0)))
    let two (n: int) = (if n < 10 then "0" else "") + string n
    string y + "-" + two m + "-" + two d

let private moved (move: Cycle.Move) : string =
    match move with
    | Cycle.Submit -> "Sent for review"
    | Cycle.Approve -> "Approved"
    | Cycle.Return -> "Returned to draft"

/// Where the budget stands, what may be done with it, whether it is fit to be approved, and what was done.
let private budget (ui: Ui<Msg>) (s: Sheet) (w: float32) (h: float32) : Scene =
    let th = ui.Theme
    let pad = 16.0f
    let inner = min 560.0f (w - 2.0f * pad)
    let line (color: Color) (message: string) = text ui th.FontSize color (Ui.ellipsis ui th.FontSize inner message)
    let stands =
        match Cycle.stage s.Journal with
        | Cycle.Draft -> "Draft. Send it for review when it is ready."
        | Cycle.InReview -> "In review: locked until it is decided."
        | Cycle.Approved -> "Approved: this is the budget, locked."
    let button (move: Cycle.Move) =
        let id, label, variant =
            match move with
            | Cycle.Submit -> "submit", "Send for review", Button.Primary
            | Cycle.Approve -> "approve", "Approve as the budget", Button.Primary
            | Cycle.Return -> "return", "Return to draft", Button.Secondary
        wideButton ui inner id label variant (Request move)
    let checks =
        [ match s.Shortfall with
          | Some short ->
              yield line th.Danger ("Cash runs out in " + short.First + ".")
              // what it takes: the money that is missing at the worst
              yield line th.Text (Forecast.format Display.Money short.Need + " of funding is needed; lowest in " + short.Lowest + ".")
          | None -> yield line th.Success "Cash stays above zero."
          if s.Problems.Length = 0 then yield line th.Success "The balance sheet balances."
          else
              yield line th.Danger (string s.Problems.Length + " cells to look at")
              for i in 0 .. min 5 s.Problems.Length - 1 do yield line th.Text s.Problems.[i].Text ]
    let events = FSharp.Wasm.Persist.Journal.toArray s.Journal
    let history =
        [ for i in events.Length - 1 .. -1 .. max 0 (events.Length - 5) do
              let e = events.[i]
              yield line th.TextMuted (day e.At + "  " + moved e.Move + " (" + e.Scenario + ")") ]
    Group [ ground th.Background w h
            shift pad pad
                (stacked ui
                    [ yield line th.Text stands
                      yield! List.map button (Cycle.moves s.Approver s.Journal)
                      if s.Message <> "" then yield line th.Danger s.Message
                      yield! checks
                      yield! history ]) ]

// ---- the months that are over ------------------------------------------------------------------------------------------------------------------------------------------------------------

/// Actuals come in as a file; every month that has one is set against the budget, or against the plan where none is approved.
let private actuals (ui: Ui<Msg>) (s: Sheet) (w: float32) (h: float32) : Scene =
    let th = ui.Theme
    let pad = 12.0f
    let inner = w - 2.0f * pad
    let width = min 560.0f inner
    let line (color: Color) (message: string) = text ui th.FontSize color (Ui.ellipsis ui th.FontSize inner message)
    let top =
        stacked ui
            [ yield line th.TextMuted "A CSV file: row, month (2027-03), value."
              yield wideButton ui width "import" "Import actuals (CSV)" Button.Primary ImportActuals
              if s.Message <> "" then yield line th.Danger s.Message
              if s.Variances.Length > 0 then
                  yield wideButton ui width "drop-actuals" "Remove all actuals" Button.Ghost DropActuals
              else yield line th.TextMuted "No month has an actual yet." ]
    let _, size = Ui.normalize ui top
    let tableY = pad + size.Y + 10.0f
    let rows = s.Variances
    let metrics : Grid.Metrics =
        { RowHeight = 40.0f; HeaderHeight = 36.0f; ColWidth = max 96.0f (min 140.0f ((inner - 170.0f) / 4.0f)); HeaderWidth = 170.0f }
    let frame : Grid.Frame = { Rows = rows.Length; Cols = 4; Width = inner; Height = max 0.0f (h - tableY - pad); Metrics = metrics }
    // what a phone shows first: what it was and how far off; the plan is a swipe away
    let heads = [| "Actual"; "Variance"; "%"; "Plan" |]
    let cellAt (r: int) (c: int) : Grid.Cell =
        let v = rows.[r]
        let display = s.Forecast.Model.Rows.[v.Row].Display
        let shown =
            match c with
            | 0 -> Forecast.format display v.Actual
            | 1 -> Cells.signed display (v.Actual - v.Plan)
            | 2 -> if abs v.Plan < 0.005 then "–" else Cells.signed Display.Percent ((v.Actual - v.Plan) / abs v.Plan)
            | _ -> Forecast.format display v.Plan
        { Text = shown; Muted = (shown = "–"); Left = false }
    Group [ ground th.Background w h
            shift pad pad top
            if rows.Length > 0 then
                shift pad tableY
                    (Grid.view ui "actuals" "Plan and actual"
                        { Frame = frame; State = Grid.clamp frame s.VarianceGrid; Corner = (if s.Budget.IsSome then "vs budget" else "vs plan")
                          Row = fun i -> { Label = s.Forecast.Model.Rows.[rows.[i].Row].Label + ", " + rows.[i].Month; Level = 0; Group = false; Open = false }
                          Col = fun c -> { Label = heads.[c]; Level = 0; Group = false; Open = false }
                          Cell = cellAt
                          OnState = fun g -> ui.Send(VarianceScrolled g)
                          OnToggleRow = ignore; OnToggleCol = ignore; OnOpen = fun _ _ -> () }) ]

// ---- set up ----------------------------------------------------------------------------------------------------------------------------------------------------------------------------

let private rowTools (ui: Ui<Msg>) : Toolbar.Entry list =
    let item (id: string) (name: string) (glyph: Icon) (action: Config.RowAction) = Toolbar.item id name (icon glyph) true (fun () -> ui.Send(RowAction action))
    [ item "row-up" "Move up" Lucide.arrowUp Config.MoveUp
      item "row-down" "Move down" Lucide.arrowDown Config.MoveDown
      item "row-out" "Move out" Lucide.indentDecrease Config.Outdent
      item "row-in" "Move in" Lucide.indentIncrease Config.Indent
      item "row-delete" "Delete this row" Lucide.trash2 Config.Delete ]

let private setUp (ui: Ui<Msg>) (s: Sheet) (w: float32) (h: float32) : Scene =
    let th = ui.Theme
    let pad = if w < Shell.compactBelow then 12.0f else 24.0f
    let inner = min 560.0f (w - 2.0f * pad)
    // the content of the page leaves room for the bar of its scroll view
    let width = inner - 12.0f
    let sections, _ =
        segmented ui "section" [ "Row", Config.ThisRow; "Company", Config.Company; "Scenarios", Config.Scenarios ] (fun v -> v = s.Section) (fun v -> ui.Send(SetSection v))
    let refusedAt, why = s.Refused
    let form (fields: Form.Field list) =
        Form.view ui "setup"
            { Fields = fields |> List.map (fun f -> if f.Id = refusedAt then { f with Error = why } else f)
              State = s.Form; Width = width
              OnState = fun state -> ui.Send(FormState state)
              OnCommit = fun field value -> ui.Send(Commit(field, value))
              OnPick = ignore }
    let button = wideButton ui width
    let line (color: Color) (message: string) = text ui th.FontSize color (Ui.ellipsis ui th.FontSize inner message)
    // above the fields: what a button of this section did not do
    let top = if refusedAt = "" && why <> "" then 26.0f else 0.0f
    let content : Scene =
        match s.Section, State.subject s with
        | Config.ThisRow, Some _ ->
            stacked ui [ form (State.fields s)
                         Toolbar.view ui "row-tools" "Place in the outline" (rowTools ui)
                         button "row-add" "Add a row below" Button.Secondary (RowAction Config.AddRow)
                         button "section-add" "Add a section" Button.Secondary (RowAction Config.AddSection) ]
        | Config.ThisRow, None ->
            stacked ui [ line th.TextMuted "Tap a cell in the table, then the gear."
                         button "section-add" "Add a section" Button.Secondary (RowAction Config.AddSection) ]
        | Config.Company, _ ->
            stacked ui [ form (State.fields s)
                         button "download" "Download as a spreadsheet (CSV)" Button.Secondary Download
                         button "restart" "Start a new forecast" Button.Ghost Restart ]
        | Config.Scenarios, _ ->
            stacked ui [ form (State.fields s)
                         button "scenario-copy" "Copy as a new scenario" Button.Secondary CopyScenario
                         if s.Forecast.Scenario > 0 then button "scenario-delete" "Delete this scenario" Button.Danger DeleteScenario ]
    let bodyY = pad + th.ControlHeight + 12.0f
    Group [ ground th.Background w h
            shift pad pad sections
            if top > 0.0f then shift pad bodyY (line th.Danger why)
            shift pad (bodyY + top)
                (ScrollView.viewNamed ui "setup-scroll" "Settings"
                    { Width = inner; Height = max 0.0f (h - bodyY - top - 4.0f); Offset = s.SetupOffset; OnScroll = fun o -> ui.Send(SetupScrolled o) }
                    content) ]

// ---- the whole -------------------------------------------------------------------------------------------------------------------------------------------------------------------------

let private pages : (string * string * Icon) list =
    [ "table", "Table", Lucide.layoutDashboard; "values", "Overview", Lucide.chartLine; "actuals", "Actuals", Lucide.arrowDown; "setup", "Set up", Lucide.settings; "checks", "Budget", Lucide.listChecks ]

let private navId (p: Page) : string =
    match p with
    | Table -> "table"
    | Overview -> "values"
    | PlanActual -> "actuals"
    | SetUp -> "setup"
    | Checks -> "checks"

let private shell (ui: Ui<Msg>) (window: Vec2) (m: State) (s: Sheet) : Scene =
    let th = ui.Theme
    let count = s.Problems.Length
    let attention = count + (if s.Shortfall.IsSome then 1 else 0)
    let items : Shell.NavItem list =
        [ for (id, title, glyph) in pages ->
            { Id = id; Title = title; Icon = icon glyph th.Text; Hint = ""
              Badge = (if id = "checks" && attention > 0 then Some { Count = attention; Tone = Shell.Alert } else None) } ]
    let chip : Shell.Chip =
        match s.Shortfall with
        | _ when count > 0 -> { Text = string count + " problems"; Tone = Shell.Alert }
        | Some short -> { Text = (if Shell.isCompact window then "Cash out " else "Cash runs out ") + short.First; Tone = Shell.Warn }
        | None -> { Text = (if Shell.isCompact window then "Balances" else "Balance sheet balances"); Tone = Shell.Good }
    let title =
        match Cycle.stage s.Journal with
        | Cycle.Draft -> "Forecast"
        | Cycle.InReview -> "In review"
        | Cycle.Approved -> "Approved"
    let select (id: string) =
        ui.Send(
            match id with
            | "values" -> Show Overview
            | "checks" -> Show Checks
            | "actuals" -> Show PlanActual
            | "setup" -> Show SetUp
            | _ -> Show Table)
    let frame =
        { Shell.make title items (navId s.Page) select with
            Subtitle = s.Forecast.Model.Name
            Header = [ chip ]
            TabBar = true
            Banner = (if m.Notice = "" then Empty else shift 16.0f 6.0f (text ui th.FontSize th.Danger (Ui.ellipsis ui th.FontSize (window.X - 32.0f) m.Notice)))
            BannerHeight = (if m.Notice = "" then 0.0f else 30.0f)
            DrawerOpen = m.Drawer
            OnDrawer = fun o -> ui.Send(Drawer o) }
    let area = Shell.content frame window
    let page =
        match s.Page with
        | Table -> table ui s area.W area.H
        | Overview -> overview ui s area.W area.H
        | SetUp -> setUp ui s area.W area.H
        | Checks -> budget ui s area.W area.H
        | PlanActual -> actuals ui s area.W area.H
    Shell.view ui "shell" frame window page

let view (ui: Ui<Msg>) (window: Vec2) (m: State) : Scene =
    let body =
        match m.Sheet with
        | Some s when not m.Starting -> shell ui window m s
        | _ -> start ui window m
    Ui.rootText ui (fun k -> ui.Send(Key(k, (ui.State.Shift)))) (fun t -> ui.Send(Typed t)) body

/// Whether what has the focus is typed into: a touch screen then shows its keyboard.
let keyboard (focus: string option) (m: State) : int =
    match m.Sheet, focus with
    | _, Some "company" -> 1
    | Some { Page = SetUp }, Some id when id.StartsWith "setup/" -> 1
    | Some { Target = Some { Writing = Some(Cells.From _) } }, Some "cell-value" -> 2
    | Some { Target = Some { Writing = Some _ } }, Some "cell-value" -> 1
    | _ -> 0
