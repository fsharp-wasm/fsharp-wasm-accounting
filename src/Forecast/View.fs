/// The pages of the forecast: the start (a kind of company, its name, its first year), and in the app shell the table, the key values and the checks.
module ForecastApp.View

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Primitives
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Forecast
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
                        shift 0.0f 428.0f create ]) ]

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

let private cell (s: Sheet) (r: int) (c: int) : Grid.Cell =
    let shown = if s.Forecast.Model.Rows.[r].Kind = Kind.Header then "" else Forecast.show s.Forecast r c
    { Text = shown; Muted = (shown = "–"); Left = false }

let private grid (ui: Ui<Msg>) (s: Sheet) (w: float32) (h: float32) : Scene =
    let rows = State.rows s
    let cols = State.cols s
    let compact = w < Shell.compactBelow
    let metrics : Grid.Metrics =
        if compact then { RowHeight = 44.0f; HeaderHeight = 44.0f; ColWidth = 96.0f; HeaderWidth = min 180.0f (w * 0.46f) }
        else { RowHeight = max 30.0f ui.Theme.Target; HeaderHeight = 36.0f; ColWidth = 112.0f; HeaderWidth = 300.0f }
    let frame : Grid.Frame = { Rows = rows.Length; Cols = cols.Length; Width = w; Height = h; Metrics = metrics }
    // what a driver holds is typed, so it is marked: the other numbers follow from it
    let mark (r: int) (_: int) =
        if s.Forecast.Model.Rows.[rows.[r]].Kind = Kind.Driver then ValueSome(Color.withAlpha 0.10f ui.Theme.Accent) else ValueNone
    Grid.viewMarked ui "grid" ("Forecast of " + s.Forecast.Model.Name) None ignore None mark
        { Frame = frame
          State = Grid.clamp frame s.Grid
          Corner = ""
          Row = fun i -> rowLine s rows.[i]
          Col = fun i -> colLine s cols.[i]
          Cell = fun r c -> cell s rows.[r] cols.[c]
          OnState = fun g -> ui.Send(GridState g)
          OnToggleRow = fun i -> ui.Send(ToggleRow i)
          OnToggleCol = fun i -> ui.Send(ToggleCol i)
          OnOpen = fun r c -> ui.Send(OpenCell(r, c)) }

/// The year the selected column is in, else the first.
let private yearOf (s: Sheet) : int =
    let cols = State.cols s
    match s.Grid.Selected with
    | Some(_, c) when c < cols.Length ->
        let col = s.Forecast.Layout.Cols.[cols.[c]]
        if col.First = 0 then 0 else (col.First - 1) / 12
    | _ -> 0

let private valueOf (s: Sheet) (code: string) (col: int) : string =
    match s.Forecast.Codes.TryGetValue(code.ToLowerInvariant()) with
    | true, r -> Forecast.show s.Forecast r col
    | _ -> "–"

/// What a person wants to know first: a tile each, the name at the left and the number at the right, or under each other where there is room.
let private strip (ui: Ui<Msg>) (s: Sheet) (w: float32) : Scene * float32 =
    let th = ui.Theme
    let year = yearOf s
    let col = Layout.yearCol s.Forecast.Layout year
    let label = s.Forecast.Layout.Cols.[col].Label
    let tiles = [| "Revenue " + label, "Revenue"; "EBITDA margin", "EBITDAMargin"; "Net income", "NetIncome"; "Cash at year end", "Cash" |]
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
    Group [ for i in 0 .. tiles.Length - 1 -> tile i ], float32 lines * h + float32 (lines - 1) * gap

/// The opened cell: what it is, a field to write it in, and why it was not taken.  It stands where the key values stand, so that the table stays where it is.
let private editBar (ui: Ui<Msg>) (s: Sheet) (t: Target) (w: float32) : Scene * float32 =
    let th = ui.Theme
    match State.placeOf s t with
    | None -> Empty, 0.0f
    | Some(r, _) ->
        let small = th.FontSize - 2.0f
        let line (color: Color) (message: string) = text ui small color (Ui.ellipsis ui small w message)
        let close = Toolbar.item "cancel" "Close" (icon Lucide.x) true (fun () -> ui.Send Cancel)
        let tools =
            match t.Writing with
            | Some _ -> [ Toolbar.item "apply" "Set" (icon Lucide.check) true (fun () -> ui.Send Apply); close ]
            | None -> [ close ]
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
        | None -> Group [ shift 0.0f ((Toolbar.toolSize ui - small * 1.2f) * 0.5f) (line th.TextMuted (Cells.title s.Forecast r None)); bar 0.0f ], Toolbar.toolSize ui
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
    let folds =
        [ Toolbar.item "undo" "Undo" (icon Lucide.undo2) (not s.Past.IsEmpty) (fun () -> ui.Send Undo)
          Toolbar.item "redo" "Redo" (icon Lucide.redo2) (not s.Future.IsEmpty) (fun () -> ui.Send Redo)
          Toolbar.item "open-all" "Open every section" (icon Lucide.chevronsUpDown) true (fun () -> ui.Send(FoldAll false))
          Toolbar.item "fold-all" "Fold every section" (icon Lucide.chevronsDownUp) true (fun () -> ui.Send(FoldAll true)) ]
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
            shift (w - pad - foldsW) (pad + (th.ControlHeight - Toolbar.toolSize ui) * 0.5f) (Toolbar.view ui "folds" "Steps and sections" folds)
            // the list of the scenarios lies over what is below it
            shift pad pad scenarios ]

// ---- key values and checks -------------------------------------------------------------------------------------------------------------------------------------------------------------

let private keyRows : (string * string)[] =
    [| "Revenue", "Revenue"; "Gross margin", "GrossMargin"; "EBITDA", "EBITDA"; "EBITDA margin", "EBITDAMargin"
       "Net income", "NetIncome"; "Net margin", "NetMargin"; "Cash, year end", "Cash"; "Loan, year end", "Loan" |]

let private values (ui: Ui<Msg>) (s: Sheet) (w: float32) (h: float32) : Scene =
    let l = s.Forecast.Layout
    let compact = w < Shell.compactBelow
    let pad = if compact then 8.0f else 16.0f
    let header = if compact then min 160.0f (w * 0.42f) else 240.0f
    let metrics : Grid.Metrics =
        { RowHeight = 44.0f; HeaderHeight = 40.0f; ColWidth = max 84.0f (min 160.0f ((w - 2.0f * pad - header) / float32 l.Years)); HeaderWidth = header }
    let frame : Grid.Frame = { Rows = keyRows.Length; Cols = l.Years; Width = w - 2.0f * pad; Height = h - 2.0f * pad; Metrics = metrics }
    Group [ ground ui.Theme.Background w h
            shift pad pad
                (Grid.view ui "key-values" "Key values by year"
                    { Frame = frame; State = Grid.start; Corner = s.Forecast.Model.Scenarios.[s.Forecast.Scenario].Name
                      Row = fun i -> { Label = fst keyRows.[i]; Level = 0; Group = false; Open = false }
                      Col = fun y -> { Label = l.Cols.[Layout.yearCol l y].Label; Level = 0; Group = false; Open = false }
                      Cell = fun r y -> { Text = valueOf s (snd keyRows.[r]) (Layout.yearCol l y); Muted = false; Left = false }
                      OnState = ignore; OnToggleRow = ignore; OnToggleCol = ignore; OnOpen = fun _ _ -> () }) ]

let private checks (ui: Ui<Msg>) (s: Sheet) (w: float32) (h: float32) : Scene =
    let th = ui.Theme
    let pad = 16.0f
    let inner = w - 2.0f * pad
    let line (y: float32) (color: Color) (message: string) = shift pad y (text ui th.FontSize color (Ui.ellipsis ui th.FontSize inner message))
    let shown = min s.Problems.Length (max 0 (int ((h - 120.0f) / 28.0f)))
    let cash, cashColor =
        match s.Shortfall with
        | Some month -> "Cash runs out in " + month + ".", th.Danger
        | None -> "Cash stays above zero.", th.Success
    Group [ ground th.Background w h
            line pad cashColor cash
            if s.Problems.Length = 0 then
                line (pad + 28.0f) th.Success "The balance sheet balances in every column."
                line (pad + 56.0f) th.TextMuted "No cell has an error."
            else
                line (pad + 28.0f) th.Danger (string s.Problems.Length + " cells to look at")
                for i in 0 .. shown - 1 do
                    line (pad + 64.0f + float32 i * 28.0f) th.Text s.Problems.[i].Text ]

// ---- the whole -------------------------------------------------------------------------------------------------------------------------------------------------------------------------

let private pages : (string * string * Icon) list =
    [ "table", "Table", Lucide.layoutDashboard; "values", "Key values", Lucide.chartLine; "checks", "Checks", Lucide.listChecks; "new", "New", Lucide.plus ]

let private navId (p: Page) : string =
    match p with
    | Table -> "table"
    | Values -> "values"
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
        | Some month -> { Text = (if Shell.isCompact window then "Cash out " else "Cash runs out ") + month; Tone = Shell.Warn }
        | None -> { Text = (if Shell.isCompact window then "Balances" else "Balance sheet balances"); Tone = Shell.Good }
    let select (id: string) =
        ui.Send(
            match id with
            | "values" -> Show Values
            | "checks" -> Show Checks
            | "new" -> Restart
            | _ -> Show Table)
    let frame =
        { Shell.make "Forecast" items (navId s.Page) select with
            Subtitle = s.Forecast.Model.Name
            Header = [ chip ]
            TabBar = true
            DrawerOpen = m.Drawer
            OnDrawer = fun o -> ui.Send(Drawer o) }
    let area = Shell.content frame window
    let page =
        match s.Page with
        | Table -> table ui s area.W area.H
        | Values -> values ui s area.W area.H
        | Checks -> checks ui s area.W area.H
    Shell.view ui "shell" frame window page

let view (ui: Ui<Msg>) (window: Vec2) (m: State) : Scene =
    let body =
        match m.Sheet with
        | Some s -> shell ui window m s
        | None -> start ui window m
    Ui.rootText ui (fun k -> ui.Send(Key(k, (ui.State.Shift)))) (fun t -> ui.Send(Typed t)) body

/// Whether what has the focus is typed into: a touch screen then shows its keyboard.
let keyboard (focus: string option) (m: State) : int =
    match m.Sheet, focus with
    | None, Some "company" -> 1
    | Some { Target = Some { Writing = Some(Cells.From _) } }, Some "cell-value" -> 2
    | Some { Target = Some { Writing = Some _ } }, Some "cell-value" -> 1
    | _ -> 0
