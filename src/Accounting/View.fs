namespace Accounting

open FSharp.Math
open FSharp.Wasm.Frame
open FSharp.Wasm.Formula
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Graphics.Plot
open FSharp.Graphics.Figures

module View =

    /// The countries under the cost centres, read once.
    let private world = lazy (World.inhabited ())

    /// A row of buttons from `x`, each as wide as its text; the one that is chosen is the filled one.
    let private buttons (ui: Ui<Msg>) (x: float32) (y: float32) (items: (string * string * bool * (unit -> unit)) list) : Scene =
        let th = ui.Theme
        let _, placed =
            items
            |> List.fold (fun (at, acc) (id, text, chosen, onClick) ->
                let b = Button.view ui id { Button.make text onClick with Variant = (if chosen then Button.Primary else Button.Secondary) }
                (at + th.PadX * 2.0f + Ui.textWidth ui th.FontSize text + th.Gap, shift at y b :: acc)) (x, [])
        Group(List.rev placed)

    let private caption (ui: Ui<Msg>) (x: float32) (y: float32) (text: string) : Scene =
        shift x (y + (ui.Theme.ControlHeight - ui.Theme.FontSize * 1.2f) * 0.5f) (Label.view ui Label.Muted text)

    /// The bar above the table: the plan cell that is selected (an account in a month) and its text, which is what is being typed while it is written; or, in a tab of journal lines, the
    /// booked amount that is selected (or being corrected).  A cell that is neither says how to get to one.
    let private formulaBar (ui: Ui<Msg>) (m: Model) (x: float32) (y: float32) (w: float32) : Scene =
        let th = ui.Theme
        let h = th.ControlHeight
        let nameW = min 300.0f (w * 0.42f)
        let lineName (line: int) : string = Model.Lines.reference line + " · Actual"
        // a line that was corrected says what the ledger had
        let lineText (line: int) : string =
            Value.numberText m.Facts.Values.[0].[line] + (if Planning.isCorrected m.G line then "   (corrected; the ledger said " + Format.amount m.G.Original.[line] + ")" else "")
        // the line of text that is being written, when one is: the bar and the cell show the same one
        let buf = (match m.Editing, m.Correcting with Some e, _ -> Some e.Buf | None, Some c -> Some c.Buf | None, None -> None)
        let kind, name, text, editing =
            match m.Editing, m.Correcting with
            | Some e, _ -> "Plan cell ", Model.Plan.cellName m e.Account e.Period, e.Text, true
            | None, Some c -> "Ledger line ", lineName c.Line, c.Text, true
            | None, None ->
                match Model.Plan.selected m with
                | Some (a, p) -> "Plan cell ", Model.Plan.cellName m a p, Planning.source m.G a p, false
                | None ->
                    match Model.Lines.selected m with
                    | Some line -> "Ledger line ", lineName line, lineText line, false
                    | None -> "", "", "", false
        let ty = (h - th.FontSize * 1.2f) * 0.5f
        let hint =
            if Pivots.all.[m.Pivot].RowDim = Ledger.Centres || Pivots.all.[m.Pivot].ColDim = Ledger.Centres then "The plan is written on a table of accounts and months."
            elif m.Tab = "charts" then "Press a part of a chart to see its journal lines."
            elif m.Details.Length > 0 && m.Tab <> "pivot" && m.Tab <> "history" then "Select the Actual amount of a line: F2 or type to correct it, Delete to take the correction back, Ctrl+Z to undo."
            elif m.Measure <> 1 then "Choose the Budget measure, select a month of an account, then F2 or type to plan it."
            else "Select a month of an account: F2 or type to plan it, Delete to empty it, Ctrl+Z to undo."
        let body =
            if name = "" then shift 12.0f ty (Text(hint, Ui.textStyle ui th.FontSize th.TextMuted))
            else
                let shown = if text = "" then "the ledger's budget" else text
                let value =
                    match buf with
                    | Some b ->
                        // the text, with a caret that moves and a selection, in a field of its own inside the bar
                        shift (nameW + 8.0f) 3.0f
                            (TextField.viewEditing ui "formula-edit" (kind + name) (fun t -> ui.Send(EditText t)) (fun i extend -> ui.Send(Caret(i, extend)))
                                { Value = b.Text; Placeholder = ""; Width = w - nameW - 16.0f; Height = h - 6.0f; Caret = b.Caret; Anchor = b.Anchor; Active = true })
                    | None ->
                        shift (nameW + 14.0f) ty (Clip(Rect.create 0.0f 0.0f (w - nameW - 28.0f) (th.FontSize * 1.4f), Text(shown, Ui.textStyle ui th.FontSize (if text <> "" then th.Text else th.TextMuted))))
                Group [ shift 12.0f ty (Text(name, Ui.textStyle ui th.FontSize th.TextMuted))
                        rectangle { bounds (nameW + 4.0f) 6.0f 1.0f (h - 12.0f); fill th.Border }
                        value ]
        let edge = if editing then th.Focus else th.Control
        shift x y
            (Semantic(Semantics.create "formula-bar" Role.StaticText (kind + name + ": " + text),
                      Group [ rectangle { bounds 0.0f 0.0f w h; radius th.Radius; fill th.Background; stroke edge (if editing then 2.0f else 1.0f) }
                              Clip(Rect.create 0.0f 0.0f w h, body) ]))

    /// The cell that is being written, drawn over its cell in the table: the text, a caret and a selection, at the size of the cell.  It is the same line as in the bar above.
    let private cellEditor (ui: Ui<Msg>) (m: Model) (buf: TextBuf option) (name: string) : (float32 -> float32 -> Scene) option =
        buf |> Option.map (fun b w h ->
            TextField.viewEditing ui "cell-edit" name (fun t -> ui.Send(EditText t)) (fun i extend -> ui.Send(Caret(i, extend)))
                { Value = b.Text; Placeholder = ""; Width = w; Height = h; Caret = b.Caret; Anchor = b.Anchor; Active = true })

    /// The chart that is chosen, of the year that is chosen, in Actual or in Budget (a variance is no quantity to draw).
    let private figure (m: Model) : Figure =
        let measure = if m.Measure = 1 then 1 else 0
        let period = Report.period m.Facts.Dimensions.[Ledger.Periods].Tree m.Year
        let title (what: string) = what + " · " + Model.measureName measure + " · " + Report.years.[m.Year]
        match m.Chart with
        | Flow -> Flow.sankey (title "Money flow") (Report.flow m.G.Accounts.Peek measure period)
        | Accounts ->
            let cube = m.G.Accounts.Peek
            Tree.treemap (title "Accounts by size") cube.RowTree (Report.accounts cube measure period)
        | Places ->
            let costs = match m.Costs with Some(_, built) -> built | None -> Report.costs m.Facts
            let places =
                Report.places costs measure period
                |> Array.mapi (fun i (name, cost) ->
                    let lon, lat = Ledger.centreLocations.[i]
                    { Name = name; At = { Lon = lon; Lat = lat }; Value = cost })
            Atlas.create (title "Costs by place") (world.Force()) |> Atlas.places places |> Atlas.figure

    /// The charts, in the room of the table: which chart and which year, and the chart in what is left.  A press on a part opens its lines.
    let private charts (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        let th = ui.Theme
        let choice (id: string) (name: string) (chosen: int) (choose: int -> unit) (texts: string[]) =
            Segmented.view ui id name [ for i in 0 .. texts.Length - 1 -> { Segmented.Text = texts.[i]; Chosen = (i = chosen); Choose = fun () -> choose i } ]
        let which, whichW =
            choice "chart" "Chart" (Report.charts |> Array.findIndex (fun (c, _) -> c = m.Chart)) (fun i -> ui.Send(ShowChart(fst Report.charts.[i]))) (Array.map snd Report.charts)
        let year, yearW = choice "year" "Year" m.Year (fun i -> ui.Send(ShowYear i)) Report.years
        // side by side where there is room, one below the other on a narrow page
        let beside = whichW + th.Gap + yearW <= w
        let row = th.ControlHeight + th.Gap
        let top = if beside then row else 2.0f * row
        Group [ which
                (if beside then shift (whichW + th.Gap) 0.0f year else shift 0.0f row year)
                shift 0.0f top
                    (Chart.figureWith (ChartTheme.ofTheme th) [] [] m.ChartPointer (fun at -> ui.Send(ChartPointer at)) ignore (fun names -> ui.Send(ChartPick names))
                        (figure m) w (max 80.0f (h - top))) ]

    /// The table that is on show, in the tab that is chosen.
    let private table (ui: Ui<Msg>) (m: Model) : Scene =
        if m.Tab = "charts" then
            let r = Layout.gridRect m.Viewport
            Tabs.panel "tabs" "Charts" (charts ui m r.W r.H)
        elif m.Tab = "history" then
            // the tape is read once for the whole table, not once for each cell
            let tape = Planning.tape m.G
            Tabs.panel "tabs" "History"
                (Grid.view ui "grid" "History of the plan: what each step did"
                    { Frame = Model.historyFrame m; State = m.HistoryGrid; Corner = "Step"
                      Row = Model.Table.historyRow tape; Col = Model.Table.historyCol; Cell = Model.Table.historyCell tape
                      OnState = fun s -> ui.Send(GridState("history", s))
                      OnToggleRow = ignore; OnToggleCol = ignore; OnOpen = fun _ _ -> () })
        else
        match m.Details |> List.tryFind (fun d -> d.Id = m.Tab) with
        | Some d ->
            Tabs.panel "tabs" d.Title
                (Grid.viewEdited ui "grid" ("Journal lines: " + d.Title) None ignore (cellEditor ui m (m.Correcting |> Option.map (fun c -> c.Buf)) "Ledger line")
                    { Frame = Model.detailFrame m d; State = d.Grid; Corner = "Date"
                      Row = Model.Table.detailRow m d; Col = Model.Table.detailCol; Cell = Model.Table.detailCell m d
                      OnState = fun s -> ui.Send(GridState(d.Id, s))
                      OnToggleRow = ignore; OnToggleCol = ignore; OnOpen = fun _ _ -> () })
        | None ->
            let p = Pivots.all.[m.Pivot]
            Tabs.panel "tabs" "Pivot"
                (Grid.viewEdited ui "grid" ("Ledger, " + p.Title + ", " + Model.measureName m.Measure) None ignore (cellEditor ui m (m.Editing |> Option.map (fun e -> e.Buf)) "Plan cell")
                    { Frame = Model.mainFrame m; State = m.Main; Corner = p.Title
                      Row = Model.Table.rowLine m; Col = Model.Table.colLine m; Cell = Model.Table.cell m
                      OnState = fun s -> ui.Send(GridState("pivot", s))
                      OnToggleRow = fun i -> ui.Send(ToggleRow i)
                      OnToggleCol = fun i -> ui.Send(ToggleCol i)
                      OnOpen = fun r c -> ui.Send(OpenCell(r, c)) })

    let private status (m: Model) : string =
        let p = Pivots.all.[m.Pivot]
        Format.count (int64 m.Facts.Count) + " journal lines  ·  " + p.Title + " built in " + Format.millis m.CubeMs + " ms  ·  "
        + Format.count (int64 m.Cube.RowTree.Leaves) + " × " + Format.count (int64 m.Cube.ColTree.Leaves) + " leaves  ·  "
        + Format.count (int64 m.Rows.Length) + " × " + Format.count (int64 m.Cols.Length) + " shown"
        + (if Planning.count m.G = 0 then "" else "  ·  plan: " + Format.count (int64 (Planning.count m.G)) + (if Planning.count m.G = 1 then " cell, " else " cells, ") + Format.count (int64 m.Steps) + (if m.Steps = 1 then " step" else " steps"))
        + (if m.Notice = "" then "" else "  ·  " + m.Notice)
        + (match m.LastRecalc with
           | Some r ->
               "  ·  " + r.Cell + ": " + Format.count (int64 r.Changed) + (if r.Changed = 1 then " cell changed" else " cells changed")
               + " (ran " + Format.count (int64 r.Ran) + " of " + Format.count (int64 r.Reached) + " reached)"
           | None -> "")

    /// The ledger as a page of `size`, under the heading `title`: the page of the single-page grid, and of every book of the workbench.  It has no root of its own (the keys are the host's).
    let page (ui: Ui<Msg>) (title: string) (size: Vec2) (m: Model) : Scene =
        let th = ui.Theme
        let pad = Layout.pad
        // `size` is an operation of the builders below
        let width, height = size.X, size.Y
        let r = Layout.gridRect size
        let pivots =
            Pivots.all |> Array.mapi (fun i p -> ("pivot" + string i, p.Title, (i = m.Pivot), (fun () -> ui.Send(SetPivot i)))) |> List.ofArray
        let measures =
            [ for i in 0 .. Model.measureCount - 1 -> ("measure" + string i, Model.measureName i, (i = m.Measure), (fun () -> ui.Send(SetMeasure i))) ]
        let foldW = th.PadX * 2.0f + Ui.textWidth ui th.FontSize "Fold all" + th.PadX * 2.0f + Ui.textWidth ui th.FontSize "Open all" + th.Gap
        let tab (id: string) (title: string) (closable: bool) : Tabs.Tab = { Id = id; Title = title; Closable = closable }
        let tabs = tab "pivot" "Pivot" false :: tab "history" "History" false :: tab "charts" "Charts" false :: (m.Details |> List.map (fun d -> tab d.Id d.Title true))
        let strip =
            Tabs.viewNamed ui "tabs" "Tables"
                { Tabs.make tabs m.Tab (fun id -> ui.Send(Select id)) with Width = r.W; OnClose = fun id -> ui.Send(Close id) }
        Group [
            rectangle { bounds 0.0f 0.0f width height; fill th.Background }
            shift pad Layout.titleY (Label.view ui Label.Title title)
            caption ui pad Layout.pivotsY "Pivot"
            buttons ui (pad + 64.0f) Layout.pivotsY pivots
            caption ui pad Layout.measuresY "Measure"
            buttons ui (pad + 64.0f) Layout.measuresY measures
            buttons ui (width - pad - foldW) Layout.measuresY
                [ ("fold-open", "Open all", false, (fun () -> ui.Send(Fold true))); ("fold-close", "Fold all", false, (fun () -> ui.Send(Fold false))) ]
            caption ui pad Layout.formulaY "Plan"
            formulaBar ui m (pad + 64.0f) Layout.formulaY (width - 2.0f * pad - 64.0f)
            shift pad Layout.tabsY strip
            shift r.X r.Y (table ui m)
            shift pad (height - Layout.statusH - 4.0f) (Label.view ui Label.Caption (status m))
        ]

    /// The single-page grid: the page under its own heading, and the keys of the table.
    let view (ui: Ui<Msg>) (size: Vec2) (m: Model) : Scene =
        Ui.rootText ui (fun k -> ui.Send(Key k)) (fun t -> ui.Send(Key t)) (page ui "Accounting grid" size m)
