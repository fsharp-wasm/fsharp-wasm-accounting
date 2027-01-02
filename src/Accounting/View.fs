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

    // not opened: a path command of the icons is called `Close`, as a message of the page is
    module Lucide = FSharp.Wasm.Icons.Lucide

    /// The countries under the cost centres, read once.
    let private world = lazy (World.inhabited ())

    /// The theme of a window: a phone is touched.
    let themeFor (window: Vec2) : Theme = if Shell.isCompact window then Theme.touch Theme.dark else Theme.dark

    /// An icon of a tool.
    let icon (g: FSharp.Wasm.Icons.Icon) : Color -> Scene = fun c -> FSharp.Graphics.Icons.IconScene.view Toolbar.iconSize c g

    let private buttonWidth (ui: Ui<Msg>) (text: string) : float32 = ui.Theme.PadX * 2.0f + Ui.textWidth ui ui.Theme.FontSize text

    /// A row of buttons from `x`, each as wide as its text; the one that is chosen is the filled one.
    let private buttons (ui: Ui<Msg>) (x: float32) (y: float32) (items: (string * string * bool * (unit -> unit)) list) : Scene =
        let th = ui.Theme
        let _, placed =
            items
            |> List.fold (fun (at, acc) (id, text, chosen, onClick) ->
                let b = Button.view ui id { Button.make text onClick with Variant = (if chosen then Button.Primary else Button.Secondary) }
                (at + buttonWidth ui text + th.Gap, shift at y b :: acc)) (x, [])
        Group(List.rev placed)

    /// What a row of `buttons` takes, the gaps between them included.
    let private buttonsWidth (ui: Ui<Msg>) (items: (string * string * bool * (unit -> unit)) list) : float32 =
        (items |> List.sumBy (fun (_, text, _, _) -> buttonWidth ui text + ui.Theme.Gap)) - ui.Theme.Gap

    let private caption (ui: Ui<Msg>) (x: float32) (y: float32) (text: string) : Scene =
        shift x (y + (ui.Theme.ControlHeight - ui.Theme.FontSize * 1.2f) * 0.5f) (Label.view ui Label.Muted text)

    /// What a finger has no key for, beside the bar: keep or throw away what is being written (Enter, Escape); else take a step back or do it again (Ctrl+Z, Ctrl+Y), once there is one.
    let private barTools (ui: Ui<Msg>) (m: Model) : string * Toolbar.Entry list =
        let key (k: string) () = ui.Send(Key k)
        let steps = m.G.Timeline
        if not (Ui.byFinger ui) then "", []
        elif m.Editing.IsSome || m.Correcting.IsSome then
            "edit", [ Toolbar.item "cancel" "Cancel" (icon Lucide.x) true (key "Escape"); Toolbar.item "keep" "Keep" (icon Lucide.check) true (key "Enter") ]
        elif steps.CanUndo || steps.CanRedo then
            "steps", [ Toolbar.item "undo" "Undo" (icon Lucide.undo2) steps.CanUndo (fun () -> ui.Send Undo); Toolbar.item "redo" "Redo" (icon Lucide.redo2) steps.CanRedo (fun () -> ui.Send Redo) ]
        else "", []

    /// The bar above the table: the plan cell that is selected (an account in a month) and its text, which is what is being typed while it is written; or, in a tab of journal lines, the
    /// booked amount that is selected (or being corrected).  A cell that is neither says how to get to one.
    let private formulaBar (ui: Ui<Msg>) (m: Model) (x: float32) (y: float32) (w: float32) : Scene =
        let th = ui.Theme
        let h = th.ControlHeight
        let toolsId, tools = barTools ui m
        let toolsW = if tools.IsEmpty then 0.0f else Toolbar.width ui tools + th.Gap
        let w = w - toolsW
        // while a finger writes, the text has the whole bar: the cell and its headers in the table say which one it is
        let nameW = if toolsId = "edit" && w < 400.0f then 0.0f else min 300.0f (w * 0.42f)
        let lineName (line: int) : string = Model.Lines.reference line + " · Actual"
        // a line that was corrected says what the ledger had
        let lineText (line: int) : string =
            Format.editable m.Facts.Values.[0].[line] + (if Planning.isCorrected m.G line then "   (corrected; the ledger said " + Format.amount m.G.Original.[line] + ")" else "")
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
        // how to get to a cell that can be written: in full, or in a few words where the bar is short.  A finger is told of taps, not of keys
        let finger = Ui.byFinger ui
        let lineTab = m.Details.Length > 0 && m.Tab <> "pivot" && m.Tab <> "history"
        let long, short =
            if Pivots.all.[m.Pivot].RowDim = Ledger.Centres || Pivots.all.[m.Pivot].ColDim = Ledger.Centres then "The plan is written on a table of accounts and months.", "Plan on accounts by months."
            elif m.Tab = "charts" then
                if finger then "Tap a part of a chart to see its journal lines.", "Tap a chart for its lines."
                else "Press a part of a chart to see its journal lines.", "Press a chart for its lines."
            elif lineTab then
                if finger then "Tap the Actual amount of a line to correct it.", "Tap an Actual amount."
                else "Select the Actual amount of a line: F2 or type to correct it, Delete to take the correction back, Ctrl+Z to undo.", "Pick an Actual amount to correct it."
            elif m.Measure <> 1 then
                if finger then "Tap Budget to plan a month.", "Tap Budget to plan."
                else "Choose the Budget measure, select a month of an account, then F2 or type to plan it.", "Choose Budget to plan a month."
            elif not finger then "Select a month of an account: F2 or type to plan it, Delete to empty it, Ctrl+Z to undo.", "Select a month to plan it."
            // a total was tapped: the months are further down
            elif m.Main.Selected.IsSome then "Open rows and columns with › down to a single month.", "Open › down to one month."
            elif m.Settings.TypeOn = TypeOn.SecondTap then "Tap a month of an account, then tap it again to write.", "Tap a month twice to plan."
            else "Tap a month of an account to plan it.", "Tap a month to plan it."
        let hint = if Ui.textWidth ui th.FontSize long <= w - 24.0f then long else short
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
                if nameW = 0.0f then value
                else
                    Group [ shift 12.0f ty (Clip(Rect.create 0.0f 0.0f (nameW - 12.0f) (th.FontSize * 1.4f), Text(Ui.ellipsis ui th.FontSize (nameW - 12.0f) name, Ui.textStyle ui th.FontSize th.TextMuted)))
                            rectangle { bounds (nameW + 4.0f) 6.0f 1.0f (h - 12.0f); fill th.Border }
                            value ]
        let edge = if editing then th.Focus else th.Control
        let bar =
            Semantic(Semantics.create "formula-bar" Role.StaticText (kind + name + ": " + text),
                     Group [ rectangle { bounds 0.0f 0.0f w h; radius th.Radius; fill th.Background; stroke edge (if editing then 2.0f else 1.0f) }
                             Clip(Rect.create 0.0f 0.0f w h, body) ])
        Group [ shift x y bar
                if not tools.IsEmpty then
                    shift (x + w + th.Gap) (y + (h - Toolbar.toolSize ui) * 0.5f) (Toolbar.view ui toolsId (if toolsId = "edit" then "What is written" else "Steps") tools) ]

    /// The cell that is being written, drawn over its cell in the table: the text, a caret and a selection, at the size of the cell.  It is the same line as in the bar above.
    let private cellEditor (ui: Ui<Msg>) (m: Model) (buf: TextBuf option) (name: string) : (float32 -> float32 -> Scene) option =
        buf |> Option.map (fun b w h ->
            TextField.viewEditing ui "cell-edit" name (fun t -> ui.Send(EditText t)) (fun i extend -> ui.Send(Caret(i, extend)))
                { Value = b.Text; Placeholder = ""; Width = w; Height = h; Caret = b.Caret; Anchor = b.Anchor; Active = true })

    /// The chart that is chosen, of the year that is chosen, in Actual or in Budget (a variance is no quantity to draw).
    let private figure (m: Model) : Figure =
        let measure = if m.Measure = 1 then 1 else 0
        let period = Report.period m.Facts.Dimensions.[Ledger.Periods].Tree m.Year
        let title (what: string) = what + " · " + Model.measureName measure + " · " + (Report.years m.Facts).[m.Year]
        match m.Chart with
        | Flow -> Flow.sankey (title "Money flow") (Report.flow m.G.Accounts.Peek measure period)
        | Accounts ->
            let cube = m.G.Accounts.Peek
            Tree.treemap (title "Accounts by size") cube.RowTree (Report.accounts cube measure period)
        | Places ->
            let costs = match m.Costs with Some(_, built) -> built | None -> Report.costs m.Facts
            let places =
                Report.places costs measure period
                |> Array.choose (fun (name, cost) ->
                    Ledger.centreLocations
                    |> Array.tryFind (fun (n, _) -> n = name)
                    |> Option.map (fun (_, (lon, lat)) -> { Name = name; At = { Lon = lon; Lat = lat }; Value = cost }))
            Atlas.create (title "Costs by place") (world.Force()) |> Atlas.places places |> Atlas.figure

    /// The charts, in the room of the table: which chart and which year, and the chart in what is left.  A press on a part opens its lines.
    let private charts (ui: Ui<Msg>) (m: Model) (w: float32) (h: float32) : Scene =
        let th = ui.Theme
        let choice (id: string) (name: string) (chosen: int) (choose: int -> unit) (texts: string[]) =
            Segmented.view ui id name [ for i in 0 .. texts.Length - 1 -> { Segmented.Text = texts.[i]; Chosen = (i = chosen); Choose = fun () -> choose i } ]
        let which, whichW =
            choice "chart" "Chart" (Report.charts |> Array.findIndex (fun (c, _) -> c = m.Chart)) (fun i -> ui.Send(ShowChart(fst Report.charts.[i]))) (Array.map snd Report.charts)
        let year, yearW = choice "year" "Year" m.Year (fun i -> ui.Send(ShowYear i)) (Report.years m.Facts)
        // side by side where there is room, one below the other on a narrow page
        let beside = whichW + th.Gap + yearW <= w
        // under a finger what is hit is higher than what is drawn: the rows keep that apart
        let row = max th.ControlHeight th.Target + th.Gap
        let top = if beside then row else 2.0f * row
        Group [ which
                (if beside then shift (whichW + th.Gap) 0.0f year else shift 0.0f row year)
                shift 0.0f top
                    (Chart.figureWith (ChartTheme.ofTheme th) [] [] m.ChartPointer (fun at -> ui.Send(ChartPointer at)) ignore (fun names -> ui.Send(ChartPick names))
                        (figure m) w (max 80.0f (h - top))) ]

    /// Whether a tap on the cell that is selected writes it instead of opening what is behind it: a finger, where the keyboard waits for the second tap.
    let private tapWrites (ui: Ui<Msg>) (m: Model) : bool = m.Settings.TypeOn = TypeOn.SecondTap && Ui.byFinger ui

    /// The selected cell is written, with its text selected: what is typed takes its place (the keyboard of a screen has no key that selects all), a tap in the text keeps it.
    let private write (ui: Ui<Msg>) =
        ui.Send(Key "F2")
        ui.Send(Key "Ctrl+A")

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
                      Row = Model.Table.detailRow m d; Col = Model.Table.detailCol m; Cell = Model.Table.detailCell m d
                      OnState = fun s -> ui.Send(GridState(d.Id, s))
                      OnToggleRow = ignore; OnToggleCol = ignore; OnOpen = fun _ _ -> if tapWrites ui m then write ui })
        | None ->
            let p = Pivots.all.[m.Pivot]
            Tabs.panel "tabs" "Pivot"
                (Grid.viewEdited ui "grid" ("Ledger, " + p.Title + ", " + Model.measureName m.Measure) None ignore (cellEditor ui m (m.Editing |> Option.map (fun e -> e.Buf)) "Plan cell")
                    { Frame = Model.mainFrame m; State = m.Main; Corner = p.Title
                      Row = Model.Table.rowLine m; Col = Model.Table.colLine m; Cell = Model.Table.cell m
                      OnState = fun s -> ui.Send(GridState("pivot", s))
                      OnToggleRow = fun i -> ui.Send(ToggleRow i)
                      OnToggleCol = fun i -> ui.Send(ToggleCol i)
                      OnOpen = fun r c -> if tapWrites ui m && (Model.Plan.selected m).IsSome then write ui else ui.Send(OpenCell(r, c)) })

    /// The line under the table.  What was measured of the table is left out where the whole line would not fit, and for a finger.
    let private status (ui: Ui<Msg>) (m: Model) (width: float32) : string =
        let p = Pivots.all.[m.Pivot]
        let parts =
            [ true, Format.count (int64 m.Facts.Count) + " journal lines"
              false, p.Title + " built in " + Format.millis m.CubeMs + " ms"
              false, Format.count (int64 m.Cube.RowTree.Leaves) + " × " + Format.count (int64 m.Cube.ColTree.Leaves) + " leaves"
              false, Format.count (int64 m.Rows.Length) + " × " + Format.count (int64 m.Cols.Length) + " shown"
              true, (if Planning.count m.G = 0 then "" else "plan: " + Format.count (int64 (Planning.count m.G)) + (if Planning.count m.G = 1 then " cell, " else " cells, ") + Format.count (int64 m.Steps) + (if m.Steps = 1 then " step" else " steps"))
              true, m.Notice
              true, (match m.LastRecalc with
                     | Some r ->
                         r.Cell + ": " + Format.count (int64 r.Changed) + (if r.Changed = 1 then " cell changed" else " cells changed")
                         // what the engine did for it is for someone at a desk who measures it
                         + (if Ui.byFinger ui then "" else " (ran " + Format.count (int64 r.Ran) + " of " + Format.count (int64 r.Reached) + " reached)")
                     | None -> "") ]
            |> List.filter (fun (_, text) -> text <> "")
        let line (of' : (bool * string) list) = of' |> List.map snd |> String.concat "  ·  "
        let all = line parts
        // the size of a caption
        let size = ui.Theme.FontSize - 2.0f
        // where it does not fit, what matters least goes first: the count of the lines, then the count of the plan
        let rec fitted (parts: (bool * string) list) =
            match parts with
            | _ :: (_ :: _ as rest) when Ui.textWidth ui size (line parts) > width -> fitted rest
            | _ -> Ui.ellipsis ui size width (line parts)
        // the times and the sizes of the engine are for a desk; a finger is told what happened to its plan
        if not (Ui.byFinger ui) && Ui.textWidth ui size all <= width then all else fitted (List.filter fst parts)

    /// The rows above the tabs: the pivot, the measure, the formula bar; and what is drawn over everything below them (an open list).  Where the buttons fit they are side by side under
    /// their captions, as on a desk.  A narrower page has one control a row and no captions: the pivot in a list that drops down, with open all and fold all as two icons beside it,
    /// and the measures in one frame.
    let private controls (ui: Ui<Msg>) (m: Model) (width: float32) : Scene * Scene =
        let th = ui.Theme
        let pad = Layout.pad
        let left = pad + 64.0f
        let pivots =
            Pivots.all |> Array.mapi (fun i p -> ("pivot" + string i, p.Title, (i = m.Pivot), (fun () -> ui.Send(SetPivot i)))) |> List.ofArray
        let measures =
            [ for i in 0 .. Model.measureCount - 1 -> ("measure" + string i, Model.measureName i, (i = m.Measure), (fun () -> ui.Send(SetMeasure i))) ]
        let folds = [ "fold-open", "Open all", Lucide.chevronsUpDown, true; "fold-close", "Fold all", Lucide.chevronsDownUp, false ]
        let foldButtons = folds |> List.map (fun (id, text, _, openAll) -> (id, text, false, (fun () -> ui.Send(Fold openAll))))
        let foldW = buttonsWidth ui foldButtons
        if left + buttonsWidth ui pivots <= width - pad && left + buttonsWidth ui measures + th.Gap + foldW <= width - pad then
            Group [ caption ui pad Layout.pivotsY "Pivot"
                    buttons ui left Layout.pivotsY pivots
                    caption ui pad Layout.measuresY "Measure"
                    buttons ui left Layout.measuresY measures
                    buttons ui (width - pad - foldW) Layout.measuresY foldButtons
                    caption ui pad Layout.formulaY "Plan"
                    formulaBar ui m left Layout.formulaY (width - 2.0f * pad - 64.0f) ],
            Empty
        else
            let tools = folds |> List.map (fun (id, text, g, openAll) -> Toolbar.item id text (icon g) true (fun () -> ui.Send(Fold openAll)))
            let toolsW = Toolbar.width ui tools
            let measured (name: int -> string) =
                Segmented.view ui "measure" "Measure" [ for i in 0 .. Model.measureCount - 1 -> { Segmented.Text = name i; Chosen = (i = m.Measure); Choose = fun () -> ui.Send(SetMeasure i) } ]
            let measure =
                let full, fullW = measured Model.measureName
                if fullW <= width - 2.0f * pad then full else fst (measured Model.measureShort)
            let list =
                Dropdown.viewNamed ui "pivot" "Pivot"
                    { Options = [ for p in Pivots.all -> p.Title ]; Selected = m.Pivot; Open = m.PivotMenu; Width = width - 2.0f * pad - toolsW - th.Gap
                      OnToggle = (fun () -> ui.Send TogglePivots); OnSelect = fun i -> ui.Send(SetPivot i) }
            Group [ shift (width - pad - toolsW) (Layout.pivotsY + (th.ControlHeight - Toolbar.toolSize ui) * 0.5f) (Toolbar.view ui "folds" "Rows and columns" tools)
                    shift pad Layout.measuresY measure
                    formulaBar ui m pad Layout.formulaY (width - 2.0f * pad) ],
            shift pad Layout.pivotsY list

    /// The ledger as a page of `size`, under the heading `title`: the page of the single-page grid, and of every book of the workbench.  It has no root of its own (the keys are the host's).
    let page (ui: Ui<Msg>) (title: string) (size: Vec2) (m: Model) : Scene =
        let th = ui.Theme
        let pad = Layout.pad
        // `size` is an operation of the builders below
        let width, height = size.X, size.Y
        let r = Layout.gridRect size
        let tab (id: string) (title: string) (closable: bool) : Tabs.Tab = { Id = id; Title = title; Closable = closable }
        let tabs = tab "pivot" "Pivot" false :: tab "history" "History" false :: tab "charts" "Charts" false :: (m.Details |> List.map (fun d -> tab d.Id d.Title true))
        let strip =
            Tabs.viewNamed ui "tabs" "Tables"
                { Tabs.make tabs m.Tab (fun id -> ui.Send(Select id)) with Width = r.W; OnClose = fun id -> ui.Send(Close id) }
        let above, over = controls ui m width
        Group [
            rectangle { bounds 0.0f 0.0f width height; fill th.Background }
            shift pad Layout.titleY (Label.view ui Label.Title (Ui.ellipsis ui (th.FontSize + 10.0f) (width - 2.0f * pad) title))
            above
            shift pad Layout.tabsY strip
            shift r.X r.Y (table ui m)
            shift pad (height - Layout.statusH - 4.0f) (Label.view ui Label.Caption (status ui m (width - 2.0f * pad)))
            over
        ]

    /// What the platform is asked for after a tap of a finger: its on-screen keyboard (1) while the focus is on a cell that is written, a plan cell or the booked amount of a line, and, where
    /// the first tap writes (`TypeOn`), on one that is selected; else none (0).  The keyboard of text and not the pad of numbers: the pad of some phones has no minus sign, and a cost is negative.
    let keyboard (focus: string option) (m: Model) : int =
        let writing () =
            m.Editing.IsSome || m.Correcting.IsSome
            || (m.Settings.TypeOn = TypeOn.FirstTap && ((Model.Plan.selected m).IsSome || (Model.Lines.selected m).IsSome))
        match focus with
        | Some("grid" | "cell-edit" | "formula-edit") when writing () -> 1
        | _ -> 0

    /// Open a journal from a file, and save the one that is open: at the right of the heading, with their words where there is room beside it, else as two icons.
    let private files (ui: Ui<Msg>) (title: string) (width: float32) : Scene =
        let th = ui.Theme
        let items = [ "ledger-open", "Open a ledger", Lucide.folderOpen, AskLedger; "ledger-save", "Save the ledger", Lucide.download, SaveLedger ]
        let worded = items |> List.map (fun (id, text, _, msg) -> (id, text, false, (fun () -> ui.Send msg)))
        let wordedW = buttonsWidth ui worded
        if Layout.pad * 3.0f + Ui.textWidth ui (th.FontSize + 10.0f) title + wordedW <= width then buttons ui (width - Layout.pad - wordedW) Layout.filesY worded
        else
            let tools = items |> List.map (fun (id, text, g, msg) -> Toolbar.item id text (icon g) true (fun () -> ui.Send msg))
            shift (width - Layout.pad - Toolbar.width ui tools) Layout.filesY (Toolbar.view ui "files" "The ledger as a file" tools)

    /// The single-page grid: the page under its own heading, the ledger's file actions, and the keys of the table.
    let view (ui: Ui<Msg>) (size: Vec2) (m: Model) : Scene =
        let title = "Accounting grid"
        Ui.rootText ui (fun k -> ui.Send(Key k)) (fun t -> ui.Send(Key t)) (Group [ page ui title size m; files ui title size.X ])
