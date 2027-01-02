module Accounting.Tests.Tests

open FSharp.Math
open FSharp.Wasm.Frame
open FSharp.Wasm.Formula
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Gui
open FSharp.Wasm.Edit
open Wasmecto
open Accounting

let private clock () = 0.0
let private noFiles : App.Files = { Save = (fun _ _ -> ()); Open = (fun _ _ -> ()) }
let private lines = 20000
let private init () = fst (Model.init lines clock)
let private send (msgs: Msg list) (m: Model) = msgs |> List.fold (fun m msg -> fst (Model.update clock m msg)) m

let private labelsOf (m: Model) : string list = [ for i in 0 .. m.Rows.Length - 1 -> (Model.Table.rowLine m i).Label ]
let private rowOf (m: Model) (label: string) : int = Seq.findIndex (fun l -> l = label) (labelsOf m)

let ledger =
    testList "Ledger" [
        testCase "the same seed makes the same lines, another seed does not" <| fun () ->
            let a = Ledger.facts 500 7u
            let b = Ledger.facts 500 7u
            let c = Ledger.facts 500 8u
            Expect.equal a.Values.[0] b.Values.[0] "the same amounts"
            Expect.equal a.Dimensions.[0].Leaf b.Dimensions.[0].Leaf "the same accounts"
            Expect.notEqual a.Values.[0] c.Values.[0] "another seed, other amounts"
        testCase "the chart has 65 accounts in 13 groups of 4 classes, the periods 24 months, the centres 7" <| fun () ->
            let f = Ledger.facts 10 1u
            Expect.equal f.Dimensions.[Ledger.Accounts].Tree.Leaves 65 "accounts"
            Expect.equal (f.Dimensions.[Ledger.Accounts].Tree.Nodes |> Array.filter (fun n -> n.Level = 0)).Length 4 "classes"
            Expect.equal (f.Dimensions.[Ledger.Accounts].Tree.Nodes |> Array.filter (fun n -> n.Level = 1)).Length 13 "groups"
            Expect.equal f.Dimensions.[Ledger.Periods].Tree.Leaves 24 "months"
            Expect.equal f.Dimensions.[Ledger.Centres].Tree.Leaves 7 "centres"
        testCase "revenue counts for the result and costs against it; a line is in whole cents" <| fun () ->
            let f = Ledger.facts 3000 3u
            let accounts = f.Dimensions.[Ledger.Accounts]
            let mutable wrongSign = 0
            let mutable wrongCents = 0
            for i in 0 .. f.Count - 1 do
                let revenue = accounts.Tree.Nodes.[accounts.Tree.LeafNodes.[accounts.Leaf.[i]]].Parent |> fun g -> accounts.Tree.Nodes.[accounts.Tree.Nodes.[g].Parent].Label = "Revenue"
                if (revenue && f.Values.[0].[i] <= 0.0) || (not revenue && f.Values.[0].[i] >= 0.0) then wrongSign <- wrongSign + 1
                let cents = f.Values.[0].[i] * 100.0
                if abs (cents - floor (cents + 0.5)) > 1e-6 then wrongCents <- wrongCents + 1
            Expect.equal wrongSign 0 "the sign by class"
            Expect.equal wrongCents 0 "whole cents"
        testCase "dates are real: a year of the ledger, a month from 1 to 12, a day from 1 to 28" <| fun () ->
            let f = Ledger.facts 2000 5u
            for i in 0 .. f.Count - 1 do
                let d = Ledger.dateOf f 7uy i
                let year = int (d.Substring(0, 4))
                let month = int (d.Substring(5, 2))
                let day = int (d.Substring(8, 2))
                Expect.isTrue (year = 2025 || year = 2026) ("year of " + d)
                Expect.isTrue (month >= 1 && month <= 12 && day >= 1 && day <= 28) ("month and day of " + d)
    ]

let model =
    testList "Model" [
        testCase "it starts with the total, the classes and the groups, and with the years and the quarters" <| fun () ->
            let m = init ()
            Expect.equal m.Rows.Length 18 "1 total + 4 classes + 13 groups"
            Expect.equal m.Cols.Length 11 "1 total + 2 years + 8 quarters"
            Expect.equal (Model.Table.rowLine m 0) { Label = "Total"; Level = 0; Group = true; Open = true } "the total, open"
            Expect.equal (Model.Table.rowLine m 1).Label "Revenue" "the first class"
            Expect.isTrue (Model.Table.rowLine m 1).Group "a class is a group"
        testCase "a total is the sum of what it is made of, in every cell" <| fun () ->
            let m = init () |> send [ Fold true ]
            let col = 0
            let value r = Cube.value m.Cube 0 m.Rows.[r] m.Cols.[col]
            // the groups of Revenue add up to Revenue
            let revenue = rowOf m "Revenue"
            let groups = [ for i in 0 .. m.Rows.Length - 1 do if m.Cube.RowTree.Nodes.[m.Rows.[i]].Parent = m.Rows.[revenue] then yield value i ]
            Expect.equal groups.Length 3 "three groups"
            Expect.approxEqual (List.sum groups) (value revenue) 1e-6 "the sum of the groups is the class"
            // the classes add up to the total
            let classes = [ for i in 0 .. m.Rows.Length - 1 do if m.Cube.RowTree.Nodes.[m.Rows.[i]].Level = 0 then yield value i ]
            Expect.approxEqual (List.sum classes) (value 0) 1e-6 "the classes are the total"
        testCase "opening a group shows what it is made of, and folding it takes it away" <| fun () ->
            let m0 = init ()
            let revenue = rowOf m0 "Revenue"
            let sales = rowOf m0 "Product sales"
            let m1 = m0 |> send [ ToggleRow sales ]
            Expect.equal m1.Rows.Length (m0.Rows.Length + 5) "five accounts appear"
            Expect.equal (Model.Table.rowLine m1 (sales + 1)).Label "4000 Domestic" "right after the group"
            Expect.equal (Model.Table.rowLine m1 (sales + 1)).Level 3 "set in by its depth"
            let m2 = m1 |> send [ ToggleRow sales ]
            Expect.equal m2.Rows m0.Rows "folded again: as it was"
            Expect.isTrue (revenue < sales) "the class comes before its groups"
        testCase "the total folds everything to one line, and a column folds to its total" <| fun () ->
            let m = init () |> send [ ToggleRow 0 ]
            Expect.equal m.Rows [| 0 |] "one line"
            Expect.equal (Model.Table.rowLine m 0).Open false "folded"
            let c = init () |> send [ ToggleCol 0 ]
            Expect.equal c.Cols [| 0 |] "one column: the total"
        testCase "Open all and Fold all" <| fun () ->
            let all = init () |> send [ Fold true ]
            Expect.equal all.Rows.Length (1 + 4 + 13 + 65) "every node of the chart"
            Expect.equal all.Cols.Length (1 + 2 + 8 + 24) "every node of the periods"
            let none = all |> send [ Fold false ]
            Expect.equal none.Rows.Length 5 "the total and the classes"
            Expect.equal none.Cols.Length 3 "the total and the years"
        testCase "the measures: Budget and Actual differ, Variance is their difference, Variance % is relative to the budget" <| fun () ->
            let m = init ()
            let at i = Cube.value m.Cube i 0 0
            Expect.notEqual (at 0) (at 1) "actual and budget"
            Expect.approxEqual (at 2) (at 0 - at 1) 1e-6 "variance"
            Expect.approxEqual (at 3) ((at 0 - at 1) * 100.0 / at 1) 1e-9 "variance as a percentage of the budget"
            let cell i = (Model.Table.cell (m |> send [ SetMeasure i ]) 0 0).Text
            Expect.equal (cell 0) (Format.amount (at 0)) "the text is the formatted value"
        testCase "turning the table builds it from other dimensions and takes the tabs away" <| fun () ->
            let m0 = init () |> send [ OpenCell(1, 1) ]
            Expect.equal m0.Details.Length 1 "a tab"
            let m = m0 |> send [ SetPivot 1 ]
            Expect.equal m.Pivot 1 "cost centres by periods"
            Expect.equal m.Tab "pivot" "back on the table"
            Expect.equal m.Details.Length 0 "the tabs belonged to the other pivot"
            Expect.equal (Model.Table.rowLine m 1).Label "EMEA" "regions now"
            Expect.approxEqual (Cube.value m.Cube 0 0 0) (Cube.value m0.Cube 0 0 0) 1e-6 "the grand total is the same whichever way the table is turned"
            let back = m |> send [ SetPivot 0 ]
            Expect.equal back.Rows m0.Rows "and back again"
            Expect.equal (m |> send [ SetPivot 1 ]).Details.Length 0 "choosing the pivot that is chosen changes nothing"
        testCase "a cell opens the lines behind it in a tab; the same cell opens the same tab; closing returns to the table" <| fun () ->
            let m0 = init ()
            let row = rowOf m0 "Revenue"
            let m1 = m0 |> send [ OpenCell(row, 1) ]
            Expect.equal m1.Details.Length 1 "one tab"
            Expect.equal m1.Tab m1.Details.Head.Id "and it is the one on show"
            let d = m1.Details.Head
            Expect.equal d.Entries.Length (Facts.entries m0.Facts 0 m0.Rows.[row] 2 m0.Cols.[1]).Length "the lines of that group in that column"
            Expect.isTrue (d.Entries.Length > 0) "there are some"
            Expect.approxEqual (d.Entries |> Array.sumBy (fun i -> m0.Facts.Values.[0].[i])) (Cube.value m0.Cube 0 m0.Rows.[row] m0.Cols.[1]) 1e-6 "they add up to the cell"
            let m2 = m1 |> send [ Select "pivot"; OpenCell(row, 1) ]
            Expect.equal m2.Details.Length 1 "no second tab for the same cell"
            Expect.equal m2.Tab d.Id "the tab is selected again"
            let m3 = m2 |> send [ Close d.Id ]
            Expect.equal m3.Details.Length 0 "closed"
            Expect.equal m3.Tab "pivot" "the table is on show"
        testCase "the cells of a tab are the journal lines: date, account, cost centre, reference and the two amounts" <| fun () ->
            let m = init () |> send [ OpenCell(1, 1) ]
            let d = m.Details.Head
            Expect.equal m.Settings.LineColumns.Length 5 "five columns"
            let first = d.Entries.[0]
            Expect.equal (Model.Table.detailRow m d 0).Label (Ledger.dateOf m.Facts m.Days.[first] first) "the date is the row's"
            Expect.equal (Model.Table.detailCell m d 0 3).Text (Format.amount m.Facts.Values.[0].[first]) "actual"
            Expect.equal (Model.Table.detailCell m d 0 4).Text (Format.amount m.Facts.Values.[1].[first]) "budget"
            Expect.isTrue (Model.Table.detailCell m d 0 0).Left "text is set at the left"
            Expect.isFalse (Model.Table.detailCell m d 0 3).Left "numbers at the right"
            Expect.stringStarts (Model.Table.detailCell m d 0 2).Text "INV-" "a reference"
        testCase "at most six tabs are kept: the oldest goes" <| fun () ->
            let m = init () |> send [ for c in 1 .. 8 -> OpenCell(1, c) ]
            Expect.equal m.Details.Length 6 "six"
            Expect.isFalse (m.Details |> List.exists (fun d -> d.Id.EndsWith(":" + string m.Cols.[1]))) "the first one is gone"
        testCase "the keys move the selection, open and fold, and act on the table that is on show" <| fun () ->
            let m0 = init ()
            let m1 = m0 |> send [ Key "Down" ]
            Expect.equal m1.Main.Selected (Some(0, 0)) "the first key selects the first cell"
            let m2 = m1 |> send [ Key "Down"; Key "Right"; Key "Right" ]
            Expect.equal m2.Main.Selected (Some(1, 2)) "moved"
            let m3 = m2 |> send [ Key "Space" ]
            Expect.notEqual m3.Rows.Length m2.Rows.Length "Space on a class that is open folds it, closed opens it: the number of rows changes"
            let m4 = m3 |> send [ Key "Enter" ]
            Expect.equal m4.Details.Length 1 "Enter opens the cell"
            let before = m4.Main
            let m5 = m4 |> send [ Key "Down" ]
            Expect.equal m5.Main before "with a tab on show the keys move that table, not the pivot"
            Expect.notEqual m5.Details.Head.Grid.Selected None "the tab's selection moved"
            Expect.equal (m5 |> send [ Key "nonsense" ]) m5 "a key that means nothing changes nothing"
        testCase "a smaller window holds the table inside it" <| fun () ->
            let m = init () |> send [ Fold true ]
            let scrolled = m |> send [ GridState("pivot", { Grid.start with OffsetY = 1.0e6f }) ]
            let frame = Model.mainFrame scrolled
            Expect.isTrue (scrolled.Main.OffsetY > 0.0f) "the offset was taken"
            let small = scrolled |> send [ Resize(Vec2.create 600.0f 500.0f) ]
            Expect.isTrue (small.Main.OffsetY <= float32 frame.Rows * Grid.metrics.RowHeight) "inside the table"
            Expect.equal small.Viewport (Vec2.create 600.0f 500.0f) "the size is kept"
    ]

// ── the plan: the Budget measure of the accounts × periods table, written by hand and by formula ──

/// The grid with every leaf shown, on the Budget measure: the one where cells can be written.
let private planModel () = init () |> send [ Fold true; SetMeasure 1 ]

/// The place in the table of the leaf `leaf` of a tree among the lines (or columns) that are shown.
let private placeOf (tree: Hierarchy) (shown: int[]) (leaf: int) : int =
    shown |> Array.findIndex (fun n -> tree.Nodes.[n].Children.Length = 0 && tree.Nodes.[n].Lo = leaf)

/// Select the cell of an account and a month (accounts × periods).
let private select (account: int) (period: int) (m: Model) : Model =
    m |> send [ GridState("pivot", { m.Main with Selected = Some(placeOf m.Cube.RowTree m.Rows account, placeOf m.Cube.ColTree m.Cols period); Anchor = None }) ]

/// The first line of the table at or after `from` that starts a run of `n` lines that are cells of the plan in the column of the first month: the table has its totals between the accounts.
let private runOfCells (m: Model) (from: int) (n: int) : int =
    let c = placeOf m.Cube.ColTree m.Cols 0
    [ from .. m.Rows.Length - n ] |> List.find (fun r -> [ 0 .. n - 1 ] |> List.forall (fun i -> (Model.Plan.leafAt m (r + i) c).IsSome))

/// Write `text` into a cell of the plan the way a person does: select it, type, Enter.
let private put (account: int) (period: int) (text: string) (m: Model) : Model =
    m |> select account period |> send [ BeginEdit(Some text); CommitEdit ]

let private budget (m: Model) (account: int) (period: int) = Cube.leaf m.Cube 1 account period
let private total (m: Model) (measure: int) = Cube.value m.Cube measure 0 0

let plan =
    testList "Plan" [
        testCase "a number typed into a budget cell is the budget of that account and month, and every total above it moves by the difference" <| fun () ->
            let m0 = planModel ()
            let m = m0 |> put 0 0 "900"
            Expect.approxEqual (budget m 0 0) 900.0 1e-9 "the cell"
            Expect.approxEqual (total m 1) (total m0 1 - budget m0 0 0 + 900.0) 1e-6 "the grand total of the budget moved by exactly that"
            Expect.approxEqual (total m 0) (total m0 0) 1e-9 "what was booked is not touched"
            Expect.approxEqual (total m 2) (total m 0 - total m 1) 1e-6 "the variance follows the budget"
            Expect.equal (m.LastRecalc |> Option.map (fun r -> r.Changed)) (Some 1) "one cell changed"
            Expect.equal m.Editing None "the editing is over"
            let r = placeOf m.Cube.RowTree m.Rows 0
            let c = placeOf m.Cube.ColTree m.Cols 0
            Expect.stringStarts (Model.Table.cell m r c).Text "• " "a number that was typed is marked"
            Expect.isTrue (Model.Plan.leafAt m r c |> Option.isSome) "it is a cell of the plan"
        testCase "a written leaf moves every total that contains it by the difference and no other number of the table; undo brings every number back" <| fun () ->
            let m0 = planModel ()
            let account, period = 7, 5
            let numbers (m: Model) = [| for r in m.Rows do for c in m.Cols -> Cube.value m.Cube 1 r c |]
            let contains (tree: Hierarchy) (node: int) (leaf: int) = tree.Nodes.[node].Lo <= leaf && leaf < tree.Nodes.[node].Hi
            let holds = [| for r in m0.Rows do for c in m0.Cols -> contains m0.Cube.RowTree r account && contains m0.Cube.ColTree c period |]
            let m = m0 |> put account period "123456"
            let difference = 123456.0 - budget m0 account period
            Array.iteri2 (fun i before after -> Expect.approxEqual after (if holds.[i] then before + difference else before) 1e-6 ("number " + string i)) (numbers m0) (numbers m)
            Expect.isTrue ((holds |> Array.filter id).Length >= 16) "the cell, its group, its class and the total, by the month, the quarter, the year and the total"
            Array.iteri2 (fun i before after -> Expect.approxEqual after before 1e-6 ("number " + string i + " after undo")) (numbers m0) (numbers (m |> send [ Undo ]))
        testCase "keys write a cell: a character starts it, Backspace takes one back, Enter keeps it, Escape throws it away" <| fun () ->
            let m0 = planModel () |> select 3 5
            let typing = m0 |> send [ Key "1"; Key "2"; Key "3"; Key "Backspace" ]
            Expect.equal (typing.Editing |> Option.map (fun e -> e.Text)) (Some "12") "what was typed"
            Expect.equal (budget typing 3 5) (budget m0 3 5) "nothing is written before Enter"
            let kept = typing |> send [ Key "Enter" ]
            Expect.approxEqual (budget kept 3 5) 12.0 1e-9 "Enter keeps it"
            let thrown = kept |> send [ Key "9"; Key "9"; Key "Escape" ]
            Expect.equal thrown.Editing None "Escape ends it"
            Expect.approxEqual (budget thrown 3 5) 12.0 1e-9 "and the cell is as it was"
            Expect.equal thrown.Steps 1 "a thrown away text is no step to undo"
        testCase "a cell that is written has a caret and a selection: the arrows move it, Shift extends, a character goes in at it and replaces what is selected" <| fun () ->
            let m0 = planModel () |> select 3 5
            let typed = m0 |> send [ Key "1"; Key "2"; Key "3"; Key "4" ]
            Expect.equal (typed.Editing |> Option.map (fun e -> e.Buf)) (Some (TextBuf.create "1234")) "typed: the caret is at the end"
            let mid = typed |> send [ Key "Left"; Key "Left"; Key "9" ]
            Expect.equal (mid.Editing |> Option.map (fun e -> e.Text, e.Buf.Caret)) (Some ("12934", 3)) "a character goes in at the caret"
            let home = mid |> send [ Key "Home"; Key "Delete" ]
            Expect.equal (home.Editing |> Option.map (fun e -> e.Text)) (Some "2934") "Home and Delete take the first character"
            let selected = { home with Shift = true } |> send [ Key "Right"; Key "Right" ]
            Expect.equal (selected.Editing |> Option.map (fun e -> TextBuf.selected e.Buf)) (Some "29") "Shift and the arrows select"
            let replaced = { selected with Shift = false } |> send [ Key "7" ]
            Expect.equal (replaced.Editing |> Option.map (fun e -> e.Text)) (Some "734") "a character replaces the selection"
            Expect.equal (replaced.Editing |> Option.map (fun e -> e.Buf.Caret)) (Some 1) "and the caret is after it"
            let word = replaced |> send [ Key "End"; Key "Ctrl+Backspace" ]
            Expect.equal (word.Editing |> Option.map (fun e -> e.Text)) (Some "") "Ctrl+Backspace takes the word"
            Expect.equal (budget (typed |> send [ Key "Escape" ]) 3 5) (budget m0 3 5) "and nothing is written until Enter"
        testCase "a press in the text puts the caret there, a drag extends the selection; the platform's own text replaces it" <| fun () ->
            let m = planModel () |> select 3 5 |> send [ BeginEdit(Some "=Actual*2") ]
            let at2 = m |> send [ Caret(2, false) ]
            Expect.equal (at2.Editing |> Option.map (fun e -> e.Buf.Caret, e.Buf.Anchor)) (Some (2, 2)) "a press"
            let dragged = at2 |> send [ Caret(6, true) ]
            Expect.equal (dragged.Editing |> Option.map (fun e -> TextBuf.selected e.Buf)) (Some "ctua") "a drag"
            Expect.equal ((m |> send [ EditText "5" ]).Editing |> Option.map (fun e -> e.Text)) (Some "5") "the platform's text"
        testCase "a range: Shift and the arrows stretch it; a copy is a block of tabs and lines; a paste writes the block as one step; Delete empties the range; undo takes each back in one" <| fun () ->
            let at (account: int) (period: int) (m: Model) = (placeOf m.Cube.RowTree m.Rows account, placeOf m.Cube.ColTree m.Cols period)
            let m0 = planModel () |> put 0 0 "100" |> put 0 1 "200" |> put 1 0 "300" |> put 1 1 "=Actual*2"
            let from = m0 |> select 0 0
            let ranged = { from with Shift = true } |> send [ Key "Down"; Key "Right" ]
            Expect.equal (Grid.selectedCount ranged.Main) 4 "two rows by two columns"
            Expect.equal (Model.Plan.inRange ranged |> List.length) 4 "all four are cells of the plan"
            let text = (Model.clipboardText ranged).Value
            let rows = (FSharp.Wasm.Data.Csv.parseWith '\t' text |> Result.defaultValue [||])
            Expect.equal (rows.[0].[0], rows.[0].[1], rows.[1].[0], rows.[1].[1]) ("100", "200", "300", "=Actual*2") "what the cells were written as, a formula as the formula, separated by tabs and lines"
            // paste the block two lines lower: another account's two months
            // the table has its totals between the accounts: the block lands on the lines that follow in the table, not on the next account numbers
            let r4 = runOfCells ranged (fst (at 1 0 ranged) + 1) 2
            let c0 = snd (at 0 0 ranged)
            let target = { ranged with Main = { ranged.Main with Selected = Some(r4, c0); Anchor = None } }
            let topLeft = Model.Plan.leafAt target r4 c0 |> Option.get
            let below = Model.Plan.leafAt target (r4 + 1) c0
            let beside = Model.Plan.leafAt target r4 (c0 + 1)
            let diagonal = Model.Plan.leafAt target (r4 + 1) (c0 + 1)
            Expect.isTrue (below.IsSome && beside.IsSome && diagonal.IsSome) "the block has room: four cells of the plan"
            // the graph is one store that the models of a run share: count before the step
            let stepsBefore = (Planning.tape target.G).Length
            let pasted = target |> send [ Pasted text ]
            Expect.equal (Planning.tape pasted.G).Length (stepsBefore + 1) "four cells, one step on the tape"
            Expect.approxEqual (budget pasted (fst topLeft) (snd topLeft)) 100.0 1e-9 "top left"
            Expect.approxEqual (budget pasted (fst below.Value) (snd below.Value)) 300.0 1e-9 "below it"
            Expect.equal (Planning.source pasted.G (fst diagonal.Value) (snd diagonal.Value)) "=Actual*2" "a formula is pasted as written, so it reads the cell it is in"
            Expect.equal (Grid.selectedCount pasted.Main) 4 "the pasted block is the selection"
            let undone = pasted |> send [ Key "Undo" ]
            Expect.equal (Planning.source undone.G (fst topLeft) (snd topLeft), Planning.source undone.G (fst diagonal.Value) (snd diagonal.Value)) ("", "") "one undo takes the whole block back"
            // one value over a range fills it
            let filled = ranged |> send [ Pasted "7" ]
            Expect.equal ([ 0, 0; 0, 1; 1, 0; 1, 1 ] |> List.map (fun (a, p) -> budget filled a p)) [ 7.0; 7.0; 7.0; 7.0 ] "the value in every cell of the range"
            // Delete empties the range, in one step
            let stepsBeforeDelete = (Planning.tape ranged.G).Length
            let emptied = ranged |> send [ Key "Delete" ]
            Expect.equal ([ 0, 0; 0, 1; 1, 0; 1, 1 ] |> List.map (fun (a, p) -> Planning.source emptied.G a p)) [ ""; ""; ""; "" ] "all four are empty"
            Expect.equal (Planning.tape emptied.G).Length (stepsBeforeDelete + 1) "one step"
            Expect.equal (emptied.LastRecalc |> Option.map (fun r -> r.Cell)) (Some "4 cells cleared") "and the status line says how many"
        testCase "fill down and fill right: the first row (column) of the selection goes into the rest, one step; a lone cell takes what is above it" <| fun () ->
            let at (account: int) (period: int) (m: Model) = (placeOf m.Cube.RowTree m.Rows account, placeOf m.Cube.ColTree m.Cols period)
            let leaf (m: Model) (r: int) (c: int) = Model.Plan.leafAt m r c |> Option.get
            let base' = planModel ()
            let r2 = runOfCells base' 0 4
            let c0 = placeOf base'.Cube.ColTree base'.Cols 0
            let a2 = fst (leaf base' r2 c0)
            let m0 = base' |> put a2 0 "50" |> put a2 1 "=Actual+1" |> select a2 0
            let range = { m0 with Shift = true } |> send [ Key "Down"; Key "Down"; Key "Right" ]
            let a3, a4 = fst (leaf m0 (r2 + 1) c0), fst (leaf m0 (r2 + 2) c0)
            let stepsBefore = (Planning.tape range.G).Length
            let down = range |> send [ Key "Ctrl+D" ]
            Expect.equal (Planning.source down.G a3 0, Planning.source down.G a4 0) ("50", "50") "the number goes down the first column"
            Expect.equal (Planning.source down.G a3 1, Planning.source down.G a4 1) ("=Actual+1", "=Actual+1") "and the formula down the second"
            Expect.equal (Planning.tape down.G).Length (stepsBefore + 1) "one step for all four"
            // a lone cell takes what is above it
            let lonely = down |> send [ GridState("pivot", { down.Main with Selected = Some(r2 + 3, c0); Anchor = None }) ]
            let a5 = fst (leaf lonely (r2 + 3) c0)
            let filled = lonely |> send [ Key "Ctrl+D" ]
            Expect.equal (Planning.source filled.G a5 0) (Planning.source filled.G a4 0) "a lone cell takes the cell above it"
            // right: the first column goes over the others
            let sideways = { filled with Main = { filled.Main with Selected = Some(r2 + 1, c0 + 1); Anchor = Some(r2 + 1, c0) } }
            let right = sideways |> send [ Key "Ctrl+R" ]
            Expect.equal (Planning.source right.G a3 1) (Planning.source right.G a3 0) "the first column goes right over the second"
        testCase "a range that holds no cell of the plan copies the numbers it shows, and a paste into it changes nothing" <| fun () ->
            let m = planModel () |> send [ GridState("pivot", { Grid.start with Selected = Some(0, 0); Anchor = Some(1, 1) }) ]
            Expect.equal (Model.Plan.inRange m) [] "the totals are no cells of the plan"
            let text = (Model.clipboardText m).Value
            Expect.isTrue (text.Contains "\t" && text.EndsWith "\r\n") "a block"
            let after = m |> send [ Pasted "1\t2\r\n3\t4" ]
            Expect.equal (Planning.count after.G) 0 "nothing was written"
        testCase "the clipboard: a copy is the selection, a cut takes it away, a paste goes in at the caret, and into a selected cell it is a step of the plan" <| fun () ->
            let m0 = planModel () |> select 3 5
            Expect.isSome (Model.clipboardText m0) "a cell that is selected copies what it holds"
            let editing = m0 |> send [ BeginEdit(Some "=Actual*2"); Caret(0, false) ]
            Expect.equal (Model.clipboardText editing) None "nothing is selected in the line: nothing to copy"
            let sel = { editing with Shift = true } |> send [ Key "Right"; Key "Right"; Key "Right"; Key "Right"; Key "Right"; Key "Right" ]
            Expect.equal (Model.clipboardText sel) (Some "=Actua") "the selection"
            let cut = { sel with Shift = false } |> send [ Key "Ctrl+X" ]
            Expect.equal (cut.Editing |> Option.map (fun e -> e.Text)) (Some "l*2") "a cut takes it away"
            let pasted = cut |> send [ Pasted "Budget" ]
            Expect.equal (pasted.Editing |> Option.map (fun e -> e.Text)) (Some "Budgetl*2") "a paste goes in at the caret"
            let kept = m0 |> send [ Pasted " 750 " ]
            Expect.approxEqual (budget kept 3 5) 750.0 1e-9 "into a selected cell that is not being written it is kept, trimmed"
            Expect.equal kept.Steps 1 "as one step on the tape"
            Expect.approxEqual (budget (kept |> send [ Undo ]) 3 5) (budget m0 3 5) 1e-9 "which undo takes back"
        testCase "F2 opens a cell with what is in it: the ledger's budget as a number, or the text that was written" <| fun () ->
            let m0 = planModel () |> select 2 4
            let e0 = (m0 |> send [ Key "F2" ]).Editing.Value
            Expect.equal e0.Text (Format.editable (Cube.leaf m0.G.Base.Peek 1 2 4)) "the budget of the ledger, in whole cents"
            Expect.equal (e0.Account, e0.Period) (2, 4) "the account and the month"
            let e1 = (m0 |> send [ BeginEdit(Some "=Actual*2"); CommitEdit; Key "F2" ]).Editing.Value
            Expect.equal e1.Text "=Actual*2" "the formula, not its value"
        testCase "a sum of the ledger opens and copies in whole cents, and a cell kept as it was opened is no step" <| fun () ->
            let m0 = planModel ()
            // a cell whose float says more than cents
            let account, period =
                Seq.find (fun (a, p) -> (Value.numberText (Cube.leaf m0.G.Base.Peek 1 a p)).Split('.') |> Array.last |> String.length > 2)
                    (seq { for a in 0 .. 9 do for p in 0 .. 11 -> a, p })
            let selected = m0 |> select account period
            let text = (selected |> send [ Key "F2" ]).Editing.Value.Text
            Expect.isTrue (text.IndexOf '.' < 0 || text.Length - text.IndexOf '.' <= 3) "at most two decimals"
            Expect.equal (Model.clipboardText selected) (Some text) "and copied as it is opened"
            let kept = selected |> send [ Key "F2"; Key "Enter" ]
            Expect.equal (kept.Editing, kept.Steps, Planning.source kept.G account period) (None, 0, "") "Enter on it writes nothing"
        testCase "a formula reads the ledger by name: Actual and Budget are the numbers of that account and month" <| fun () ->
            let m0 = planModel ()
            let m = m0 |> put 4 7 "=Actual*1.1" |> put 4 8 "=Budget+100"
            Expect.approxEqual (budget m 4 7) (Cube.leaf m0.G.Base.Peek 0 4 7 * 1.1) 1e-6 "ten percent over what was booked"
            Expect.approxEqual (budget m 4 8) (Cube.leaf m0.G.Base.Peek 1 4 8 + 100.0) 1e-6 "the ledger's budget and a hundred"
            let r = placeOf m.Cube.RowTree m.Rows 4
            Expect.stringStarts (Model.Table.cell m r (placeOf m.Cube.ColTree m.Cols 7)).Text "ƒ " "a formula is marked"
            Expect.approxEqual (total m 1) (total m0 1 + (budget m 4 7 - budget m0 4 7) + (budget m 4 8 - budget m0 4 8)) 1e-6 "the total moved by both"
        testCase "a cell that reads another is calculated again when it changes, and only what changed is written into the cube" <| fun () ->
            // account 0 is row 1, period 0 is column A, period 1 is column B
            let m0 = planModel () |> put 0 0 "100" |> put 0 1 "=A1*2"
            Expect.approxEqual (budget m0 0 1) 200.0 1e-9 "B1 is twice A1"
            let m = m0 |> put 0 0 "150"
            Expect.approxEqual (budget m 0 1) 300.0 1e-9 "and follows it"
            Expect.equal (m.LastRecalc |> Option.map (fun r -> r.Changed)) (Some 2) "A1 and B1: two cells changed, the rest was left alone"
            let same = m |> put 0 0 "150.0"
            Expect.equal (same.LastRecalc |> Option.map (fun r -> r.Changed)) (Some 0) "the same value written another way changes nothing downstream"
        testCase "an error is shown as the error it is, and the ledger's budget stays in the totals" <| fun () ->
            let m0 = planModel ()
            let m = m0 |> put 1 1 "=1/0" |> put 1 2 "=nonsense" |> put 1 3 "=C2"
            let text period = (Model.Table.cell m (placeOf m.Cube.RowTree m.Rows 1) (placeOf m.Cube.ColTree m.Cols period)).Text
            Expect.stringContains (text 1) "#DIV/0!" "division by zero"
            Expect.stringContains (text 2) "#NAME?" "a name that nothing knows"
            Expect.stringContains (text 3) "#NAME?" "an error is read on"
            Expect.approxEqual (total m 1) (total m0 1) 1e-6 "none of them is a number, so the totals are the ledger's"
            let loop = m0 |> put 2 0 "=B3" |> put 2 1 "=A3"
            Expect.stringContains (Model.Table.cell loop (placeOf loop.Cube.RowTree loop.Rows 2) (placeOf loop.Cube.ColTree loop.Cols 0)).Text "#CYCLE!" "a loop is named"
            Expect.approxEqual (total loop 1) (total m0 1) 1e-6 "and costs the totals nothing"
        testCase "an error that is corrected puts its number into the totals" <| fun () ->
            let m0 = planModel ()
            let m = m0 |> put 1 1 "=1/0" |> put 1 1 "=Actual"
            Expect.approxEqual (budget m 1 1) (Cube.leaf m0.G.Base.Peek 0 1 1) 1e-6 "the number"
            Expect.approxEqual (total m 1) (total m0 1 - budget m0 1 1 + budget m 1 1) 1e-6 "in the total"
        testCase "undo and redo go back and forward over the steps, also across cells that read each other" <| fun () ->
            let m0 = planModel ()
            let m1 = m0 |> put 0 0 "100" |> put 0 1 "=A1*2" |> put 0 0 "150"
            Expect.approxEqual (budget m1 0 1) 300.0 1e-9 "after three steps"
            let u1 = m1 |> send [ Key "Undo" ]
            Expect.approxEqual (budget u1 0 0) 100.0 1e-9 "A1 is as it was"
            Expect.approxEqual (budget u1 0 1) 200.0 1e-9 "and B1 followed it back"
            let u3 = u1 |> send [ Undo; Undo ]
            Expect.approxEqual (total u3 1) (total m0 1) 1e-6 "all three undone: the totals of the ledger"
            Expect.equal (Planning.count u3.G) 0 "the plan is empty"
            Expect.equal (u3 |> send [ Undo ]) u3 "nothing more to undo changes nothing"
            let r = u3 |> send [ Key "Redo"; Redo; Redo ]
            Expect.approxEqual (budget r 0 1) 300.0 1e-9 "all three again"
            Expect.approxEqual (total r 1) (total m1 1) 1e-6 "the same totals"
            let branched = u1 |> put 5 5 "7"
            Expect.isFalse branched.G.Timeline.CanRedo "a new step ends what could be redone"
        testCase "Delete empties the cell of the plan that is selected, and that is a step that can be undone" <| fun () ->
            let m0 = planModel ()
            let m1 = m0 |> put 6 6 "5000"
            let m2 = m1 |> select 6 6 |> send [ Key "Delete" ]
            Expect.equal (Planning.source m2.G 6 6) "" "empty"
            Expect.approxEqual (budget m2 6 6) (budget m0 6 6) 1e-9 "the ledger's budget is back"
            Expect.approxEqual (total m2 1) (total m0 1) 1e-6 "and so are the totals"
            Expect.approxEqual (budget (m2 |> send [ Undo ]) 6 6) 5000.0 1e-9 "undone"
            // the book of the plan is one mutable store that the models of a run share, so the empty cell is looked at in a fresh model
            let fresh = planModel () |> select 6 6
            Expect.equal (fresh |> send [ Key "Delete" ]) fresh "an empty cell has nothing to empty"
        testCase "moving to another cell keeps what was written; Tab keeps it and moves right" <| fun () ->
            let m0 = planModel () |> select 7 2
            let moved = m0 |> send [ BeginEdit(Some "321"); GridState("pivot", { m0.Main with Selected = Some(fst m0.Main.Selected.Value, snd m0.Main.Selected.Value + 1) }) ]
            Expect.approxEqual (budget moved 7 2) 321.0 1e-9 "kept"
            Expect.equal moved.Editing None "and the editing is over"
            let tabbed = m0 |> send [ BeginEdit(Some "654"); Key "Tab" ]
            Expect.approxEqual (budget tabbed 7 2) 654.0 1e-9 "kept"
            Expect.equal tabbed.Main.Selected (Some(fst m0.Main.Selected.Value, snd m0.Main.Selected.Value + 1)) "one to the right"
        testCase "only a leaf by a leaf on the Budget measure of the accounts and months can be written" <| fun () ->
            let actual = init () |> send [ Fold true ] |> select 0 0
            Expect.equal (actual |> send [ Key "5" ]).Editing None "Actual is the ledger's: nothing to write"
            let m = planModel ()
            Expect.equal (m |> send [ GridState("pivot", { m.Main with Selected = Some(0, 0) }); Key "5" ]).Editing None "the grand total is no cell of the plan"
            let group = Array.findIndex (fun n -> m.Cube.RowTree.Nodes.[n].Children.Length > 0 && n <> 0) m.Rows
            Expect.equal (m |> send [ GridState("pivot", { m.Main with Selected = Some(group, 2) }); Key "5" ]).Editing None "a group is a sum, not a cell"
            let centres = planModel () |> send [ SetPivot 1; Fold true ]
            Expect.equal (centres |> send [ GridState("pivot", { centres.Main with Selected = Some(centres.Rows.Length - 1, centres.Cols.Length - 1) }); Key "5" ]).Editing None "cost centres have no plan"
            Expect.equal (m |> select 0 0 |> send [ BeginEdit(Some "5"); SetMeasure 0 ]).Editing None "changing the measure ends an editing"
        testCase "turning the table keeps the plan: the months by the accounts show the same cells, the cost centres the ledger" <| fun () ->
            let m0 = planModel () |> put 0 0 "900" |> put 9 9 "=Actual/2"
            let turned = m0 |> send [ SetPivot 2; Fold true ]
            Expect.approxEqual (total turned 1) (total m0 1) 1e-6 "the same grand total"
            Expect.approxEqual (Cube.leaf turned.Cube 1 0 0) 900.0 1e-9 "the cell is the same: period 0 of account 0"
            Expect.approxEqual (Cube.leaf turned.Cube 1 9 9) (budget m0 9 9) 1e-6 "and the formula"
            let edited = turned |> send [ GridState("pivot", { turned.Main with Selected = Some(placeOf turned.Cube.RowTree turned.Rows 3, placeOf turned.Cube.ColTree turned.Cols 4) }); BeginEdit(Some "11"); CommitEdit ]
            Expect.approxEqual (Cube.leaf edited.Cube 1 3 4) 11.0 1e-9 "written in the turned table: row = month 3, column = account 4"
            let back = edited |> send [ SetPivot 0 ]
            Expect.approxEqual (budget back 4 3) 11.0 1e-9 "and it is account 4, month 3 when turned back"
            Expect.approxEqual (total back 1) (total edited 1) 1e-6 "the same total again"
            let centres = back |> send [ SetPivot 1 ]
            Expect.approxEqual (total centres 1) (Cube.value (init () |> send [ SetPivot 1 ]).Cube 1 0 0) 1e-6 "by cost centre the ledger's own budget"
        testCase "the tape has every step with what the engine did for it, and the History tab shows it, the newest first" <| fun () ->
            let m0 = planModel ()
            let m = m0 |> put 0 0 "100" |> put 0 1 "=A1*2" |> put 0 0 "150" |> send [ Select "history" ]
            let tape = Planning.tape m.G
            Expect.equal (tape |> Array.map (fun e -> e.Number) |> Array.toList) [ 1; 2; 3 ] "three steps, numbered"
            Expect.equal m.Steps 3 "the model counts them"
            Expect.stringContains tape.[2].Label " = 150" "the label says what was written"
            // the last step changed A1 and B1 (and the cube that holds them): it reached more than it ran or the same, and ran at least what changed
            let last = tape.[2].Flushed
            Expect.isTrue (last.Ran <= last.Reached && last.Changed <= last.Ran) "ran at most what was reached, changed at most what ran"
            Expect.isTrue (last.Changed >= 2) "A1, B1 and the cube changed"
            Expect.stringStarts (Model.Table.historyRow tape 0).Label "3  " "the newest step is the first line"
            Expect.stringStarts (Model.Table.historyRow tape 2).Label "1  " "the oldest the last"
            Expect.equal (Model.Table.historyCell tape 0 3).Text (string last.Changed) "the column that says how many changed"
            Expect.equal m.Tab "history" "the tab is on show"
            // the keys move the history's table and not the pivot
            let moved = m |> send [ Key "Down" ]
            Expect.equal moved.Main m.Main "the pivot did not move"
            Expect.notEqual moved.HistoryGrid m.HistoryGrid "the history did"
            // a cell cannot be written while the history is on show
            Expect.equal (m |> select 0 0 |> send [ Key "5" ]).Editing None "no plan cell is selected on this tab"
        testCase "the cube of an edited plan is the one that is built from the whole plan at once" <| fun () ->
            let m = planModel () |> put 0 0 "100" |> put 0 1 "=A1+Actual" |> put 12 3 "=Budget*3" |> put 0 0 "=Actual" |> put 12 3 "" |> send [ Undo ]
            // the cube that is made of the facts and the whole plan at once: every cell of the plan that is a number written over the budget
            let numbers =
                [| for k in m.G.Doc.Keys(m.G.Node, "cells") do
                     let at = CellRef.ofKey (int k)
                     match m.G.Sheet.Peek at with
                     | Number n -> yield (at.Row, at.Col, n)
                     | _ -> () |]
            let whole = Cube.withLeaves m.G.Raw.Peek 1 numbers
            for measure in 0 .. Model.measureCount - 1 do
                for (r, c) in [ (0, 0); (0, 1); (1, 0); (2, 5); (4, 10); (m.Cube.RowTree.Nodes.Length - 1, m.Cube.ColTree.Nodes.Length - 1) ] do
                    Expect.approxEqual (Cube.value m.Cube measure r c) (Cube.value whole measure r c) 1e-6 ("measure " + string measure + " at " + string r + "," + string c)
    ]

let scene =
    testList "Scene" [
        testCase "the page is built: a table with its name and the selected cell, a strip of tabs, the buttons" <| fun () ->
            let text = TextEngine.approximate
            let app = App.create text 5000 clock noFiles
            let build () = app.Build(0.0f, Vec2.create 1280.0f 800.0f)
            let nodes = SemanticTree.walk (build ())
            let grid = nodes |> Array.find (fun s -> s.Role = Role.Grid)
            Expect.stringContains grid.Name "Accounts × Periods" "named after the pivot"
            Expect.isTrue (nodes |> Array.exists (fun s -> s.Role = Role.TabList)) "a strip of tabs"
            Expect.isTrue (nodes |> Array.exists (fun s -> s.Role = Role.Tab && s.Name = "Pivot" && s.Selected)) "the pivot tab is selected"
            Expect.isTrue ((nodes |> Array.filter (fun s -> s.Role = Role.Button) |> Array.length) >= 10) "the buttons of the pivots, the measures and Open all and Fold all"
            app.Dispatch(Key "Down")
            let after = SemanticTree.walk (build ()) |> Array.find (fun s -> s.Role = Role.Grid)
            Expect.stringContains after.Value "Total" "the selected cell is said"
            app.Dispatch(OpenCell(1, 1))
            let tabs = SemanticTree.walk (build ()) |> Array.filter (fun s -> s.Role = Role.Tab)
            Expect.equal tabs.Length 4 "the pivot, the history, the charts and the lines of the cell"
            Expect.isTrue (tabs |> Array.exists (fun s -> s.Selected && s.Name <> "Pivot")) "the new tab is the one on show"
        testCase "the History tab is a table of its own, and builds with no step on the tape too" <| fun () ->
            let app = App.create TextEngine.approximate 5000 clock noFiles
            let build () = SemanticTree.walk (app.Build(0.0f, Vec2.create 1280.0f 800.0f))
            app.Dispatch(Select "history")
            let empty = build () |> Array.find (fun s -> s.Role = Role.Grid)
            Expect.stringContains empty.Name "History of the plan" "named"
            Expect.isTrue (build () |> Array.exists (fun s -> s.Role = Role.Tab && s.Name = "History" && s.Selected)) "the History tab is selected"
        testCase "a canvas of another size is told to the model" <| fun () ->
            let app = App.create TextEngine.approximate 1000 clock noFiles
            app.Build(0.0f, Vec2.create 900.0f 600.0f) |> ignore
            Expect.equal app.Model.Viewport (Vec2.create 900.0f 600.0f) "the size"
    ]

// ── the charts: the same numbers as the table, and a press on a part opens its lines ──

let private periodOf (m: Model) (year: int) : int = Report.period m.Facts.Dimensions.[Ledger.Periods].Tree year

/// What the lines of the tab on show add up to (the Actual amounts).
let private onShow (m: Model) : float = (m.Details |> List.find (fun d -> d.Id = m.Tab)).Entries |> Array.sumBy (fun line -> m.Facts.Values.[0].[line])

let charts =
    testList "Charts" [
        testCase "the money flow holds what comes in and goes out: every node between gives as much as it takes, and the result closes it" <| fun () ->
            let m = init ()
            let n = Report.flow m.G.Accounts.Peek 0 0
            let sum (ends: int[]) (node: int) = Seq.sum (seq { for e in 0 .. n.From.Length - 1 do if ends.[e] = node then yield n.Weights.[e] })
            for node in 0 .. n.Names.Length - 1 do
                let into, out = sum n.To node, sum n.From node
                if into > 0.0 && out > 0.0 then Expect.approxEqual into out 1e-4 n.Names.[node]
            let total = Cube.value m.G.Accounts.Peek 0 0 0
            let result = if total < 0.0 then "Loss" else "Profit"
            let at = (Network.index result n).Value
            Expect.approxEqual (sum n.From at + sum n.To at) (abs total) 1e-4 "the result is the total of the table"
        testCase "the size of an account is what was booked on it, without its sign, and the plan is in the budget" <| fun () ->
            let m = planModel ()
            let size (measure: int) (m: Model) = (Report.accounts m.G.Accounts.Peek measure 0).[0]
            Expect.approxEqual (size 0 m) (abs (Cube.value m.G.Accounts.Peek 0 m.G.Accounts.Peek.RowTree.LeafNodes.[0] 0)) 1e-6 "Actual"
            // read before the step: the plan is one graph that the models of a run share
            let budget, actual = size 1 m, size 0 m
            let planned = put 0 0 "1000000000" m
            Expect.isTrue (size 1 planned > budget + 900000000.0) "a planned month is in the size of the account"
            Expect.approxEqual (size 0 planned) actual 1e-6 "Actual is not planned"
        testCase "the costs of the places are the costs of the ledger, year by year" <| fun () ->
            let m = init ()
            let costs = Report.costs m.Facts
            let spent (year: int) = Report.places costs 0 (periodOf m year) |> Array.sumBy snd
            let revenue = Cube.value m.G.Accounts.Peek 0 m.G.Accounts.Peek.RowTree.Nodes.[0].Children.[0] 0
            Expect.approxEqual (spent 0) (revenue - Cube.value m.G.Accounts.Peek 0 0 0) 1e-4 "revenue less the result"
            Expect.approxEqual (spent 1 + spent 2) (spent 0) 1e-4 "the years add up"
            Expect.equal (Report.places costs 0 0).Length Ledger.centreLocations.Length "every cost centre has its place"
        testCase "a pressed part is the node it names: the particular one of a path or of a flow, a centre by its name, nothing for the result" <| fun () ->
            let f = (init ()).Facts
            let label (dim: int, node: int) = f.Dimensions.[dim].Tree.Nodes.[node].Label
            let picked chart names = Report.picked f chart names |> Option.map label
            Expect.equal (picked Accounts [| "Revenue"; "Revenue / Services"; "Revenue / Services / 4011 Support" |]) (Some "4011 Support") "a leaf of the treemap"
            Expect.equal (picked Accounts [| "Operating expenses"; "Operating expenses / IT" |]) (Some "IT") "a group, though an account is called like other things"
            Expect.equal (picked Flow [| "Product sales"; "Money in" |]) (Some "Product sales") "the flow out of a group"
            Expect.equal (picked Flow [| "Money in"; "Financial" |]) (Some "Financial") "the flow into a class"
            Expect.equal (picked Flow [| "Money in"; "Profit" |]) None "no account"
            Expect.equal (picked Places [| "Tokyo" |]) (Some "Tokyo") "a place"
        testCase "a pressed place opens its cost lines of the year in a tab, the same tab the second time" <| fun () ->
            let m = init () |> send [ Select "charts"; ShowChart Places; ShowYear 2; ChartPick [| "Berlin" |] ]
            Expect.equal (m.Details |> List.map (fun d -> d.Title)) [ "Berlin · 2026" ] "named after the place and the year"
            let _, map = m.Costs.Value
            let cost = Report.places map 0 (periodOf m 2) |> Array.find (fun (name, _) -> name = "Berlin") |> snd
            Expect.approxEqual (-(onShow m)) cost 1e-4 "the lines add up to what the map says"
            let again = m |> send [ Select "charts"; ChartPick [| "Berlin" |] ]
            Expect.equal again.Details.Length 1 "no second tab"
            Expect.equal again.Tab m.Tab "and it is on show"
        testCase "a corrected line is on the map when the map is on show" <| fun () ->
            let m = init () |> send [ Select "charts"; ShowChart Places; ChartPick [| "Paris" |] ]
            let line = (m.Details.Head).Entries.[0]
            let spent (m: Model) = Report.places (snd m.Costs.Value) 0 0 |> Array.sumBy snd
            // read now: the correction is written into the ledger's array
            let before, amount = spent m, m.Facts.Values.[0].[line]
            let next = m |> send [ GridState(m.Tab, { Grid.start with Selected = Some(0, 3) }); Key "0"; Key "Enter"; Select "charts" ]
            Expect.approxEqual (spent next) (before + amount) 1e-4 "a line of costs set to nothing is gone from the costs"
        testCase "the charts are built on the page: the choices, the years, and a press on the treemap opens lines" <| fun () ->
            let app = App.create TextEngine.approximate 5000 clock noFiles
            let window = Vec2.create 1280.0f 800.0f
            app.Dispatch(Select "charts")
            for chart, _ in Report.charts do
                app.Dispatch(ShowChart chart)
                let names = SemanticTree.walk (app.Build(0.0f, window)) |> Array.filter (fun s -> s.Role = Role.Tab) |> Array.map (fun s -> s.Name)
                for wanted in [ "Charts"; "Money flow"; "Accounts"; "Places"; "Both years"; "2026" ] do
                    Expect.isTrue (Array.contains wanted names) wanted
            app.Dispatch(ShowChart Accounts)
            let room = Layout.gridRect window
            let at = Vec2.create (room.X + room.W * 0.5f) (room.Y + room.H * 0.5f)
            Hit.Dispatcher().Handle(app.Build(0.0f, window), PointerDown(at, 0)) |> ignore
            Expect.equal app.Model.Details.Length 1 "the lines of the account under the pointer"
            Expect.equal app.Model.Tab app.Model.Details.Head.Id "on show"
        testCase "the choices fit a phone, one below the other" <| fun () ->
            let app = App.create TextEngine.approximate 1000 clock noFiles
            let window = Vec2.create 390.0f 800.0f
            app.Dispatch(Select "charts")
            let scene = app.Build(0.0f, window)
            let nodes = SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f scene)
            let boundsOf (name: string) = (nodes |> Array.find (fun n -> n.Info.Role = Role.TabList && n.Info.Name = name)).Bounds
            let which, year = boundsOf "Chart", boundsOf "Year"
            Expect.isTrue (year.Y >= which.Y + which.H) "below"
            Expect.isTrue (which.X + which.W <= window.X && year.X + year.W <= window.X) "inside the window"
        testCase "a narrow page has its pivot in a list and its measures in one frame, inside the window" <| fun () ->
            let app = App.create TextEngine.approximate 1000 clock noFiles
            let window = Vec2.create 390.0f 800.0f
            let shown () =
                SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f (app.Build(0.0f, window)))
            let find (role: Role) (name: string) = shown () |> Array.find (fun n -> n.Info.Role = role && n.Info.Name = name)
            let inside (n: SemanticNode) = n.Bounds.X >= 0.0f && n.Bounds.X + n.Bounds.W <= window.X
            let pivots, measures = find Role.ComboBox "Pivot", find Role.TabList "Measure"
            let openAll, foldAll = find Role.Button "Open all", find Role.Button "Fold all"
            Expect.isTrue (List.forall inside [ pivots; measures; openAll; foldAll ]) "nothing runs out of the window"
            Expect.isTrue (pivots.Bounds.X + pivots.Bounds.W <= openAll.Bounds.X && openAll.Bounds.X + openAll.Bounds.W <= foldAll.Bounds.X) "side by side, not over each other"
            pivots.Info.Act SemanticAction.Activate
            Expect.isTrue app.Model.PivotMenu "the list is open"
            (find Role.Option "Cost centres × Periods").Info.Act SemanticAction.Activate
            Expect.equal (app.Model.Pivot, app.Model.PivotMenu) (1, false) "chosen, and closed"
            app.Dispatch TogglePivots
            app.Dispatch(SetMeasure 1)
            Expect.isFalse app.Model.PivotMenu "anything else that is done closes it"
        testCase "the narrowest phone has its measures under short names" <| fun () ->
            let app = App.create TextEngine.approximate 1000 clock noFiles
            let window = Vec2.create 320.0f 640.0f
            let nodes = SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f (app.Build(0.0f, window)))
            let measures = nodes |> Array.find (fun n -> n.Info.Role = Role.TabList && n.Info.Name = "Measure")
            Expect.isTrue (measures.Bounds.X + measures.Bounds.W <= window.X) "inside the window"
            Expect.isTrue (nodes |> Array.exists (fun n -> n.Info.Role = Role.Tab && n.Info.Name = "Var. %")) "the variance in per cent"
        testCase "the table of a narrow page keeps a column beside its row header" <| fun () ->
            let narrow = init () |> send [ Resize(Vec2.create 390.0f 800.0f) ]
            let frame = Model.mainFrame narrow
            Expect.isTrue (frame.Width - frame.Metrics.HeaderWidth >= frame.Metrics.ColWidth) "one column at the least"
            Expect.equal (Model.mainFrame (init ())).Metrics Layout.mainMetrics "a wide page is as it was"
    ]

// ── the ledger: the booked amount of a journal line, corrected in the tab of the lines ──

/// The lines behind the grand total: a tab with every journal line, with the Actual amount of the line at place `r` selected.
let private linesTab (r: int) (m: Model) : Model =
    let m1 = m |> send [ OpenCell(0, 0) ]
    let d = m1.Details.Head
    m1 |> send [ GridState(d.Id, { d.Grid with Selected = Some (r, 3) }) ]

/// The journal line at place `r` of the tab that is on show.
let private lineAt (m: Model) (r: int) : int = (m.Details |> List.find (fun d -> d.Id = m.Tab)).Entries.[r]

let private booked (m: Model) (line: int) : float = m.Facts.Values.[0].[line]

/// Correct the booked amount of the line at place `r`, the way a person does: select it, type, Enter.
let private correctTo (r: int) (text: string) (m: Model) : Model = m |> linesTab r |> send (text |> Seq.map (fun c -> Key (string c)) |> List.ofSeq) |> send [ Key "Enter" ]

let correcting =
    testList "Ledger lines" [
        testCase "a finger has buttons for what it has no key for: keep and cancel while writing, undo after a step" <| fun () ->
            let page = App.create TextEngine.approximate 3000 clock noFiles
            let tools () =
                SemanticTree.walk (page.Build(0.0f, Vec2.create 390.0f 800.0f)) |> Array.choose (fun s -> if s.Role = Role.Button && (s.Id.StartsWith "edit/" || s.Id.StartsWith "steps/") then Some(s.Id, s.Disabled) else None) |> List.ofArray
            page.Dispatch(SetMeasure 1)
            page.Dispatch(Fold true)
            let m = page.Model
            let account = Seq.find (fun r -> (Model.Plan.leafAt m r 3).IsSome) (seq { 0 .. m.Rows.Length - 1 })
            page.Dispatch(GridState("pivot", { m.Main with Selected = Some(account, 3) }))
            Expect.equal (tools ()) [] "nothing to take back, nothing being written"
            page.Dispatch(Key "F2")
            Expect.equal (tools ()) [ "edit/cancel", false; "edit/keep", false ] "while writing"
            page.Dispatch(Key "7")
            page.Dispatch(Key "Enter")
            Expect.equal (tools ()) [ "steps/undo", false; "steps/redo", true ] "after a step"
            page.Finger false
            Expect.equal (tools ()) [] "a mouse has its keys"

        testCase "the keyboard of the platform is asked for where something is written, and only there" <| fun () ->
            let m = init () |> send [ SetMeasure 1 ]
            Expect.equal (View.keyboard (Some "grid") m) 0 "no cell is selected"
            let line = linesTab 0 m
            Expect.equal (View.keyboard (Some "grid") (planModel () |> select 0 0)) 1 "a cell of the plan"
            Expect.equal (View.keyboard (Some "grid") line) 1 "the booked amount of a line"
            Expect.equal (View.keyboard (Some "measure/1") line) 0 "a button has the focus"
            Expect.equal (View.keyboard None line) 0 "nothing has it"

        testCase "the order of the columns of the lines is a setting: what is named comes first, none is lost, and the amount is corrected where it is" <| fun () ->
            let order (names: string) = LineColumn.ofNames names |> List.ofArray
            Expect.equal (order "") (List.ofArray LineColumn.standard) "as it stands"
            Expect.equal (order "Actual, centre,nonsense,actual") [ LineColumn.Actual; LineColumn.CostCentre; LineColumn.Account; LineColumn.Reference; LineColumn.Budget ] "named first, once"
            let query = dict [ "keyboard", "second-tap"; "columns", "actual" ]
            let asked = Settings.ofQuery (fun name -> if query.ContainsKey name then query.[name] else "")
            Expect.equal (asked.TypeOn, List.head (List.ofArray asked.LineColumns)) (TypeOn.SecondTap, LineColumn.Actual) "both from the address"
            let lines = linesTab 0 (init () |> send [ SetMeasure 1 ])
            let moved = lines |> send [ Configure { Settings.standard with LineColumns = asked.LineColumns } ]
            let d = moved.Details |> List.find (fun d -> d.Id = moved.Tab)
            Expect.equal (d.Grid.Selected, (Model.Lines.selected moved)) (None, None) "the cell that was selected is another one now"
            Expect.equal ((Model.Table.detailCol moved 0).Label, (Model.Table.detailCell moved d 0 0).Text) ("Actual", Format.amount moved.Facts.Values.[0].[d.Entries.[0]]) "the amount stands first"
            let picked (c: int) = Model.Lines.selected (moved |> send [ GridState(d.Id, { d.Grid with Selected = Some(0, c) }) ])
            Expect.equal (picked 0, picked 3) (Some d.Entries.[0], None) "and is corrected there"

        testCase "where the second tap writes, a selected cell asks for no keyboard until it is written" <| fun () ->
            Expect.equal (TypeOn.ofName "second-tap", TypeOn.ofName "", TypeOn.ofName "nonsense") (TypeOn.SecondTap, TypeOn.FirstTap, TypeOn.FirstTap) "the names of the setting"
            for m in [ planModel () |> select 0 0; linesTab 0 (init () |> send [ SetMeasure 1 ]) ] |> List.map (send [ Configure { Settings.standard with TypeOn = TypeOn.SecondTap } ]) do
                Expect.equal (View.keyboard (Some "grid") m) 0 "selected"
                Expect.equal (View.keyboard (Some "grid") (m |> send [ Key "F2" ])) 1 "written"
        testCase "a corrected amount is the booked amount of the line, and every total above it moves by the difference" <| fun () ->
            let m0 = init () |> send [ Fold true ]
            let line = lineAt (linesTab 3 m0) 3
            let before = booked m0 line
            let m = m0 |> correctTo 3 "12345.6"
            Expect.approxEqual (booked m line) 12345.6 1e-9 "the line"
            Expect.approxEqual (Cube.value m.Cube 0 0 0) (Cube.value m0.Cube 0 0 0 - before + 12345.6) 1e-6 "the grand total moved by exactly that"
            Expect.approxEqual (Cube.value m.Cube 1 0 0) (Cube.value m0.Cube 1 0 0) 1e-9 "the budget is not touched"
            Expect.equal m.Correcting None "the correcting is over"
            Expect.equal m.Steps (m0.Steps + 1) "one step on the tape"
            Expect.isTrue (Planning.isCorrected m.G line) "the line says it was corrected"
            let d = m.Details.Head
            Expect.stringStarts (Model.Table.detailCell m d 3 3).Text "• " "and the tab marks it"
            Expect.stringContains (Planning.tape m.G |> Array.last).Label (Model.Lines.reference line) "the tape names the line"
        testCase "the total of the cell that the tab was opened for follows, also after the tab was opened" <| fun () ->
            let m0 = init () |> send [ OpenCell(1, 1) ]
            let d = m0.Details.Head
            let line = d.Entries.[0]
            let cellBefore = Cube.value m0.Cube 0 m0.Rows.[1] m0.Cols.[1]
            // the models of a run share the facts (a correction is written into them), so what the line was is read before
            let before = booked m0 line
            let m = m0 |> send [ GridState(d.Id, { d.Grid with Selected = Some (0, 3) }); Key "1"; Key "0"; Key "0"; Key "Enter" ]
            Expect.approxEqual (Cube.value m.Cube 0 m.Rows.[1] m.Cols.[1]) (cellBefore - before + 100.0) 1e-6 "the cell the lines are behind"
        testCase "keys: a character starts it, F2 starts with the amount, Backspace takes one back, Escape throws it away, text that is no number stays open" <| fun () ->
            let m0 = init () |> linesTab 0
            let line = lineAt m0 0
            let f2 = m0 |> send [ Key "F2" ]
            Expect.equal (f2.Correcting |> Option.map (fun e -> e.Line)) (Some line) "the line"
            Expect.equal (f2.Correcting |> Option.map (fun e -> e.Text)) (Some (Value.numberText (booked m0 line))) "starts with the amount that the line has"
            let typed = m0 |> send [ Key "7"; Key "8"; Key "9"; Key "Backspace" ]
            Expect.equal (typed.Correcting |> Option.map (fun e -> e.Text)) (Some "78") "what was typed"
            Expect.equal (booked typed line) (booked m0 line) "nothing is written before Enter"
            let thrown = typed |> send [ Key "Escape" ]
            Expect.equal thrown.Correcting None "Escape ends it"
            Expect.equal thrown.Steps m0.Steps "and is no step"
            let bad = m0 |> send [ Key "a"; Key "b"; Key "Enter" ]
            Expect.isTrue bad.Correcting.IsSome "text that is no number is not kept"
            Expect.equal (booked bad line) (booked m0 line) "and changes nothing"
            let same = m0 |> send [ Key "F2"; Key "Enter" ]
            Expect.equal same.Steps m0.Steps "the amount it had is no step"
        testCase "only the Actual column can be corrected, and the amount is in whole cents" <| fun () ->
            let m0 = init () |> linesTab 0
            let d = m0.Details.Head
            let onBudget = m0 |> send [ GridState(d.Id, { d.Grid with Selected = Some (0, 4) }); Key "F2" ]
            Expect.equal onBudget.Correcting None "the Budget column is the plan's"
            let onAccount = m0 |> send [ GridState(d.Id, { d.Grid with Selected = Some (0, 0) }); Key "5" ]
            Expect.equal onAccount.Correcting None "and so are the others"
            let line = lineAt m0 0
            Expect.approxEqual (booked (m0 |> correctTo 0 "10.678") line) 10.68 1e-9 "10.678 is 10.68"
        testCase "undo and redo take a correction back and do it again, and the totals with it" <| fun () ->
            let m0 = init () |> send [ Fold true ]
            let line = lineAt (linesTab 2 m0) 2
            let m1 = m0 |> correctTo 2 "500"
            let m2 = m1 |> send [ Undo ]
            Expect.approxEqual (booked m2 line) (booked m0 line) 1e-9 "the ledger's amount again"
            Expect.approxEqual (Cube.value m2.Cube 0 0 0) (Cube.value m0.Cube 0 0 0) 1e-6 "and the total"
            Expect.isFalse (Planning.isCorrected m2.G line) "no longer corrected"
            let m3 = m2 |> send [ Redo ]
            Expect.approxEqual (booked m3 line) 500.0 1e-9 "done again"
            Expect.approxEqual (Cube.value m3.Cube 0 0 0) (Cube.value m1.Cube 0 0 0) 1e-6 "and the total"
        testCase "Delete takes the correction back as a step of its own" <| fun () ->
            let m0 = init () |> send [ Fold true ]
            let line = lineAt (linesTab 1 m0) 1
            let m1 = m0 |> correctTo 1 "77"
            let m2 = m1 |> send [ Key "Delete" ]
            Expect.approxEqual (booked m2 line) (booked m0 line) 1e-9 "the ledger's amount"
            Expect.equal m2.Steps (m1.Steps + 1) "a step on the tape"
            Expect.isFalse (Planning.isCorrected m2.G line) "no longer corrected"
            Expect.approxEqual (booked (m2 |> send [ Undo ]) line) 77.0 1e-9 "and it can be undone"
        testCase "a formula that reads the ledger is calculated again when a line is corrected" <| fun () ->
            let m0 = init () |> send [ Fold true ]
            // the line at place 0 of the grand total: its account and its month
            let line = lineAt (linesTab 0 m0) 0
            let account = m0.Facts.Dimensions.[Ledger.Accounts].Leaf.[line]
            let period = m0.Facts.Dimensions.[Ledger.Periods].Leaf.[line]
            let m1 = m0 |> send [ SetMeasure 1 ] |> select account period |> send [ BeginEdit(Some "=Actual*2"); CommitEdit ]
            let planned0 = budget m1 account period
            let actual0 = Cube.leaf m1.G.Base.Peek 0 account period
            let before = booked m1 line
            Expect.approxEqual planned0 (2.0 * actual0) 1e-6 "twice the actual"
            let m2 = m1 |> correctTo 0 "1000"
            let actual1 = Cube.leaf m2.G.Base.Peek 0 account period
            Expect.approxEqual actual1 (actual0 - before + 1000.0) 1e-6 "the ledger of the cell has the new amount"
            Expect.approxEqual (budget m2 account period) (2.0 * actual1) 1e-6 "and the formula that reads it follows"
        testCase "moving to another cell keeps what was corrected" <| fun () ->
            let m0 = init () |> linesTab 0
            let d = m0.Details.Head
            let line = lineAt m0 0
            let m = m0 |> send [ Key "4"; Key "2"; GridState(d.Id, { d.Grid with Selected = Some (1, 3) }) ]
            Expect.approxEqual (booked m line) 42.0 1e-9 "kept"
            Expect.equal m.Correcting None "and the correcting is over"
    ]

let private names (w: Workspace) (parent: string) : string list = Workspace.children w parent |> List.map (fun e -> e.Name)

let workspace =
    testList "Workspace" [
        testCase "the demo is a holding with three companies and an archive, in order" <| fun () ->
            let w = Workspace.demo
            Expect.equal (names w "") [ "Acme Holding"; "Archive" ] "the top level"
            Expect.equal (names w "g1") [ "Acme GmbH"; "Acme Ltd"; "Acme Inc" ] "the companies"
            Expect.equal (Workspace.projects w "g1") 3 "three projects in the holding"
            Expect.equal (Workspace.projects w "p2") 1 "a project counts itself"
            Expect.equal (Workspace.path w "p6") "Archive / Acme GmbH, closed year" "the path from the top"
        testCase "a new entry goes to the end of its group; a group that is not there means the top level, and so does a project" <| fun () ->
            let w, a = Workspace.add Workspace.demo Kind.Project "g5" "Acme SA"
            Expect.equal a.Parent "g5" "in the archive"
            Expect.equal (names w "g5") [ "Acme GmbH, closed year"; "Acme SA" ] "at the end"
            let _, b = Workspace.add w Kind.Group "nowhere" "Misc"
            Expect.equal b.Parent "" "an unknown group is the top level"
            let _, c = Workspace.add w Kind.Project "p2" "Misc"
            Expect.equal c.Parent "" "a project holds no entries"
            Expect.equal a.Lines Workspace.newLines "a new project starts with the lines of a new project"
        testCase "ids are never used twice, not even after a delete" <| fun () ->
            let w0 = Workspace.demo
            let w1, a = Workspace.add w0 Kind.Project "" "A"
            let w2, _ = Workspace.delete w1 a.Id
            let _, b = Workspace.add w2 Kind.Project "" "B"
            Expect.notEqual a.Id b.Id "the next number is not taken back"
        testCase "two neighbours are never called the same; a name may be reused elsewhere, and a blank name is a default" <| fun () ->
            let w1, a = Workspace.add Workspace.demo Kind.Project "g1" "Acme Ltd"
            Expect.equal a.Name "Acme Ltd 2" "the second"
            let w2, b = Workspace.add w1 Kind.Project "g1" "Acme Ltd"
            Expect.equal b.Name "Acme Ltd 3" "the third"
            let _, c = Workspace.add w2 Kind.Project "g5" "Acme Ltd"
            Expect.equal c.Name "Acme Ltd" "in another group the name is free"
            let _, d = Workspace.add Workspace.demo Kind.Group "" "   "
            Expect.equal d.Name "New group" "a blank name"
            let _, e = Workspace.add Workspace.demo Kind.Project "" ""
            Expect.equal e.Name "New project" "and for a project"
        testCase "rename trims, keeps names unique among neighbours, ignores a blank name, and leaves the entry its own name" <| fun () ->
            let w = Workspace.demo
            Expect.equal (Workspace.find (Workspace.rename w "p3" "  Acme Limited ") "p3" |> Option.map (fun e -> e.Name)) (Some "Acme Limited") "trimmed"
            Expect.equal (Workspace.find (Workspace.rename w "p3" "Acme Inc") "p3" |> Option.map (fun e -> e.Name)) (Some "Acme Inc 2") "a neighbour has that name"
            Expect.equal (Workspace.find (Workspace.rename w "p3" "Acme Ltd") "p3" |> Option.map (fun e -> e.Name)) (Some "Acme Ltd") "its own name is not taken by itself"
            Expect.equal (Workspace.rename w "p3" "  ") w "a blank name changes nothing"
            Expect.equal (Workspace.rename w "nothing" "x") w "an entry that is not there changes nothing"
        testCase "deleting a group takes everything below it, and says which entries went" <| fun () ->
            let w, gone = Workspace.delete Workspace.demo "g1"
            Expect.equal (List.sort gone) [ "g1"; "p2"; "p3"; "p4" ] "the holding and its three companies"
            Expect.equal (names w "") [ "Archive" ] "the archive is left"
            Expect.equal w.Entries.Length 2 "and its project"
            let w2, none = Workspace.delete Workspace.demo "nothing"
            Expect.equal w2 Workspace.demo "an entry that is not there changes nothing"
            Expect.equal none [] "and nothing went"
        testCase "reorder swaps with a neighbour of the same group, not past the ends, and leaves the other groups where they were" <| fun () ->
            let w = Workspace.demo
            Expect.equal (names (Workspace.reorder w "p3" -1) "g1") [ "Acme Ltd"; "Acme GmbH"; "Acme Inc" ] "up"
            Expect.equal (names (Workspace.reorder w "p3" 1) "g1") [ "Acme GmbH"; "Acme Inc"; "Acme Ltd" ] "down"
            Expect.equal (Workspace.reorder w "p2" -1) w "not past the first"
            Expect.equal (Workspace.reorder w "p4" 1) w "not past the last"
            Expect.equal (names (Workspace.reorder w "g5" -1) "") [ "Archive"; "Acme Holding" ] "the top level too"
            Expect.equal (names (Workspace.reorder w "g5" -1) "g1") [ "Acme GmbH"; "Acme Ltd"; "Acme Inc" ] "and the companies stay in their order"
            Expect.equal (names (Workspace.reorder w "g5" -1) "g5") [ "Acme GmbH, closed year" ] "and the archive keeps its book"
        testCase "move puts an entry at the end of another group; not into itself, below itself, or into a project" <| fun () ->
            let w = Workspace.demo
            let moved = Workspace.move w "p3" "g5"
            Expect.equal (names moved "g5") [ "Acme GmbH, closed year"; "Acme Ltd" ] "into the archive"
            Expect.equal (names moved "g1") [ "Acme GmbH"; "Acme Inc" ] "and out of the holding"
            Expect.equal (names (Workspace.move w "p3" "") "") [ "Acme Holding"; "Archive"; "Acme Ltd" ] "to the top level"
            Expect.equal (Workspace.move w "g1" "g1") w "not into itself"
            let nested, sub = Workspace.add w Kind.Group "g1" "Sub"
            Expect.equal (Workspace.move nested "g1" sub.Id) nested "not into a group below it"
            Expect.equal (Workspace.move w "p3" "p2") w "not into a project"
            Expect.equal (Workspace.move w "p3" "g1") w "nor into the group it is in"
            let w2, _ = Workspace.add w Kind.Project "g5" "Acme Ltd"
            Expect.equal (names (Workspace.move w2 "p3" "g5") "g5") [ "Acme GmbH, closed year"; "Acme Ltd"; "Acme Ltd 2" ] "a name that the new neighbours have is made unique"
        testCase "ancestors are the groups above an entry, the nearest first" <| fun () ->
            let w, sub = Workspace.add Workspace.demo Kind.Group "g1" "Sub"
            let w, deep = Workspace.add w Kind.Project sub.Id "Deep"
            Expect.equal (Workspace.ancestors w deep.Id) [ sub.Id; "g1" ] "two groups"
            Expect.equal (Workspace.ancestors w "g1") [] "the top level has none"
            Expect.equal (Workspace.ancestors w "zz") [] "an id that is not there"
        testCase "home: a group is its own home, a project is at home in its group, nothing is at the top" <| fun () ->
            Expect.equal (Workspace.home Workspace.demo "g1") "g1" "a group"
            Expect.equal (Workspace.home Workspace.demo "p4") "g1" "a project"
            Expect.equal (Workspace.home Workspace.demo "") "" "nothing selected"
            Expect.equal (Workspace.home Workspace.demo "zz") "" "an id that is not there"
    ]

// ── the workbench: the shell around the tree of projects and the books that are open ──

/// The demo's tree with ledgers small enough for a test.
let private small : Workspace =
    { Workspace.demo with Entries = Workspace.demo.Entries |> List.map (fun e -> if e.Kind = Kind.Project then { e with Lines = 3000 } else e) }

let private wide = Vec2.create 1280.0f 800.0f
let private phone = Vec2.create 390.0f 800.0f

let private isOpenGroup (app: WorkbenchApp) (id: string) : bool = Workbench.isOpen app.Model id

let private newApp () = Workbench.start TextEngine.approximate small clock

/// A frame of the workbench: the app builds for the window, so that what the host would do is done.
let private nodesOf (app: WorkbenchApp) (window: Vec2) : Semantics[] = SemanticTree.walk (app.Build(0.0f, window))

let private rowsOf (app: WorkbenchApp) (window: Vec2) : string list =
    nodesOf app window |> Array.filter (fun s -> s.Role = Role.TreeItem) |> Array.map (fun s -> s.Name) |> List.ofArray

let private tabsOf (app: WorkbenchApp) (window: Vec2) : string list =
    nodesOf app window |> Array.filter (fun s -> s.Role = Role.Tab && s.Id.StartsWith "wb/books/") |> Array.map (fun s -> s.Name) |> List.ofArray

let private openBooks (app: WorkbenchApp) : string list = app.Model.Books |> List.map (fun b -> b.Project)
let private entryNames (app: WorkbenchApp) (parent: string) : string list = Workspace.children app.Model.Space parent |> List.map (fun e -> e.Name)

/// Type a text the way a person does: one key at a time.
let private typeIn (app: WorkbenchApp) (text: string) =
    for c in text do app.Dispatch(WbKey((if c = ' ' then "Space" else string c), true))

/// The centre of an element in the window, from the scene as it is drawn.
let private centreOf (app: WorkbenchApp) (window: Vec2) (id: string) : Vec2 =
    let scene = app.Build(0.0f, window)
    let node = SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f scene) |> Array.find (fun n -> n.Info.Id = id)
    Vec2.create (node.Bounds.X + node.Bounds.W * 0.5f) (node.Bounds.Y + node.Bounds.H * 0.5f)

let private click (app: WorkbenchApp) (window: Vec2) (id: string) =
    let at = centreOf app window id
    let d = Hit.Dispatcher()
    let scene = app.Build(0.0f, window)
    d.Handle(scene, PointerMove at) |> ignore
    d.Handle(app.Build(0.0f, window), PointerDown(at, 0)) |> ignore
    d.Handle(app.Build(0.0f, window), PointerUp(at, 0)) |> ignore

let workbench =
    testList "Workbench" [
        testCase "a finger screen has rows for a thumb in every ledger, and a later touch moves nothing" <| fun () ->
            let app = newApp ()
            let rows () = app.Model.Books |> List.map (fun b -> (Model.mainFrame b.Ledger).Metrics.RowHeight)
            app.Dispatch(Pick "p2")
            app.Finger true
            app.Dispatch(Pick "p3")
            app.Finger false
            Expect.equal (rows ()) [ 44.0f; 44.0f ] "the open book and the later one, and after a mouse too"
            let mouse = newApp ()
            mouse.Finger false
            mouse.Dispatch(Pick "p2")
            mouse.Finger true
            Expect.equal (mouse.Model.Books |> List.map (fun b -> (Model.mainFrame b.Ledger).Metrics.RowHeight)) [ Grid.metrics.RowHeight ] "a desk stays a desk"

        testCase "the settings are of every ledger, of one that is opened later too" <| fun () ->
            let app = newApp ()
            let settings () = app.Model.Books |> List.map (fun b -> b.Ledger.Settings)
            app.Dispatch(Pick "p2")
            let set = { TypeOn = TypeOn.SecondTap; LineColumns = LineColumn.ofNames "actual" }
            app.Dispatch(WbConfigure set)
            app.Dispatch(Pick "p3")
            Expect.equal (settings ()) [ set; set ] "the open book and the later one"

        testCase "it starts with the tree and no book: the shell, one section, the groups open, a word where the ledger will be" <| fun () ->
            let app = newApp ()
            let nodes = nodesOf app wide
            Expect.isTrue (nodes |> Array.exists (fun s -> s.Role = Role.Tab && s.Id = "shell/nav/projects" && s.Selected)) "the section of the shell"
            Expect.isTrue (nodes |> Array.exists (fun s -> s.Role = Role.Heading 1 && s.Name = "Accounting")) "the name of the application"
            Expect.equal (rowsOf app wide) [ "Acme Holding"; "Acme GmbH"; "Acme Ltd"; "Acme Inc"; "Archive"; "Acme GmbH, closed year" ] "every row of the tree, in order"
            Expect.isTrue (nodes |> Array.exists (fun s -> s.Role = Role.Tree && s.Name = "Projects")) "the tree"
            Expect.isFalse (nodes |> Array.exists (fun s -> s.Role = Role.Grid)) "no ledger"
            Expect.equal (openBooks app) [] "no book"
            let levels = nodes |> Array.filter (fun s -> s.Role = Role.TreeItem) |> Array.map (fun s -> s.Level)
            Expect.equal levels [| 1; 2; 2; 2; 1; 2 |] "the depth of each row"
        testCase "a project opens its book, a second one opens beside it, and a tab brings one back to the front" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            Expect.equal (openBooks app) [ "p3" ] "one book"
            Expect.equal app.Model.Active "p3" "on show"
            Expect.equal (tabsOf app wide) [ "Acme Ltd" ] "a tab named after the project"
            let grid = nodesOf app wide |> Array.find (fun s -> s.Role = Role.Grid)
            Expect.stringContains grid.Name "Accounts × Periods" "the ledger of the single-page grid"
            app.Dispatch(Pick "p4")
            Expect.equal (tabsOf app wide) [ "Acme Ltd"; "Acme Inc" ] "two tabs, in the order they were opened"
            app.Dispatch(Show "p3")
            Expect.equal app.Model.Active "p3" "back to the first"
            Expect.equal app.Model.Selected "p3" "and it is selected in the tree"
            app.Dispatch(Pick "p3")
            Expect.equal (openBooks app) [ "p3"; "p4" ] "a project that is open is not opened again"
            app.Dispatch(CloseBook "p3")
            Expect.equal (openBooks app) [ "p4" ] "closed"
            Expect.equal app.Model.Active "p4" "the one that is left is on show"
            app.Dispatch(CloseBook "p4")
            Expect.equal app.Model.Active "" "none"
            Expect.isFalse (nodesOf app wide |> Array.exists (fun s -> s.Role = Role.Grid)) "no ledger again"
        testCase "a group is selected, not opened; its mark closes it and takes its rows out of the tree" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "g1")
            Expect.equal app.Model.Selected "g1" "selected"
            Expect.equal (openBooks app) [] "a group has no book"
            app.Dispatch(Flip "g1")
            Expect.equal (rowsOf app wide) [ "Acme Holding"; "Archive"; "Acme GmbH, closed year" ] "the holding is closed"
            app.Dispatch(Flip "g1")
            Expect.equal (rowsOf app wide).Length 6 "and open again"
        testCase "every project is a ledger of its own: another seed, another total, and a turn of one table leaves the other as it was" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            app.Dispatch(Pick "p4")
            let ledger id = (app.Model.Books |> List.find (fun b -> b.Project = id)).Ledger
            Expect.notEqual (Cube.value (ledger "p3").Cube 0 0 0) (Cube.value (ledger "p4").Cube 0 0 0) "two companies"
            app.Dispatch(InBook("p4", SetPivot 1))
            Expect.equal (ledger "p4").Pivot 1 "the book that was told"
            Expect.equal (ledger "p3").Pivot 0 "the other one is as it was"
        testCase "the pages of the books are held in the place the window leaves for them, and follow the window" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            app.Build(0.0f, wide) |> ignore
            let theme = Workbench.themeFor wide
            let size = Workbench.bookSize theme wide
            Expect.equal (app.Model.Books.Head.Ledger.Viewport) size "at the size of the page"
            Expect.isTrue (size.X < wide.X - 224.0f && size.Y < wide.Y - 52.0f - 28.0f) "less than the window: the navigation, the tree, the header and the status bar are in it"
            let narrower = Vec2.create 1000.0f 640.0f
            app.Build(0.0f, narrower) |> ignore
            Expect.equal (app.Model.Books.Head.Ledger.Viewport) (Workbench.bookSize (Workbench.themeFor narrower) narrower) "and the book follows the window"
            app.Dispatch(Pick "p4")
            app.Build(0.0f, narrower) |> ignore
            Expect.equal (app.Model.Books |> List.map (fun b -> b.Ledger.Viewport) |> List.distinct).Length 1 "a book that is opened later has the size of the others"
        testCase "the commands: every one has an id of its own, and a key is the key of one command" <| fun () ->
            let ids = Workbench.commands |> List.map (fun c -> c.Id)
            Expect.equal (List.distinct ids).Length ids.Length "ids"
            let keys = Workbench.commands |> List.collect (fun c -> c.Keys)
            Expect.equal (List.distinct keys).Length keys.Length "keys"
            Expect.isTrue (Workbench.commands |> List.forall (fun c -> c.Keys |> List.forall (fun k -> k.StartsWith "Ctrl+" || k.StartsWith "F"))) "no plain letter is a key: it starts a cell of the plan"
        testCase "Ctrl+K opens the palette; typing narrows it; Enter does the lit command; Escape closes" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            app.Dispatch(WbKey("Ctrl+K", false))
            Expect.isTrue app.Model.Palette.IsSome "open"
            app.Dispatch(WbText("measure budget", false))
            let hits, _ = Palette.hits Workbench.commands app.Model app.Model.Palette.Value
            Expect.equal (hits |> List.map (fun c -> c.Id)) [ "measure-1" ] "one command is left"
            app.Dispatch(WbKey("Enter", false))
            Expect.isTrue app.Model.Palette.IsNone "it is closed"
            Expect.equal app.Model.Books.Head.Ledger.Measure 1 "and the measure is the budget"
            app.Dispatch(WbKey("Ctrl+K", false))
            app.Dispatch(WbKey("Escape", false))
            Expect.isTrue app.Model.Palette.IsNone "Escape closes"
        testCase "the palette takes the keys while it is open: they do not reach the ledger or the tree; a command that cannot be done is listed but does nothing" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            let selected = app.Model.Books.Head.Ledger.Main.Selected
            app.Dispatch(WbKey("Ctrl+K", false))
            app.Dispatch(WbKey("Down", false))
            app.Dispatch(WbKey("Right", false))
            Expect.equal app.Model.Books.Head.Ledger.Main.Selected selected "the table did not move"
            app.Dispatch(WbKey("Escape", false))
            app.Dispatch(WbKey("Ctrl+K", false))
            app.Dispatch(WbText("close the book", false))
            app.Dispatch(WbKey("Enter", false))
            Expect.equal app.Model.Books.Length 0 "the book is closed by its command"
            app.Dispatch(WbKey("Ctrl+K", false))
            app.Dispatch(WbText("table", false))
            app.Dispatch(WbKey("Enter", false))
            Expect.isTrue app.Model.Palette.IsNone "no book: the table commands cannot be done, Enter only closes"
        testCase "Ctrl+Z and Ctrl+Y are commands of the list; while a cell is written they are not the commands'" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            Expect.equal (Commands.resolve Workbench.commands app.Model "Ctrl+Z") (Some (InBook("p3", Undo))) "undo of the book on show"
            Expect.equal (Commands.resolve Workbench.commands (Workbench.init Workspace.demo) "Ctrl+Z") None "no book, no undo"
            Expect.isTrue ((Commands.resolve Workbench.commands app.Model "Ctrl+K").IsSome) "the palette is always there"
        testCase "rename: the caret moves and the selection extends as in any line of text; a paste goes in at the caret; a press in the field puts the caret there" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            app.Dispatch(WbKey("F2", true))
            app.Dispatch(WbKey("End", true))
            Expect.equal (app.Model.Renaming |> Option.map (fun r -> r.Buf.Caret, r.Selected)) (Some (8, false)) "End leaves the selection and goes to the end"
            app.Dispatch(WbKey("Left", true))
            app.Dispatch(WbKey("Left", true))
            app.Dispatch(WbKey("Left", true))
            typeIn app "x"
            Expect.equal (app.Model.Renaming |> Option.map (fun r -> r.Text)) (Some "Acme xLtd") "a character goes in at the caret"
            app.Dispatch(WbKey("Ctrl+Backspace", true))
            Expect.equal (app.Model.Renaming |> Option.map (fun r -> r.Text)) (Some "Acme Ltd") "Ctrl+Backspace takes the word before the caret, the x"
            app.Dispatch(WbPaste "Co. ")
            Expect.equal (app.Model.Renaming |> Option.map (fun r -> r.Text)) (Some "Acme Co. Ltd") "a paste goes in at the caret"
            app.Dispatch(NameCaret(0, false))
            app.Dispatch(NameCaret(4, true))
            Expect.equal (Workbench.clipboardText app.Model) (Some "Acme") "a drag selects, a copy gives it"
            app.Dispatch(WbKey("Escape", true))
            Expect.equal app.Model.Renaming None "Escape leaves the name as it was"
        testCase "rename: F2 in the explorer, type, Enter; the tab follows; a neighbour's name is made unique; Escape leaves the name" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            app.Dispatch(WbKey("F2", true))
            Expect.equal app.Model.Renaming (Some { Target = "p3"; Buf = TextBuf.selectedAll "Acme Ltd" }) "the name is in the field, all of it selected"
            Expect.equal app.State.Focus (Some "wb/name") "and the field has the focus"
            typeIn app "Acme Limited"
            Expect.equal app.Model.Renaming (Some { Target = "p3"; Buf = TextBuf.create "Acme Limited" }) "the first character replaced the name, the others follow it"
            app.Dispatch(WbKey("Backspace", true))
            typeIn app "d"
            app.Dispatch(WbKey("Enter", true))
            Expect.equal app.Model.Renaming None "over"
            Expect.equal (entryNames app "g1") [ "Acme GmbH"; "Acme Limited"; "Acme Inc" ] "renamed in its place"
            Expect.equal (tabsOf app wide) [ "Acme Limited" ] "the tab has the new name"
            app.Dispatch(BeginRename)
            app.Dispatch(WbKey("Backspace", true))
            Expect.equal (app.Model.Renaming |> Option.map (fun r -> r.Text)) (Some "") "Backspace takes all of a selected name away"
            typeIn app "Acme Inc"
            app.Dispatch(WbKey("Enter", true))
            Expect.equal (entryNames app "g1") [ "Acme GmbH"; "Acme Inc 2"; "Acme Inc" ] "a name of a neighbour"
            app.Dispatch(BeginRename)
            typeIn app "x"
            app.Dispatch(WbKey("Escape", true))
            Expect.equal (entryNames app "g1") [ "Acme GmbH"; "Acme Inc 2"; "Acme Inc" ] "Escape leaves it"
            Expect.equal app.State.Focus (Some "wb/tree/p3") "and the focus is back on the row"
        testCase "Space and Enter are the name's while it is typed: they come through the toolkit, which does not press the field with them" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            app.Dispatch(BeginRename)
            let press (key: string) = Hit.Dispatcher().Handle(app.Build(0.0f, wide), KeyDown key) |> ignore
            app.Dispatch(WbText("A", true))
            press " "
            app.Dispatch(WbText("B", true))
            Expect.equal (app.Model.Renaming |> Option.map (fun r -> r.Text)) (Some "A B") "the space is in the name"
            press "Enter"
            Expect.equal app.Model.Renaming None "Enter ends it"
            Expect.equal (entryNames app "g1") [ "Acme GmbH"; "A B"; "Acme Inc" ] "and the entry has the name"
        testCase "text is what the platform typed: an umlaut or an AltGr character goes into the name as it is, a control character does not, and nothing is typed without a name" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            app.Dispatch(WbText("x", true))
            Expect.equal app.Model.Renaming None "no name is typed: the explorer takes no text"
            app.Dispatch(BeginRename)
            app.Dispatch(WbText("Z", true))
            app.Dispatch(WbText("ü", true))
            app.Dispatch(WbText("@", true))
            app.Dispatch(WbText("\n", true))
            Expect.equal (app.Model.Renaming |> Option.map (fun r -> r.Text, r.Selected)) (Some("Zü@", false)) "the first replaced the name, the others follow, a line feed is not text"
            app.Dispatch(WbKey("Enter", true))
            Expect.equal (entryNames app "g1") [ "Acme GmbH"; "Zü@"; "Acme Inc" ] "kept"
        testCase "while a name is typed the keys are the name's: they do not reach the ledger, and another row commits it" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            let selected = app.Model.Books.Head.Ledger.Main.Selected
            app.Dispatch(BeginRename)
            app.Dispatch(WbKey("Down", false))
            Expect.equal app.Model.Books.Head.Ledger.Main.Selected selected "the table did not move"
            typeIn app "Ltd!"
            app.Dispatch(Pick "p4")
            Expect.equal (entryNames app "g1") [ "Acme GmbH"; "Ltd!"; "Acme Inc" ] "choosing another row applied the name"
            Expect.equal app.Model.Renaming None "over"
            Expect.equal app.Model.Active "p4" "and the other project is open"
        testCase "new project and new group: in the group that is selected, or beside the project, selected, and waiting for a name" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            app.Dispatch(AddProject)
            Expect.equal (entryNames app "g1") [ "Acme GmbH"; "Acme Ltd"; "Acme Inc"; "New project" ] "beside the project, at the end of its group"
            Expect.equal app.Model.Renaming (Some { Target = "p7"; Buf = TextBuf.selectedAll "New project" }) "its name is asked for: the first character typed replaces the one it has"
            Expect.equal (openBooks app) [ "p3"; "p7" ] "its book is open"
            Expect.equal app.Model.Active "p7" "and on show"
            app.Dispatch(AddGroup)
            Expect.equal (entryNames app "g1").Length 4 "nothing is added while a name is typed"
            app.Dispatch(WbKey("Enter", true))
            app.Dispatch(Pick "g5")
            app.Dispatch(AddGroup)
            Expect.equal (entryNames app "g5") [ "Acme GmbH, closed year"; "New group" ] "in the group that is selected"
            app.Dispatch(WbKey("Escape", true))
            Expect.isTrue (isOpenGroup app "g5") "the group it is in is open, so that the new entry is seen"
            Expect.equal app.Model.Selected "g8" "and it is selected"
            app.Dispatch(Pick "")
            Expect.equal app.Model.Selected "g8" "a row that is not there selects nothing"
        testCase "delete asks first: Cancel and Escape leave everything, a second Delete or the button takes the entry and what is in it, and the books of those" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p2")
            app.Dispatch(Pick "p3")
            app.Dispatch(Pick "p6")
            app.Dispatch(Pick "g1")
            app.Dispatch(WbKey("Delete", true))
            Expect.equal app.Model.Deleting "g1" "it asks"
            Expect.equal app.State.Focus (Some "wb/confirm/cancel") "with the safe button focused"
            let said = nodesOf app wide |> Array.find (fun s -> s.Id = "wb/confirm")
            Expect.stringContains said.Name "Acme Holding" "it says which"
            Expect.equal (rowsOf app wide).Length 6 "nothing has gone"
            app.Dispatch(WbKey("Escape", true))
            Expect.equal app.Model.Deleting "" "Escape"
            app.Dispatch(AskDelete)
            app.Dispatch(CancelDelete)
            Expect.equal (rowsOf app wide).Length 6 "Cancel"
            app.Dispatch(WbKey("Delete", true))
            app.Dispatch(WbKey("Delete", true))
            Expect.equal (rowsOf app wide) [ "Archive"; "Acme GmbH, closed year" ] "the holding and its three companies went"
            Expect.equal (openBooks app) [ "p6" ] "and the books of the companies that were open"
            Expect.equal app.Model.Active "p6" "the one that is left is on show"
            Expect.equal app.Model.Selected "" "nothing is selected"
            Expect.equal app.Model.Deleting "" "the question is over"
        testCase "move up and down, into the group above, out of its group; each tool says whether it can" <| fun () ->
            let app = newApp ()
            Expect.isFalse (Workbench.canUp app.Model || Workbench.canDown app.Model || Workbench.canIndent app.Model || Workbench.canOutdent app.Model) "nothing selected, nothing to do"
            app.Dispatch(Pick "p3")
            Expect.isTrue (Workbench.canUp app.Model && Workbench.canDown app.Model && Workbench.canOutdent app.Model) "a company in the middle"
            Expect.isFalse (Workbench.canIndent app.Model) "its neighbour above is a company, not a group"
            app.Dispatch(MoveUp)
            Expect.equal (entryNames app "g1") [ "Acme Ltd"; "Acme GmbH"; "Acme Inc" ] "up"
            Expect.isFalse (Workbench.canUp app.Model) "at the top"
            app.Dispatch(MoveUp)
            Expect.equal (entryNames app "g1") [ "Acme Ltd"; "Acme GmbH"; "Acme Inc" ] "and no further"
            app.Dispatch(MoveDown)
            app.Dispatch(MoveDown)
            Expect.equal (entryNames app "g1") [ "Acme GmbH"; "Acme Inc"; "Acme Ltd" ] "down, twice"
            app.Dispatch(Outdent)
            Expect.equal (entryNames app "") [ "Acme Holding"; "Archive"; "Acme Ltd" ] "out of the holding, to the top level, at its end"
            Expect.isTrue (Workbench.canIndent app.Model) "the archive is above it now"
            app.Dispatch(Indent)
            Expect.equal (entryNames app "g5") [ "Acme GmbH, closed year"; "Acme Ltd" ] "into the archive"
            Expect.equal app.Model.Selected "p3" "still selected"
            Expect.equal (rowsOf app wide).Length 6 "and seen: the archive is open"
            Expect.equal (openBooks app) [ "p3" ] "its book was not touched"
            app.Dispatch(Pick "g5")
            Expect.isTrue (Workbench.canUp app.Model) "a group moves too"
            app.Dispatch(Indent)
            Expect.equal (entryNames app "g1") [ "Acme GmbH"; "Acme Inc"; "Archive" ] "the archive went into the holding"
        testCase "a key that is for the ledger reaches the book on show, and one in the explorer does not" <| fun () ->
            let app = newApp ()
            app.Dispatch(Pick "p3")
            let before = app.Model.Books.Head.Ledger.Main.Selected
            app.Dispatch(WbKey("Down", true))
            Expect.equal app.Model.Books.Head.Ledger.Main.Selected before "in the explorer: the table did not move"
            app.Dispatch(WbKey("Down", false))
            Expect.notEqual app.Model.Books.Head.Ledger.Main.Selected before "elsewhere: it moved"
            // Shift is held in the window and the book that is keyed knows it
            app.Dispatch(Gui(UiMsg.Shift true))
            app.Dispatch(WbKey("Space", false))
            Expect.isTrue app.Model.Shift "the workbench knows that Shift is held"
        testCase "a click on a row of the tree opens its book, a click on a tool does its work, and a click on the mark of a group folds it" <| fun () ->
            let app = newApp ()
            click app wide "wb/tree/p3"
            Expect.equal (openBooks app) [ "p3" ] "the row"
            click app wide "wb/tools/rename"
            Expect.isTrue app.Model.Renaming.IsSome "the tool"
            app.Dispatch(WbKey("Escape", true))
            click app wide "wb/tree/g1/toggle"
            Expect.equal (rowsOf app wide).Length 3 "the mark"
            click app wide "wb/books/close/p3"
            Expect.equal (openBooks app) [] "the close mark of the tab"
        testCase "the tools say what they can do: with nothing selected only the two that make something are on" <| fun () ->
            let app = newApp ()
            let tool (id: string) = nodesOf app wide |> Array.find (fun s -> s.Id = "wb/tools/" + id || s.Id = "wb/order/" + id)
            Expect.equal ([ "project"; "group"; "rename"; "delete"; "up"; "down"; "indent"; "outdent" ] |> List.map (fun t -> (tool t).Disabled))
                         [ false; false; true; true; true; true; true; true ] "nothing selected"
            app.Dispatch(Pick "p2")
            Expect.equal ([ "project"; "group"; "rename"; "delete"; "up"; "down"; "indent"; "outdent" ] |> List.map (fun t -> (tool t).Disabled))
                         [ false; false; false; false; true; false; true; false ] "the first company: it cannot go up, and no group is above it"
            app.Dispatch(BeginRename)
            Expect.isTrue ([ "project"; "group"; "rename"; "delete"; "up"; "down"; "indent"; "outdent" ] |> List.forall (fun t -> (tool t).Disabled)) "while a name is typed every tool is off: the name is what is being done"
        testCase "a compact window shows the tree or the book: a tap on a project leads to its book, and the way back is a button" <| fun () ->
            let app = newApp ()
            Expect.isTrue (Shell.isCompact phone) "the window is compact"
            let tree = nodesOf app phone
            Expect.isTrue (tree |> Array.exists (fun s -> s.Role = Role.Tree)) "the tree"
            Expect.isFalse (tree |> Array.exists (fun s -> s.Role = Role.Grid)) "and no ledger"
            Expect.isTrue (tree |> Array.exists (fun s -> s.Id = "shell/menu")) "with the menu button of the compact shell"
            app.Dispatch(Pick "p3")
            let book = nodesOf app phone
            Expect.isTrue (book |> Array.exists (fun s -> s.Role = Role.Grid)) "the ledger"
            Expect.isFalse (book |> Array.exists (fun s -> s.Role = Role.Tree)) "and no tree"
            Expect.isTrue (book |> Array.exists (fun s -> s.Name = "Back to the projects")) "the way back"
            Expect.equal (app.Model.Books.Head.Ledger.Viewport) (Workbench.bookSize (Workbench.themeFor phone) phone) "held in the width of the window"
            app.Dispatch(Browse true)
            Expect.isTrue (nodesOf app phone |> Array.exists (fun s -> s.Role = Role.Tree)) "back at the tree"
            Expect.equal (openBooks app) [ "p3" ] "the book is still open"
            app.Dispatch(AddGroup)
            Expect.isTrue (nodesOf app phone |> Array.exists (fun s -> s.Id = "wb/name")) "a name is typed in the tree, which is what is on show"
        testCase "on a phone the tools are as large as a finger: the touch theme" <| fun () ->
            let theme = Workbench.themeFor phone
            Expect.equal theme.Target 44.0f "44"
            Expect.equal (Workbench.themeFor wide).Target 24.0f "a window with a pointer keeps 24"
            let app = newApp ()
            let rect id = (SemanticTree.collect (Resolve.resolve TextEngine.approximate 10000.0f (app.Build(0.0f, phone))) |> Array.find (fun n -> n.Info.Id = id)).Bounds
            Expect.isTrue ((rect "wb/tools/project").W >= 44.0f && (rect "wb/tools/project").H >= 44.0f) "a tool"
    ]

// ── the saved plan ──────────────────────────────────────────────

let private sources (m: Model) (cells: (int * int) list) : string list = [ for (a, p) in cells -> Planning.source m.G a p ]

let persistence =
    testList "The saved plan" [
        testCase "the steps are written and read back, amounts to the last digit, texts with every kind of character" <| fun () ->
            let ops =
                [ WriteCells("x = \"1\"\n", [ (0, 1, "=Actual*1.1"); (2, 3, "ü€😀 \\ \"q\""); (4, 5, "") ])
                  CorrectLine("INV-100003 Actual = 0.07", 3, 0.07)
                  CorrectLine("big", 9, 123456789.12)
                  UncorrectLine("back", 3); UndoStep; RedoStep ]
            Expect.equal (PlanLog.decode (PlanLog.encode ops)) (Ok ops) "round trip"
            Expect.equal (PlanLog.decode (PlanLog.encode [])) (Ok []) "no step"
        testCase "a text that is no plan, another kind of document, a newer version, a step that is none and a cell that is not one are refused with a reason" <| fun () ->
            let why r = (match r with Error e -> e | Ok _ -> "")
            Expect.stringContains (why (PlanLog.decode "garbage")) "not JSON" "garbage"
            Expect.stringContains (why (PlanLog.decode (FSharp.Wasm.Store.Envelope.wrap "saas.workspace" 1 FSharp.Wasm.Data.JNull))) "not a accounting.plan" "kind"
            Expect.stringContains (why (PlanLog.decode (FSharp.Wasm.Store.Envelope.wrap "accounting.plan" 9 FSharp.Wasm.Data.JNull))) "version 9" "version"
            let steps (j: string) = FSharp.Wasm.Store.Envelope.wrap "accounting.plan" 1 (FSharp.Wasm.Data.Json.parse ("{\"steps\":" + j + "}") |> Result.defaultValue FSharp.Wasm.Data.JNull)
            Expect.stringContains (why (PlanLog.decode (steps "[{\"op\":\"burn\"}]"))) "step 1: a step that is no burn" "an op"
            Expect.stringContains (why (PlanLog.decode (steps "[{\"op\":\"undo\"},{\"op\":\"write\",\"cells\":[[1,2]]}]"))) "step 2: a cell is" "a cell"
        testCase "every step is logged as it is taken, the newest first; a step that the graph did not take is not logged" <| fun () ->
            let m0 = planModel ()
            Expect.equal m0.Log [] "none at first"
            let m = m0 |> put 0 0 "900" |> put 1 1 "=Actual*2" |> send [ Key "Undo"; Key "Redo" ]
            Expect.equal (m.Log |> List.length) 4 "two writes, an undo, a redo"
            Expect.equal (m.Log |> List.rev |> List.map (fun op -> match op with WriteCells _ -> "write" | UndoStep -> "undo" | RedoStep -> "redo" | _ -> "?")) [ "write"; "write"; "undo"; "redo" ] "in order"
            Expect.equal m.Steps (Planning.tape m.G).Length "the stamp of the autosave is the length of the tape"
            let same = m |> put 0 0 "900"
            Expect.equal same.Log.Length 4 "the cell holds it already: no step, nothing logged"
        testCase "a saved plan opened on a fresh plan gives the same cells, totals, tape and undo; a block, a range and a correction included" <| fun () ->
            let m0 = planModel ()
            let r = runOfCells m0 0 2
            let c = placeOf m0.Cube.ColTree m0.Cols 0
            let a1, a2 = fst (Model.Plan.leafAt m0 r c |> Option.get), fst (Model.Plan.leafAt m0 (r + 1) c |> Option.get)
            let worked =
                m0 |> put a1 0 "100" |> put a2 0 "=Actual+5"
                   |> send [ Pasted "7" ]                                   // one value over the cell that is selected
                   |> correctTo 3 "4321.5"
                   |> send [ Key "Undo" ]                                    // the correction is taken back
                   |> put a1 1 "=A1*2"
            let text = PlanLog.encode (List.rev worked.Log)
            let fresh = planModel ()
            let restored = fresh |> send [ Restore text ]
            Expect.equal restored.Notice "" "nothing to tell"
            Expect.equal (sources restored [ (a1, 0); (a2, 0); (a1, 1) ]) (sources worked [ (a1, 0); (a2, 0); (a1, 1) ]) "the cells"
            Expect.equal (Cube.value restored.Cube 1 0 0, Cube.value restored.Cube 0 0 0) (Cube.value worked.Cube 1 0 0, Cube.value worked.Cube 0 0 0) "the totals, of the budget and of what was booked"
            Expect.equal (restored.Steps, restored.Log.Length) (worked.Steps, worked.Log.Length) "the same tape and the same log"
            Expect.equal (Planning.tape restored.G |> Array.map (fun e -> e.Label)) (Planning.tape worked.G |> Array.map (fun e -> e.Label)) "the tape names the same steps"
            let undone = restored |> send [ Key "Undo" ]
            Expect.equal (Planning.source undone.G a1 1) "" "and the last step can be taken back: the undo came with it"
        testCase "what cannot be opened is told in the status line and changes nothing: a text that is no plan, a plan of another ledger, a plan when a step has been taken" <| fun () ->
            let fresh = planModel ()
            let bad = fresh |> send [ Restore "not a plan" ]
            Expect.stringContains bad.Notice "could not be read" "garbage"
            Expect.equal (bad.Log, bad.Steps) ([], 0) "no step"
            let other = fresh |> send [ Restore (PlanLog.encode [ WriteCells("x", [ (999999, 0, "1") ]) ]) ]
            Expect.stringContains other.Notice "another ledger" "a cell that this ledger has not"
            Expect.equal other.Steps 0 "and nothing was replayed"
            let line = fresh |> send [ Restore (PlanLog.encode [ CorrectLine("x", 99999999, 1.0) ]) ]
            Expect.stringContains line.Notice "another ledger" "a line that this ledger has not"
            let busy = planModel () |> put 0 0 "1"
            let late = busy |> send [ Restore (PlanLog.encode [ WriteCells("x", [ (0, 1, "2") ]) ]) ]
            Expect.stringContains late.Notice "not opened" "a step was taken while it loaded"
            Expect.equal (Planning.source late.G 0 1) "" "what was typed is not thrown away, and the plan is not mixed"
        testCase "saved to files and opened again: the plan of a desktop is a file, written by the autosave and read by a fresh model" <| fun () ->
            let dir = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "accounting-plan-" + System.Guid.NewGuid().ToString("N"))
            try
                let store = FSharp.Wasm.Store.Store.prefixed "accounting/" (FSharp.Wasm.Store.Files.FileStore.create dir)
                let worked = planModel () |> put 0 0 "250" |> put 1 2 "=Budget+1"
                let saver = FSharp.Wasm.Store.Autosaver(store, "plan", 100.0, 1000.0, 0)
                saver.Observe(worked.Steps, 0.0, fun () -> PlanLog.encode (List.rev worked.Log))
                saver.Observe(worked.Steps, 500.0, fun () -> PlanLog.encode (List.rev worked.Log))
                Expect.equal (saver.State, saver.Writes) (FSharp.Wasm.Store.Saved, 1) "written"
                let loaded = ref None
                store.Load "plan" (fun r -> loaded.Value <- Some r)
                match loaded.Value with
                | Some(Ok(Some text)) ->
                    let reopened = planModel () |> send [ Restore text ]
                    Expect.equal (sources reopened [ (0, 0); (1, 2) ]) [ "250"; "=Budget+1" ] "the cells came back from the file"
                | other -> failwithf "nothing was saved: %A" other
            finally (if System.IO.Directory.Exists dir then System.IO.Directory.Delete(dir, true))
    ]

// ── what the hosts keep: the page and the workbench over a store ───────────

let private storeAnswer (run: (Result<'a, string> -> unit) -> unit) : Result<'a, string> =
    let box : Result<'a, string> option ref = ref None
    run (fun r -> box.Value <- Some r)
    match box.Value with Some r -> r | None -> Error "no answer"

/// A moment later, `n` times: the keepers are told the time on every frame.
let private later = ref 0.0
let private settle (frame: float -> unit) : unit =
    for _ in 1 .. 4 do
        later.Value <- later.Value + 500.0
        frame later.Value

let private ledgerOf (app: WorkbenchApp) (id: string) : Model = (Workbench.book app.Model id).Value.Ledger

/// Write into a cell of the Budget table of a book, as a person does: the book shows every leaf of the Budget measure, the cell is selected, the text typed and kept.
let private writeIn (app: WorkbenchApp) (id: string) (account: int) (period: int) (text: string) : unit =
    let m = ledgerOf app id
    app.Dispatch(InBook(id, GridState("pivot", { m.Main with Selected = Some(placeOf m.Cube.RowTree m.Rows account, placeOf m.Cube.ColTree m.Cols period); Anchor = None })))
    app.Dispatch(InBook(id, BeginEdit(Some text)))
    app.Dispatch(InBook(id, CommitEdit))

let private showBudget (app: WorkbenchApp) (id: string) : unit =
    app.Dispatch(InBook(id, Fold true))
    app.Dispatch(InBook(id, SetMeasure 1))

/// The workbench of a person, kept through `store` and taken again by a fresh one: the tree, the books that are open and the plan of each.  Run over memory and over a directory of files.
let private workbenchRoundTrip (store: FSharp.Wasm.Store.Store) : unit =
        let app1 = newApp ()
        let keep1 = Keep.WorkbenchKeeper(store, app1)
        keep1.Open()
        app1.Dispatch(Pick "p3"); app1.Dispatch(Pick "p4")
        showBudget app1 "p3"; showBudget app1 "p4"
        writeIn app1 "p3" 0 0 "111"
        writeIn app1 "p4" 1 1 "=Actual*3"
        app1.Dispatch(AddProject)
        app1.Dispatch(NameText "Zeta"); app1.Dispatch(CommitRename)
        settle keep1.Frame
        let zeta = app1.Model.Space.Entries |> List.find (fun e -> e.Name = "Zeta")
        app1.Dispatch(CloseBook "p4")
        settle keep1.Frame
        let keys = storeAnswer (store.Keys "") |> Result.map Set.ofList
        Expect.equal keys (Ok(set [ "workbench"; "plan/p3"; "plan/p4" ])) "the arrangement, and a plan for each book that was written to (the new project's plan is empty and is not written)"
        let app2 = newApp ()
        let keep2 = Keep.WorkbenchKeeper(store, app2)
        keep2.Open()
        settle keep2.Frame
        Expect.equal app2.Model.Space app1.Model.Space "the tree, with the new project and its name"
        Expect.equal (app2.Model.Books |> List.map (fun b -> b.Project)) (app1.Model.Books |> List.map (fun b -> b.Project)) "the same books open, in the same order"
        Expect.equal (app2.Model.Active, app2.Model.Selected) (app1.Model.Active, app1.Model.Selected) "the same one on show and selected"
        Expect.equal (Planning.source (ledgerOf app2 "p3").G 0 0) "111" "the plan of the book that is open"
        Expect.equal keep2.Writes 0 "taking it all up is no change: nothing is written"
        app2.Dispatch(Pick "p4")
        settle keep2.Frame
        Expect.equal (Planning.source (ledgerOf app2 "p4").G 1 1) "=Actual*3" "the plan of a book that was closed comes back when it is opened again"

let keeping =
    testList "What the hosts keep" [
        testCase "an arrangement is written and read back; a text that would make the workbench inconsistent is refused with the reason" <| fun () ->
            let a = { Space = small; Opened = [ "g1" ]; Books = [ "p3"; "p4" ]; Active = "p4"; Selected = "p3" }
            Expect.equal (Arrangement.decode (Arrangement.encode a)) (Ok a) "round trip"
            let why (r: Result<Arrangement, string>) = (match r with Error e -> e | Ok _ -> "")
            let with' (entries: Entry list) = Arrangement.encode { a with Space = { small with Entries = entries } }
            let e0 = small.Entries.Head
            Expect.stringContains (why (Arrangement.decode (with' (e0 :: e0 :: small.Entries.Tail)))) "used twice" "a repeated id"
            Expect.stringContains (why (Arrangement.decode (with' ({ e0 with Parent = "nowhere" } :: small.Entries.Tail)))) "not there" "a parent that is not there"
            Expect.stringContains (why (Arrangement.decode (with' ({ e0 with Parent = e0.Id } :: small.Entries.Tail)))) "circle" "a group in itself"
            Expect.stringContains (why (Arrangement.decode (with' ({ small.Entries.[1] with Lines = 900000000 } :: e0 :: small.Entries.Tail.Tail)))) "lines" "a ledger of nine hundred million lines"
            Expect.stringContains (why (Arrangement.decode (FSharp.Wasm.Store.Envelope.wrap "accounting.plan" 1 FSharp.Wasm.Data.JNull))) "not a accounting.workbench" "another kind of document"
            let loose = Arrangement.decode (Arrangement.encode { a with Books = [ "p3"; "g1"; "nope" ]; Active = "p4"; Selected = "gone"; Opened = [ "p3"; "g1" ] })
            Expect.equal (loose |> Result.map (fun l -> l.Books, l.Active, l.Selected, l.Opened)) (Ok([ "p3" ], "", "", [ "g1" ])) "what is not there is let go: books of non-projects, an active book that is not open, a selection, a group that is none"
            let high = Arrangement.decode (Arrangement.encode { a with Space = { small with Next = 1 } })
            Expect.isTrue (match high with Ok l -> l.Space.Next > 6 | Error _ -> false) "the next id is past every id that is used"
        testCase "the plan of the page is kept through a store: written while it changes, taken again by a fresh page, and a refused text is kept" <| fun () ->
            let store = FSharp.Wasm.Store.Store.memory ()
            let app1 = App.create TextEngine.approximate 5000 clock noFiles
            let keep1 = Keep.plan store "plan" app1
            keep1.Open()
            app1.Dispatch(Fold true); app1.Dispatch(SetMeasure 1)
            let m = app1.Model
            app1.Dispatch(GridState("pivot", { m.Main with Selected = Some(placeOf m.Cube.RowTree m.Rows 0, placeOf m.Cube.ColTree m.Cols 0); Anchor = None }))
            app1.Dispatch(BeginEdit(Some "321")); app1.Dispatch(CommitEdit)
            settle keep1.Frame
            Expect.equal keep1.Writes 1 "written once"
            let app2 = App.create TextEngine.approximate 5000 clock noFiles
            let keep2 = Keep.plan store "plan" app2
            keep2.Open()
            Expect.equal (Planning.source app2.Model.G 0 0) "321" "the cell is back"
            Expect.equal app2.Model.Logged 1 "and the log"
            settle keep2.Frame
            Expect.equal keep2.Writes 0 "opening is no change"
            storeAnswer (store.Save "plan" "{\"kind\":\"accounting.plan\",\"version\":9,\"body\":{}}") |> ignore
            let app3 = App.create TextEngine.approximate 5000 clock noFiles
            (Keep.plan store "plan" app3).Open()
            Expect.stringContains app3.Model.Notice "kept as plan.refused" "told in the status line"
            Expect.isTrue (storeAnswer (store.Load "plan.refused") |> (fun r -> match r with Ok(Some t) -> t.Contains "9" | _ -> false)) "and kept"
        testCase "the workbench is kept: the tree, the books that are open and the plan of each, taken again by a fresh workbench" <| fun () ->
            workbenchRoundTrip (FSharp.Wasm.Store.Store.memory ())
        testCase "the same through a directory of files: what a desktop keeps" <| fun () ->
            let dir = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "accounting-wb-" + System.Guid.NewGuid().ToString("N"))
            try workbenchRoundTrip (FSharp.Wasm.Store.Store.prefixed "workbench/" (FSharp.Wasm.Store.Files.FileStore.create dir))
            finally (if System.IO.Directory.Exists dir then System.IO.Directory.Delete(dir, true))
        testCase "a project that is deleted takes its saved plan with it, and a saved workbench that cannot be opened is told, kept and not written over" <| fun () ->
            let store = FSharp.Wasm.Store.Store.memory ()
            let app = newApp ()
            let keep = Keep.WorkbenchKeeper(store, app)
            keep.Open()
            app.Dispatch(Pick "p3")
            showBudget app "p3"
            writeIn app "p3" 0 0 "5"
            settle keep.Frame
            Expect.isTrue (match storeAnswer (store.Load "plan/p3") with Ok(Some _) -> true | _ -> false) "the plan is saved"
            app.Dispatch(Pick "p3")
            app.Dispatch(AskDelete); app.Dispatch(ConfirmDelete)
            settle keep.Frame
            Expect.equal (storeAnswer (store.Load "plan/p3")) (Ok None) "and gone with the project"
            Expect.isFalse (app.Model.Space.Entries |> List.exists (fun e -> e.Id = "p3")) "the project is out of the tree"
            storeAnswer (store.Save "workbench" "{\"kind\":\"accounting.workbench\",\"version\":1,\"body\":{\"entries\":[{\"id\":\"a\",\"kind\":\"group\",\"parent\":\"a\"}]}}") |> ignore
            let fresh = newApp ()
            Keep.WorkbenchKeeper(store, fresh).Open()
            Expect.stringContains fresh.Model.Notice "circle" "told, with the reason"
            Expect.stringContains fresh.Model.Notice "workbench.refused" "and where the text is"
            Expect.equal fresh.Model.Space small "the workbench it started with is what it shows"
    ]

// ── the desktop host: the workbench as a program under .NET, over files ─────

/// What a person does to write a plan cell into the book of Acme Ltd: open it from the tree, the Budget measure and every row by the palette, a click into the ledger, the keys to the first cell
/// and down to a leaf, the text, Enter.  (The places are those of a window of 1280 by 800.)
let private desktopWork =
    String.concat "\n"
        [ "size 1280 800"; "click 322 157"
          "chord Ctrl+K"; "type measure budget"; "key Enter"; "chord Ctrl+K"; "type open every"; "key Enter"
          "click 1000 420" ]
    + String.concat "" [ for _ in 1 .. 12 -> "\nkey ArrowUp" ] + String.concat "" [ for _ in 1 .. 12 -> "\nkey ArrowLeft" ]
    + String.concat "" [ for _ in 1 .. 3 -> "\nkey ArrowDown" ] + String.concat "" [ for _ in 1 .. 3 -> "\nkey ArrowRight" ]
    + "\ntype 900\nkey Enter\nwait 1200"

let desktop =
    testList "The desktop host" [
        testCase "a script is read step by step, and what is not a step is refused with its line" <| fun () ->
            Expect.equal (Accounting.Desktop.Script.parse "# a comment\n\nsize 800 600\nclick 1.5 2\nkey space\nkey Enter\ntype Acme Ltd\nchord Ctrl+K\nwait 250\nshot a.png")
                (Ok [ Accounting.Desktop.Size(800, 600); Accounting.Desktop.Click(1.5f, 2.0f); Accounting.Desktop.Key " "; Accounting.Desktop.Key "Enter"; Accounting.Desktop.Type "Acme Ltd"
                      Accounting.Desktop.Chord "Ctrl+K"; Accounting.Desktop.Wait 250.0; Accounting.Desktop.Shot "a.png" ]) "every kind of step"
            let why (t: string) = (match Accounting.Desktop.Script.parse t with Error e -> e | Ok _ -> "")
            Expect.stringContains (why "size 1") "line 1" "a size without a height"
            Expect.stringContains (why "key Enter\nfly away") "line 2: a step that is no fly" "an unknown step"
        testCase "the workbench works through a script, keeps what was done in files, and a fresh session opens it again" <| fun () ->
            let dir = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "accounting-desktop-" + System.Guid.NewGuid().ToString("N"))
            try
                let fonts = FSharp.Graphics.Host.FontLocator.loadDefault ()
                let painter = FSharp.Graphics.Host.Painter fonts
                let session (script: string) =
                    let clock = Accounting.Desktop.ManualClock()
                    let s = Accounting.Desktop.Session(fonts, FSharp.Wasm.Store.Files.FileStore.create dir, small, { Read = (fun () -> ""); Write = ignore }, (fun () -> clock.Now))
                    s.Open()
                    (match Accounting.Desktop.Script.parse script with Ok steps -> Accounting.Desktop.Script.run s clock painter steps | Error e -> failwith e)
                    s.Leave()
                    s
                let first = session desktopWork
                let book (s: Accounting.Desktop.Session) = (Workbench.book s.App.Model s.App.Model.Active).Value.Ledger
                Expect.equal first.App.Model.Active "p3" "the book of Acme Ltd is on show"
                Expect.equal (Planning.count (book first).G, (book first).Logged) (1, 1) "one cell of the plan was written"
                Expect.isTrue (first.Writes >= 2) "the arrangement and the plan were written"
                let files = System.IO.Directory.GetFiles dir |> Array.map System.IO.Path.GetFileName |> Array.sort
                Expect.equal files [| "plan%2Fp3.doc"; "workbench.doc" |] "one file for each document, a key that is no path made into a name"
                let second = session "size 1280 800\nwait 300"
                Expect.equal (second.App.Model.Active, second.App.Model.Books |> List.map (fun b -> b.Project)) ("p3", [ "p3" ]) "the same book is open and on show"
                Expect.equal (Planning.count (book second).G, (book second).Logged) (1, 1) "with its plan"
                Expect.equal second.Writes 0 "and opening it wrote nothing"
                let struct (buf, len) = second.Frame()
                let png = painter.Png(1280, 800, buf, len)
                Expect.equal (png |> Array.take 8) [| 0x89uy; 0x50uy; 0x4Euy; 0x47uy; 0x0Duy; 0x0Auy; 0x1Auy; 0x0Auy |] "a frame can be seen as a PNG without a window"
            finally (if System.IO.Directory.Exists dir then System.IO.Directory.Delete(dir, true))
    ]

let coreHost =
    testList "Host over the one Elmish loop" [
        testCase "the page as a core program: the host takes the same steps as Model.update, and what Init made is its model" <| fun () ->
            let host = App.create TextEngine.approximate lines clock noFiles
            let msgs = [ Resize(Vec2.create 900.0f 700.0f) ]
            Expect.equal host.Model.Viewport (init ()).Viewport "the model of Init"
            msgs |> List.iter host.Dispatch
            Expect.equal host.Model.Viewport (send msgs (init ())).Viewport "the model after the same messages"
            Expect.equal host.Version 1 "one message, counted"
    ]

// ── the journal as a file: written, read, opened in the place of the made-up ledger ──

/// A small ledger of another company: two classes, semicolons and decimal commas, German dates, no cost centre on the last line.
let private foreign =
    "Account;Cost centre;Date;Amount;Budget\r\n"
    + "Income:Sales:400 Goods;North:Kiel;31.01.2030;1000,50;900\r\n"
    + "Spend:Rent:620 Office;North:Kiel;01.02.2030;-200;-210,25\r\n"
    + "Spend:Rent:610 Yard;South:Ulm;2031-03-05;-50;\r\n"
    + "\"Income:Sales:400 Goods\";;2031-12-31;10;0\r\n"

let private read (text: string) : Journal =
    match JournalFile.read text with
    | Ok journal -> journal
    | Error why -> failwith why

let private refused (text: string) : string =
    match JournalFile.read text with
    | Ok _ -> failwith ("read: " + text)
    | Error why -> why

/// Every number of the four tables with every node, as its labels and its value: what a ledger shows, whatever order its groups come in.
let private shown (journal: Journal) : (string * float) list =
    let facts = journal.Facts
    let path (tree: Hierarchy) (n: int) =
        let rec up (n: int) = if n <= 0 then "" else up tree.Nodes.[n].Parent + "/" + tree.Nodes.[n].Label
        up n
    [ for p in Pivots.all do
        let g = Planning.create facts Ledger.formulas
        Planning.turn g p.RowDim p.ColDim
        let cube = g.Cube.Peek
        for r in 0 .. cube.RowTree.Nodes.Length - 1 do
            for c in 0 .. cube.ColTree.Nodes.Length - 1 do
                for measure in 0 .. 1 -> p.Title + path cube.RowTree r + " | " + path cube.ColTree c + " | " + string measure, Cube.value cube measure r c ]
    |> List.sortWith (fun (a, _) (b, _) -> compare a b)

let journalFile =
    testList "Journal file" [
        testCase "a generated ledger written and read is the same ledger: every line, and every total of every table" <| fun () ->
            let made = Ledger.journal 3000 7u
            let back = read (JournalFile.write made)
            Expect.equal back.Facts.Count 3000 "the lines"
            Expect.equal back.Days made.Days "the days"
            Expect.equal back.Facts.Values made.Facts.Values "the amounts, to the bit"
            Expect.equal back.Facts.Dimensions.[Ledger.Accounts].Leaf made.Facts.Dimensions.[Ledger.Accounts].Leaf "the accounts, in the order of their numbers"
            Expect.equal back.Facts.Dimensions.[Ledger.Periods].Leaf made.Facts.Dimensions.[Ledger.Periods].Leaf "the months"
            List.iter2 (fun (k, v) (k2, v2) -> Expect.equal k2 k "the same places"; Expect.approxEqual v2 v 1e-6 k) (shown made) (shown back)
        testCase "semicolons, decimal commas, German dates, a quoted field, and what is left out" <| fun () ->
            let j = read foreign
            let f = j.Facts
            Expect.equal f.Count 4 "lines"
            Expect.equal f.Values.[0] [| 1000.5; -200.0; -50.0; 10.0 |] "booked"
            Expect.equal f.Values.[1] [| 900.0; -210.25; 0.0; 0.0 |] "planned; none is zero"
            Expect.equal [ for i in 0 .. 3 -> Ledger.dateOf f j.Days.[i] i ] [ "2030-01-31"; "2030-02-01"; "2031-03-05"; "2031-12-31" ] "the dates"
            Expect.equal [ for i in 0 .. 3 -> Ledger.leafLabel f Ledger.Centres f.Dimensions.[Ledger.Centres].Leaf.[i] ] [ "Kiel"; "Kiel"; "Ulm"; "Unassigned" ] "the centres"
            Expect.equal (Ledger.years f) [| "2030"; "2031" |] "whole years of months"
            Expect.equal f.Dimensions.[Ledger.Periods].Tree.Leaves 24 "the months of both"
            Expect.equal [ for a in 0 .. 2 -> Ledger.leafLabel f Ledger.Accounts a ] [ "400 Goods"; "610 Yard"; "620 Office" ] "by number"
            Expect.equal (Ledger.revenue f) [| true; false; false |] "income is what is booked positive"
        testCase "what is no journal says why, with the line" <| fun () ->
            Expect.stringContains (refused "") "no lines" "empty"
            Expect.stringContains (refused "a,b\n1,2\n") "names the columns" "another table"
            let head = "account,date,amount\n"
            Expect.stringContains (refused (head + "A:b,2030-02-30,1\n")) "line 2 has no date" "a day that no calendar has"
            Expect.stringContains (refused (head + "A:b,2030-01-01,1\nA:b,2030-01-01,1.000,5\n")) "line 3 has more columns" "a thousands separator that is not in quotes is not read as another amount"
            Expect.stringContains (refused (head + "A:b,2030-01-01,much\n")) "line 2 has no amount" "no number"
            Expect.stringContains (refused (head + "A:b,2030-01-01\n")) "fewer columns" "a short line"
            Expect.stringContains (refused (head + "A,2030-01-01,1\n")) "fewer than 2 levels" "an account with no class"
            Expect.stringContains (refused (head + "A:b,2030-01-01,1\nA:b:c,2030-01-01,1\n")) "accounts under it" "lines on a group"
            Expect.stringContains (refused (head + "A::b,2030-01-01,1\n")) "empty name" "a level with no name"
            Expect.stringContains (refused (head + "A:b,1930-01-01,1\nA:b,2030-01-01,1\n")) "from 1930 to 2030" "a mistyped year"
        testCase "opening a file puts its ledger in the place of the made-up one; one that cannot be read changes nothing but the status line" <| fun () ->
            let m0 = init ()
            let m = m0 |> send [ Resize(Vec2.create 900.0f 600.0f); SetMeasure 1; OpenLedger foreign ]
            Expect.equal m.Facts.Count 4 "its lines"
            Expect.equal (labelsOf m) [ "Total"; "Income"; "Sales"; "Spend"; "Rent" ] "its chart"
            Expect.equal m.Viewport (Vec2.create 900.0f 600.0f) "the page is the size it was"
            Expect.equal (m.Measure, m.Steps, m.Notice) (0, 0, "") "a fresh ledger"
            Expect.notEqual m.Source "" "known by its text"
            Expect.equal (Report.years m.Facts) [| "Both years"; "2030"; "2031" |] "the years that can be chosen"
            let flow = Report.flow m.G.Accounts.Peek 0 0
            Expect.equal flow.Weights.Length 4 "a group of income, a class of costs and its group, and what is left"
            let bad = m0 |> send [ OpenLedger "no journal" ]
            Expect.stringContains bad.Notice "could not be read" "told"
            Expect.equal (bad.Facts.Count, bad.Source) (m0.Facts.Count, "") "as it was"
        testCase "the program asks its host for a file, and hands it one" <| fun () ->
            let m = init () |> send [ OpenLedger foreign ]
            let asked msg = snd (Model.update clock m msg) |> FSharp.Wasm.Elmish.Cmd.asked
            Expect.equal (asked AskLedger) [ FSharp.Wasm.Elmish.AskedCall(Services.OpenFile, ".csv,text/csv") ] "a file"
            match asked SaveLedger with
            | [ FSharp.Wasm.Elmish.AskedCall(service, text) ] ->
                Expect.equal service Services.SaveFile "to be saved"
                Expect.equal (read text).Facts.Values m.Facts.Values "the ledger that is open"
            | other -> failwith (sprintf "%A" other)
            let saved = System.Collections.Generic.List<string * string>()
            let app = App.create TextEngine.approximate 100 clock { Save = (fun name text -> saved.Add((name, text))); Open = (fun _ got -> got foreign) }
            app.Dispatch(AskLedger)
            Expect.equal app.Model.Facts.Count 4 "the host answered"
            app.Dispatch(SaveLedger)
            Expect.equal [ for name, _ in saved -> name ] [ "ledger.csv" ] "the host was handed the file"
        testCase "the plan of an opened ledger is kept under its own key, and the same file brings it back" <| fun () ->
            let store = FSharp.Wasm.Store.Store.memory ()
            let page () =
                let app = App.create TextEngine.approximate 5000 clock noFiles
                let keep = Keep.plan store "plan" app
                keep.Open()
                app, keep
            let write (app: Host<Model, Msg>) (text: string) =
                app.Dispatch(Fold true); app.Dispatch(SetMeasure 1)
                let m = app.Model
                app.Dispatch(GridState("pivot", { m.Main with Selected = Some(placeOf m.Cube.RowTree m.Rows 0, placeOf m.Cube.ColTree m.Cols 0); Anchor = None }))
                app.Dispatch(BeginEdit(Some text)); app.Dispatch(CommitEdit)
            let app, keep = page ()
            write app "321"
            settle keep.Frame
            let made = match storeAnswer (store.Load "plan") with Ok(Some t) -> t | other -> failwith (sprintf "%A" other)
            keep.Leave()
            app.Dispatch(OpenLedger foreign)
            settle keep.Frame
            write app "77"
            settle keep.Frame
            Expect.equal (storeAnswer (store.Load "plan")) (Ok(Some made)) "the plan of the made-up ledger is as it was"
            let again, keepAgain = page ()
            Expect.approxEqual (budget again.Model 0 0) 321.0 1e-9 "the fresh page has the made-up ledger's plan"
            again.Dispatch(OpenLedger foreign)
            settle keepAgain.Frame
            Expect.approxEqual (Cube.leaf again.Model.Cube 1 0 0) 77.0 1e-9 "and the file its own"
    ]

let suites = [ coreHost; ledger; journalFile; workspace; workbench; model; plan; correcting; persistence; keeping; desktop; scene; charts ]
