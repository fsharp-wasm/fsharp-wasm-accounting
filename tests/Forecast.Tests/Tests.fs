module ForecastApp.Tests.Tests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Wasm.Forecast
open Wasmecto
open ForecastApp

let private send (msgs: Msg list) (m: State) = msgs |> List.fold (State.update true) m
let private made (template: string) = State.init 2027 |> send [ PickTemplate template; Create ]
let private sheet (m: State) = m.Sheet.Value
let private labels (m: State) = [ for r in State.rows (sheet m) -> (sheet m).Forecast.Model.Rows.[r].Label ]
let private columns (m: State) = [ for c in State.cols (sheet m) -> (sheet m).Forecast.Layout.Cols.[c].Label ]

/// The message that opens a cell, by the label of its row and its column.
let private openAt (row: string) (col: string) (m: State) : State =
    send [ OpenCell(List.findIndex ((=) row) (labels m), List.findIndex ((=) col) (columns m)) ] m

let private cellText (m: State) = (sheet m).Target.Value.Buf.Text
let private shown (code: string) (key: string) (m: State) =
    let f = (sheet m).Forecast
    Forecast.number f f.Codes.[code] (f.Layout.Cols |> Array.findIndex (fun c -> c.Key = key))

/// Every section open, so that every row can be found by its label.
let private opened (template: string) = made template |> send [ FoldAll false ]

let editing =
    testList "Writing in the forecast" [
        testCase "a driver is written from the month of its column on; typing replaces what stood there; undo and redo go back and forth" <| fun () ->
            let m = opened "products" |> openAt "Rent" "2028"
            Expect.equal (cellText m) "3000" "the month's number, selected whole"
            let set = m |> send [ Typed "4"; Typed ",000"; Key("Enter", false) ]
            Expect.equal (shown "rent" "Y0" set) 36000.0 "the first year stays"
            Expect.equal (shown "rent" "Y1" set) 48000.0 "from the second on"
            Expect.isTrue (sheet set).Target.IsNone "the cell is closed"
            let undone = send [ Undo ] set
            Expect.equal (shown "rent" "Y1" undone) 36000.0 "taken back"
            Expect.equal (shown "rent" "Y1" (send [ Redo ] undone)) 48000.0 "and again"
        testCase "a percent is typed as one" <| fun () ->
            let m = opened "products"
            let row = (sheet m).Forecast.Model.Rows |> Array.find (fun r -> r.Display = Display.Percent && r.Kind = Kind.Driver)
            let at = m |> openAt row.Label "2027"
            let set = at |> send [ EditText "5 %"; Apply ]
            let written = set |> openAt row.Label "2027"
            Expect.equal (cellText written) "5" "five percent"
        testCase "what is no number is not taken, and says so" <| fun () ->
            let m = opened "products" |> openAt "Rent" "2027" |> send [ EditText "a lot"; Apply ]
            Expect.isTrue ((sheet m).Message <> "") "a message"
            Expect.isTrue (sheet m).Target.IsSome "the cell stays open"
            Expect.isTrue (sheet m).Past.IsEmpty "no step"
        testCase "a formula is edited with the names of the rows; an unknown name and a row that reads itself are refused" <| fun () ->
            let m = opened "products" |> openAt "Gross profit" "2027"
            Expect.equal (cellText m) "Revenue - CostOfSales" "the formula"
            for bad, word in [ "Revenue - Nothing", "name"; "GrossProfit + 1", "itself"; "", "formula" ] do
                let refused = send [ EditText bad; Apply ] m
                Expect.isTrue ((sheet refused).Message.Contains word) bad
                Expect.equal (shown "grossprofit" "Y0" refused) (shown "grossprofit" "Y0" m) "nothing changed"
            let halved = send [ EditText "(Revenue - CostOfSales) / 2"; Apply ] m
            Expect.approxEqual (shown "grossprofit" "Y0" halved) (shown "grossprofit" "Y0" m / 2.0) 1e-6 "half"
        testCase "in a scenario a number is the scenario's own" <| fun () ->
            let m = opened "products" |> send [ Scenario 1 ] |> openAt "Rent" "2027" |> send [ EditText "1"; Apply ]
            Expect.equal (shown "rent" "Y0" m) 12.0 "in the scenario"
            Expect.equal (shown "rent" "Y0" (send [ Scenario 0 ] m)) 36000.0 "the base keeps its rent"
        testCase "folding lets go of the opened cell, and a sum says that it is one" <| fun () ->
            let m = opened "products" |> openAt "Operating costs" "2027"
            Expect.equal (sheet m).Target.Value.Writing None "nothing to write"
            Expect.isTrue (sheet (send [ FoldAll true ] m)).Target.IsNone "let go"
    ]

let state =
    testList "Forecast app" [
        testCase "both templates make a sheet whose balance sheet balances" <| fun () ->
            for template in [ "products"; "service" ] do
                Expect.equal (sheet (made template)).Problems.Length 0 (template + ": no problem")
        testCase "a phone starts with the years, without an opening column while no statement with openings is open" <| fun () ->
            Expect.equal (columns (made "products")) [ "2027"; "2028"; "2029" ] "three years"
        testCase "opening the balance sheet brings the opening column" <| fun () ->
            let m = made "products"
            let at = List.findIndex ((=) "Balance sheet") (labels m)
            Expect.equal (columns (send [ ToggleRow at ] m)).Head "Opening" "the opening balances lead"
        testCase "the depth of the time axis folds months into quarters into years" <| fun () ->
            let m = made "service"
            Expect.equal (columns (send [ SetDepth Quarters ] m)).Length 15 "4 quarters and the year, three times"
            Expect.equal (columns (send [ SetDepth Months ] m)).Length 51 "12 months, 4 quarters and the year, three times"
            Expect.equal (columns (send [ SetDepth Months; SetDepth Years ] m)).Length 3 "back to the years"
        testCase "folding every section leaves the headings, and open all shows every row" <| fun () ->
            let m = made "products"
            let all = (sheet m).Forecast.Model.Rows.Length
            Expect.isTrue ((labels (send [ FoldAll true ] m)).Length < 8) "only the top"
            Expect.equal (labels (send [ FoldAll false ] m)).Length all "every row"
        testCase "another scenario has other numbers, and finds its own cash shortfall" <| fun () ->
            let m = send [ Scenario 2 ] (made "products")
            Expect.equal (sheet m).Forecast.Scenario 2 "slow customers"
            Expect.isTrue (sheet m).Shortfall.IsSome "its cash runs out"
        testCase "the name typed on the start page is the company's" <| fun () ->
            let m = State.init 2027 |> send [ NameText "Acme\nTrading"; Create ]
            Expect.equal (sheet m).Forecast.Model.Name "Acme Trading" "one line"
        testCase "every page draws on a phone and on a desk" <| fun () ->
            for size in [ Vec2.create 390.0f 600.0f; Vec2.create 1280.0f 800.0f ] do
                let app = App.create TextEngine.approximate 2027 (fun () -> 0.0)
                app.Build(0.0f, size) |> ignore
                app.Dispatch Create
                for page in [ Table; Values; Checks ] do
                    app.Dispatch(Show page)
                    app.Build(0.0f, size) |> ignore
                Expect.isTrue app.Model.Sheet.IsSome "a sheet"
    ]

let suites = [ state; editing ]
