module ForecastApp.Tests.Tests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Wasm.Forecast
open Wasmecto
open ForecastApp

let private noPorts : App.Ports = { Save = (fun _ _ -> ()); Pick = ignore; Today = fun () -> 0.0 }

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
            let short = (sheet m).Shortfall.Value
            Expect.equal short.First "Jun 2027" "its cash runs out"
            Expect.isTrue (short.Need > 0.0) "and says how much is missing"
        testCase "the charts read the quarters of the rows they name, one line of cash for every scenario" <| fun () ->
            let s = sheet (made "products")
            let chart (choice: Charts.Choice) = Charts.spec s.Forecast s.Budget s.Cash choice
            Expect.equal (chart Charts.Result).Series.Length 3 "revenue, EBITDA, net income"
            Expect.equal (chart Charts.Result).Categories.Length 12 "a quarter each"
            Expect.equal (chart Charts.Scenarios).Series.Length s.Forecast.Model.Scenarios.Length "a line each"
        testCase "the name typed on the start page is the company's" <| fun () ->
            let m = State.init 2027 |> send [ NameText "Acme\nTrading"; Create ]
            Expect.equal (sheet m).Forecast.Model.Name "Acme Trading" "one line"
        testCase "every page draws on a phone and on a desk" <| fun () ->
            for size in [ Vec2.create 390.0f 600.0f; Vec2.create 1280.0f 800.0f ] do
                let app = App.create TextEngine.approximate 2027 (fun () -> 0.0) noPorts
                app.Build(0.0f, size) |> ignore
                app.Dispatch Create
                for page in [ Table; Overview; PlanActual; Checks ] do
                    app.Dispatch(Show page)
                    app.Build(0.0f, size) |> ignore
                Expect.isTrue app.Model.Sheet.IsSome "a sheet"
    ]

/// The set-up page of a row, opened the way a person opens it.
let private setUpRow (row: string) (m: State) = send [ Configure (((sheet m).Forecast.Model.Rows |> Array.find (fun r -> r.Label = row)).Code) ] m
let private rowOf (code: string) (m: State) = (sheet m).Forecast.Model.Rows |> Array.find (fun r -> r.Code = code)
let private refusal (m: State) = snd (sheet m).Refused

let configuring =
    testList "Setting up the forecast" [
        testCase "a row is renamed, and its name in formulas with every formula that reads it" <| fun () ->
            let m = opened "products" |> setUpRow "Rent" |> send [ Commit("label", "Shop rent"); Commit("code", "ShopRent") ]
            Expect.equal (rowOf "ShopRent" m).Label "Shop rent" "both"
            Expect.equal (sheet m).Subject (Some "ShopRent") "still the row that is set up"
            Expect.equal (sheet m).Past.Length 2 "two steps"
            Expect.equal (refusal (send [ Commit("code", "Month") ] m)) "Month is the number of the column." "a word that is taken"
        testCase "a row that is read is not deleted; one that is not is, and undo brings it back" <| fun () ->
            let m = opened "products" |> setUpRow "Units sold" |> send [ RowAction Config.Delete ]
            Expect.isTrue ((refusal m).StartsWith "Still read by") "refused, with the readers"
            let rows = (sheet m).Forecast.Model.Rows.Length
            let added = m |> setUpRow "Rent" |> send [ RowAction Config.AddRow ]
            Expect.equal (sheet added).Subject (Some "NewRow") "the new row is set up"
            Expect.equal (sheet added).Forecast.Model.Rows.Length (rows + 1) "one more"
            let gone = send [ RowAction Config.Delete ] added
            Expect.equal (sheet gone).Forecast.Model.Rows.Length rows "removed"
            Expect.equal (sheet (send [ Undo ] gone)).Forecast.Model.Rows.Length (rows + 1) "and back"
        testCase "a number becomes a formula with what it showed, and the formula is then written" <| fun () ->
            let m = opened "products" |> setUpRow "Rent" |> send [ Commit("kind", "A formula") ]
            Expect.equal (rowOf "Rent" m).Formula "3000" "what it showed"
            let m = send [ Commit("formula", "Marketing * 2") ] m
            Expect.equal (shown "rent" "Y0" m) (2.0 * shown "marketing" "Y0" m) "written"
            Expect.equal (refusal (send [ Commit("formula", "Rent + 1") ] m)) "The formula reads itself. Read the month before with [-1]." "refused"
        testCase "what stands on top is chosen row by row" <| fun () ->
            let m = opened "products" |> setUpRow "Rent" |> send [ Commit("pin", "Yes") ]
            Expect.equal (List.last (sheet m).Pinned) "Rent" "on top"
            Expect.isFalse (List.contains "Rent" (sheet (send [ Commit("pin", "No") ] m)).Pinned) "and off again"
        testCase "the company's time: the first month, the years; a year out of range is refused" <| fun () ->
            let m = made "products" |> send [ Show SetUp; SetSection Config.Company; Commit("month", "Apr"); Commit("years", "5") ]
            Expect.equal (sheet m).Forecast.Layout.Months 60 "five years"
            Expect.equal (sheet m).Forecast.Model.StartMonth 4 "from April"
            Expect.equal (refusal (send [ Commit("year", "12") ] m)) "A year from 1990 to 2100." "refused"
        testCase "a scenario is copied, renamed, and deleted again; the base stays" <| fun () ->
            let m = made "products" |> send [ Show SetUp; SetSection Config.Scenarios ]
            let count = (sheet m).Forecast.Model.Scenarios.Length
            let copied = send [ CopyScenario ] m
            Expect.equal (sheet copied).Forecast.Model.Scenarios.Length (count + 1) "one more"
            Expect.equal (sheet copied).Forecast.Scenario count "looked at"
            let named = send [ Commit("scenario", "New shop") ] copied
            Expect.equal (sheet named).Forecast.Model.Scenarios.[count].Name "New shop" "renamed"
            Expect.equal (sheet (send [ DeleteScenario ] named)).Forecast.Model.Scenarios.Length count "gone"
            Expect.equal (sheet (send [ DeleteScenario ] m)).Forecast.Model.Scenarios.Length count "not the base"
        testCase "every section of the set-up draws, on a phone and on a desk" <| fun () ->
            for size in [ Vec2.create 390.0f 600.0f; Vec2.create 1280.0f 800.0f ] do
                let app = App.create TextEngine.approximate 2027 (fun () -> 0.0) noPorts
                app.Build(0.0f, size) |> ignore
                app.Dispatch Create
                app.Dispatch(Show SetUp)
                app.Build(0.0f, size) |> ignore
                app.Dispatch(Configure "Rent")
                app.Build(0.0f, size) |> ignore
                for section in [ Config.Company; Config.Scenarios ] do
                    app.Dispatch(SetSection section)
                    app.Build(0.0f, size) |> ignore
    ]

let keeping =
    testList "Keeping the forecast" [
        testCase "the download is every row by every month, quarter and year, in numbers; a name that reads as a formula stays a text" <| fun () ->
            let saved = ResizeArray<string * string>()
            let app = App.create TextEngine.approximate 2027 (fun () -> 0.0) { noPorts with Save = fun name text -> saved.Add((name, text)) }
            app.Dispatch Create
            app.Dispatch(Configure "Rent")
            app.Dispatch(Commit("label", "=1+1"))
            app.Dispatch Download
            let name, csv = saved.[0]
            Expect.equal name "forecast-My-company.csv" "named after the company"
            let records = match FSharp.Wasm.Data.Csv.parse csv with Ok r -> r | Error why -> failwith why
            Expect.equal records.Length (app.Model.Sheet.Value.Forecast.Model.Rows.Length + 1) "a line each and the heading"
            Expect.equal records.[0].Length (2 + 36 + 12 + 3 + 1) "opening, months, quarters, years"
            let rent = records |> Array.find (fun r -> r.[1] = "Rent")
            Expect.equal (rent.[0].Trim()) "'=1+1" "not a formula"
            Expect.equal rent.[rent.Length - 1] "36000" "a number without commas"
        testCase "what is kept comes back: the model, the scenario and what stands on top" <| fun () ->
            let m = opened "service" |> send [ Scenario 1 ] |> setUpRow "Rent" |> send [ Commit("pin", "Yes") ]
            match Keep.decode (Keep.encode (sheet m)) with
            | Ok kept ->
                let back = State.init 2027 |> send [ Restore kept ]
                Expect.equal (sheet back).Forecast.Model (sheet m).Forecast.Model "the model"
                Expect.equal (sheet back).Forecast.Scenario 1 "the scenario"
                Expect.equal (sheet back).Pinned (sheet m).Pinned "on top"
            | Error why -> failwith why
            Expect.isTrue (Result.isError (Keep.decode "{}")) "another document is refused"
        testCase "a draft is reviewed and approved; then nothing is changed until it is returned, and the forecast is compared with the budget" <| fun () ->
            let move (m: Cycle.Move) = Advance { Move = m; At = 1798675200000.0; Scenario = "Base" }
            let draft = made "products"
            Expect.isTrue (send [ move Cycle.Approve ] draft |> sheet).Budget.IsNone "a draft is not approved"
            let approved = draft |> send [ move Cycle.Submit; move Cycle.Approve ]
            let budget = (sheet approved).Budget.Value
            Expect.equal (Cycle.stage (sheet approved).Journal) Cycle.Approved "approved"
            let tried = approved |> setUpRow "Rent" |> send [ RowAction Config.Delete ]
            Expect.equal (sheet tried).Forecast.Model (sheet approved).Forecast.Model "locked"
            Expect.isTrue (snd (sheet tried).Refused <> "") "and says why"
            let mine = draft |> send [ Commit("approver", "Yes") ]
            let notMine = { mine with Sheet = Some { (sheet mine) with Approver = false } } |> send [ move Cycle.Submit; move Cycle.Approve ]
            Expect.equal (Cycle.stage (sheet notMine).Journal) Cycle.InReview "only an approver approves"
            let back = approved |> send [ move Cycle.Return ] |> setUpRow "Rent" |> send [ RowAction Config.Delete ]
            Expect.isTrue (obj.ReferenceEquals((sheet back).Budget.Value, budget)) "the budget stays as approved"
            let f = (sheet back).Forecast
            Expect.equal (Cells.against budget f f.Codes.["revenue"] (Layout.yearCol f.Layout 0)) (Some 0.0) "revenue is as budgeted"
            Expect.equal (Cells.signed Display.Money 1234.0) "+1,234" "signed"
            Expect.equal (Cells.signed Display.Percent 0.0) "–" "nothing"
            Expect.equal (sheet (send [ Undo; Undo ] back)).Journal (sheet back).Journal "a step back does not undo a decision"
            match Keep.decode (Keep.encode (sheet back)) with
            | Ok kept ->
                Expect.equal (kept.Budget |> Option.map fst) (Some budget.Model) "the budget is kept"
                Expect.equal (kept.Journal |> List.map (fun e -> e.Move)) [ Cycle.Submit; Cycle.Approve; Cycle.Return ] "and the moves"
            | Error why -> failwith why
        testCase "actuals come in from a file, also into an approved budget, and are set against it month by month" <| fun () ->
            // a file comes after it was asked for, as in a browser
            let asked = ResizeArray<string -> unit>()
            let app = App.create TextEngine.approximate 2027 (fun () -> 0.0) { noPorts with Pick = fun got -> asked.Add got }
            for msg in [ Create; Request Cycle.Submit; Request Cycle.Approve; ImportActuals ] do app.Dispatch msg
            asked.[0] "row,month,value\nRevenue,2027-01,1\nRent,2027-01,9999\n"
            let s = app.Model.Sheet.Value
            Expect.isTrue (s.Message <> "") "a total has no actual of its own: said, and nothing is taken"
            Expect.equal s.Variances.Length 0 "none"
            let good = "row,month,value\nRent,2027-01,9999\n"
            app.Dispatch(Imported good)
            let s = app.Model.Sheet.Value
            let v = s.Variances.[0]
            Expect.equal (v.Month, v.Actual) ("Jan 2027", 9999.0) "read"
            Expect.isTrue (v.Plan <> v.Actual) "against the budget"
            Expect.equal (Cycle.stage s.Journal) Cycle.Approved "still approved"
            app.Dispatch DropActuals
            Expect.equal app.Model.Sheet.Value.Variances.Length 0 "forgotten"
        testCase "the year of the key values is chosen in the settings, and kept" <| fun () ->
            let m = made "products" |> send [ Show SetUp; SetSection Config.Company; Commit("period", "2029") ]
            Expect.equal (sheet m).Period (Some 2) "the third year"
            Expect.equal (Keep.decode (Keep.encode (sheet m)) |> Result.map (fun k -> k.Period)) (Ok(Some 2)) "kept"
            Expect.isTrue (sheet (send [ Commit("period", "The chosen cell's year") ] m)).Period.IsNone "follows the cell again"
        testCase "the start page leaves the forecast there; a new one can be taken back" <| fun () ->
            let m = made "products"
            let started = send [ Restart ] m
            Expect.isTrue started.Starting "the start page"
            Expect.isFalse (send [ Back ] started).Starting "back to it"
            let second = send [ PickTemplate "service"; Create ] started
            Expect.equal (sheet (send [ Undo ] second)).Forecast.Model (sheet m).Forecast.Model "the one before"
    ]

let suites = [ state; editing; configuring; keeping ]
