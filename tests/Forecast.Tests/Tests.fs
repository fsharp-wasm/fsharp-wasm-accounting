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

let suites = [ state ]
