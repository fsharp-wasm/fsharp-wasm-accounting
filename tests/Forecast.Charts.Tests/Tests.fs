module ForecastApp.Charts.Tests.Tests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot
open FSharp.Wasm.Forecast
open Wasmecto
open ForecastApp.Charts

let private book () = Forecast.create (Templates.products "Shop" 2027 36) 0
let private near (a: float) (b: float) = abs (a - b) < 0.5
let private colors = Theme.light (FontId 1UL)

/// A board whose charts have all been shown, and the clock run until they rest.
let private rested (f: Forecast) : Board =
    let board = Board(f, Color.rgb 200uy 30uy 30uy)
    for kind in [ RevenueAndEbitda; Cash; NetIncomeBridge; Scenarios ] do board.Scene(kind, colors, 360.0f, 240.0f) |> ignore
    for i in 0 .. 9 do board.Advance(float32 i * 1000.0f) |> ignore
    board

let figures =
    testList "Forecast charts" [
        testCase "the quarters add up to the years" <| fun () ->
            let f = book ()
            let p = Numbers.performance f
            Expect.equal p.Quarters.Length 12 "three years of quarters"
            let row = f.Codes.["revenue"]
            let years = [ for y in 0 .. 2 -> Forecast.number f row (Layout.yearCol f.Layout y) ]
            Expect.isTrue (near (Array.sum p.Revenue) (List.sum years)) "revenue"
        testCase "the bridge ends where its steps lead" <| fun () ->
            let f = book ()
            for year in 0 .. 2 do
                let b = Numbers.bridge f year
                let changes = b.Steps |> Array.take (b.Steps.Length - 1) |> Array.sumBy snd
                Expect.isTrue (near changes (snd (Array.last b.Steps))) ("net income of " + b.Year)
        testCase "the month the cash runs out is marked, and only then" <| fun () ->
            let f = book ()
            let marked (g: Forecast) = (Figures.cash Color.Black (Numbers.balances [| "x", g |])).Annotations.Length
            Expect.equal (marked f) 0 "the base has cash"
            let slow = Forecast.useScenario f 2
            let month = (Numbers.shortfall (snd (Numbers.balances [| "x", slow |]).Lines.[0])).Value
            match (Figures.cash Color.Black (Numbers.balances [| "x", slow |])).Annotations.[0] with
            | VLine(x, _, _) -> Expect.equal x (Numbers.inYears (Calendar.at 2027 1 month)) "at that month"
            | _ -> Expect.isTrue false "a line down the chart"
        testCase "a row that is gone leaves its bars out instead of failing" <| fun () ->
            let m = Templates.products "Shop" 2027 36
            let renamed = { m with Rows = m.Rows |> Array.map (fun r -> if r.Code = "EBITDA" then { r with Code = "Earnings" } else r) }
            Expect.equal (Numbers.performance (Forecast.create renamed 0)).Ebitda.Length 0 "no series"
        testCase "the ticks of the months are years where they begin, and months between" <| fun () ->
            Expect.equal [ for x in [ 2027.0; 2027.5; Numbers.inYears (2028, 12); 2027.2 ] -> Figures.monthTick 0.5 x ] [ "2027"; "Jul 2027"; "Dec 2028"; "" ] "names"
        testCase "money on an axis is short" <| fun () ->
            Expect.equal [ for v in [ 0.0; 950.0; 12500.0; -40000.0; 3000000.0; 999999.0 ] -> Figures.money 1.0 v ] [ "0"; "950"; "12.5k"; "-40k"; "3M"; "1M" ] "units"
    ]

let live =
    testList "Forecast charts, live" [
        testCase "a board at rest draws nothing, and another scenario moves it" <| fun () ->
            let f = book ()
            let board = rested f
            Expect.isFalse (board.Advance 20000.0f) "at rest"
            board.Follow(Forecast.useScenario f 1)
            Expect.isTrue (board.Advance 20016.0f) "the marks move"
        testCase "a forecast that did not change moves nothing" <| fun () ->
            let f = book ()
            let board = rested f
            board.Follow f
            Expect.isFalse (board.Advance 20000.0f) "the numbers are the same"
        testCase "a driver changed by a person reaches the charts" <| fun () ->
            let f = book ()
            let board = rested f
            board.Follow(Forecast.setDriver f f.Codes.["price"] 1 40.0)
            Expect.isTrue (board.Advance 20000.0f) "the marks move"
        testCase "another year of the bridge is another chart" <| fun () ->
            let board = rested (book ())
            board.Year <- 2
            Expect.isTrue (board.Advance 20000.0f) "the bars move"
            board.Year <- 9
            Expect.equal board.Year 2 "the last year there is"
        testCase "every chart draws on a phone and on a desk" <| fun () ->
            let board = rested (book ())
            for w, h in [ 320.0f, 220.0f; 900.0f, 420.0f ] do
                for kind in [ RevenueAndEbitda; Cash; NetIncomeBridge; Scenarios ] do
                    let scene = board.Scene(kind, colors, w, h)
                    Expect.isFalse (match scene with FSharp.Graphics.Scene.Scene.Empty -> true | _ -> false) "a scene"
    ]

let suites = [ figures; live ]
