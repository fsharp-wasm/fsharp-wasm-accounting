module ForecastApp.Plots.Tests.Tests

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Plot
open FSharp.Wasm.Forecast
open Wasmecto
open ForecastApp.Plots

let private book () = Forecast.create (Templates.products "Shop" 2027 36) 0
let private near (a: float) (b: float) = abs (a - b) < 0.5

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
        testCase "the scenarios are compared over the same months" <| fun () ->
            let f = book ()
            let b = Numbers.compared f.Model
            Expect.equal (b.Lines |> Array.map fst |> List.ofArray) [ "Base"; "Strong demand"; "Slow customers" ] "one line each"
            Expect.isTrue (b.Lines |> Array.forall (fun (_, v) -> v.Length = b.At.Length)) "one value a month"
            Expect.equal (List.ofArray (snd b.Lines.[0])) (List.ofArray (snd (Numbers.balances [| "x", f |]).Lines.[0])) "the first is the book's own"
        testCase "every figure lays out its spec, with the series it names" <| fun () ->
            let f = book ()
            let series (s: Spec) = s.Series.Length
            Expect.equal
                [ series (Figures.performance (Numbers.performance f))
                  series (Figures.cash Color.Black (Numbers.balances [| "x", f |]))
                  series (Figures.scenarios (Numbers.compared f.Model))
                  series (Figures.bridge (Numbers.bridge f 0)) ]
                [ 2; 1; 3; 1 ] "series"
        testCase "money on an axis is short" <| fun () ->
            Expect.equal [ for v in [ 0.0; 950.0; 12500.0; -40000.0; 3000000.0; 999999.0 ] -> Figures.money 1.0 v ] [ "0"; "950"; "12.5k"; "-40k"; "3M"; "1M" ] "units"
            Expect.equal [ for v in [ 2.5e9; nan ] -> Figures.money 1.0 v ] [ "2.5G"; "–" ] "beyond a billion, and what is not a number"
    ]

let private colors = FSharp.Graphics.Charts.Theme.light (FontId 1UL)

/// Where the marks of a chart are at a moment.
let private marks (board: Board) (key: string) (at: float32) =
    (board.Chart key).Value.Plotter.Shown(at).Marks |> Array.map (fun m -> m.Key, List.ofArray m.Geo)

/// The cash chart of a book on a board that has grown in and come to rest (the clock at `10000`).
let private rested () =
    let f = book ()
    let board = Board()
    let show (g: Forecast) = board.Scene("cash", Figures.cash Color.Black (Numbers.balances [| g.Model.Scenarios.[g.Scenario].Name, g |]), colors, 360.0f, 240.0f) |> ignore
    show f
    for i in 0 .. 10 do board.Advance(float32 i * 1000.0f) |> ignore
    f, board, show

/// The marks just after a change, halfway and at the end.
let private travel (board: Board) =
    [ for at in [ 10001.0f; 10350.0f; 13000.0f ] ->
          board.Advance at |> ignore
          marks board "cash" at ]

let live =
    testList "Forecast charts, live" [
        testCase "an edit of a driver moves the line: the same marks, from where they were to the new places" <| fun () ->
            let f, board, show = rested ()
            let before = marks board "cash" 10000.0f
            show (Forecast.setDriver f f.Codes.["price"] 1 40.0)
            match travel board with
            | [ start; middle; finish ] ->
                Expect.equal (Array.map fst finish) (Array.map fst before) "no mark leaves or grows"
                Expect.isTrue (finish <> before) "they are elsewhere"
                Expect.isTrue (middle <> start && middle <> finish) "and on the way there in between"
            | _ -> Expect.isTrue false "three moments"
            Expect.isFalse (board.Advance 20000.0f) "then at rest"
        testCase "the same numbers again move nothing and cost no frame" <| fun () ->
            let f, board, show = rested ()
            let before = marks board "cash" 10000.0f
            show f
            Expect.isFalse (board.Advance 10016.0f) "no frame"
            Expect.equal (marks board "cash" 10016.0f) before "no mark moved"
        testCase "another scenario moves the same line" <| fun () ->
            let f, board, show = rested ()
            let points (ms: (string * float32 list)[]) = ms |> Array.map fst |> Array.filter (fun k -> k.StartsWith "pt/")
            let before = points (marks board "cash" 10000.0f)
            show (Forecast.useScenario f 2)
            Expect.isTrue (board.Advance 10001.0f) "it moves"
            board.Advance 13000.0f |> ignore
            Expect.equal (points (marks board "cash" 13000.0f)) before "point for point"
    ]

let suites = [ figures; live ]
