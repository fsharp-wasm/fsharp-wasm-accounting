module ForecastApp.Plots.Tests.Tests

open FSharp.Math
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
    ]

let suites = [ figures ]
