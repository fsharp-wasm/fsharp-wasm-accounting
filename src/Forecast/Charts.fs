/// The charts of the overview, each described as data (`ChartElement` of FSharp.Graphics.Charts.Live): a chart names what it shows by the codes of rows, and the numbers are
/// read from the forecast, a quarter each.  Another chart is another element, not another piece of code.
module ForecastApp.Charts

open FSharp.Wasm.Graph
open FSharp.Wasm.Info
open FSharp.Wasm.Forecast
open FSharp.Wasm.Data
open FSharp.Graphics.Plot
open FSharp.Graphics.Plot.Live

type Choice =
    | Result
    | Cash
    | Scenarios

let choices : (string * Choice) list = [ "Result", Result; "Cash", Cash; "Scenarios", Scenarios ]

let private series (name: string) (kind: string) (y: string) : Element =
    Element.node ChartElement.Series [ "title", Text name; "kind", Text kind; "x", Text "periods"; "y", Text y ] []

let private chart (series: Element list) : Element = Element.node ChartElement.Chart [ "legend", Text "bottom" ] series

/// What a row holds in every quarter.
let quarters (f: Forecast) (code: string) : float[] =
    match f.Codes.TryGetValue(code.ToLowerInvariant()) with
    | true, r -> [| for q in 0 .. f.Layout.Quarters - 1 -> Forecast.number f r (Layout.quarterCol f.Layout q) |]
    | _ -> Array.zeroCreate f.Layout.Quarters

/// The cash of every scenario by quarter, each from a book of its own.
let cashByScenario (m: Model) : (string * float[])[] = [| for i in 0 .. m.Scenarios.Length - 1 -> m.Scenarios.[i].Name, quarters (Forecast.create m i) "Cash" |]

let element (cash: (string * float[])[]) (budget: bool) (choice: Choice) : Element =
    let against (name: string) (code: string) = if budget then [ series name "line" ("budget:" + code) ] else []
    match choice with
    | Result -> chart ([ series "Revenue" "bar" "Revenue"; series "EBITDA" "line" "EBITDA"; series "Net income" "line" "NetIncome" ] @ against "Budgeted revenue" "Revenue")
    | Cash -> chart ([ series "Cash" "area" "Cash"; series "Money owed by customers" "line" "Receivables" ] @ against "Budgeted cash" "Cash")
    | Scenarios -> chart [ for i in 0 .. cash.Length - 1 -> series (fst cash.[i]) "line" ("cash:" + string i) ]

/// The chart of a forecast as the toolkit draws it.
let spec (f: Forecast) (budget: Forecast option) (cash: (string * float[])[]) (choice: Choice) : Spec =
    let data (reference: string) : Atom[] option =
        if reference = "periods" then
            Some [| for q in 0 .. f.Layout.Quarters - 1 -> Text f.Layout.Cols.[Layout.quarterCol f.Layout q].Label |]
        elif reference.StartsWith "cash:" then
            Numbers.parseInt (reference.Substring 5) |> Option.filter (fun i -> i < cash.Length) |> Option.map (fun i -> snd cash.[i] |> Array.map Num)
        elif reference.StartsWith "budget:" then
            budget |> Option.map (fun b -> quarters b (reference.Substring 7) |> Array.map Num)
        else Some(quarters f reference |> Array.map Num)
    fst (ChartElement.spec data (element cash budget.IsSome choice))
