/// What the charts of a forecast show: the numbers each one is drawn from, read off the book, and the spec that draws them.  Pure: a chart is laid out again only when its numbers
/// are others (they are compared by value), and a test reads a figure without drawing it.
namespace ForecastApp.Plots

open FSharp.Math
open FSharp.Graphics.Plot
open FSharp.Wasm.Forecast

/// Revenue and EBITDA of each quarter.
type Performance = { Quarters: string[]; Revenue: float[]; Ebitda: float[] }

/// The cash at the end of each month, one line for each name: one for the scenario on show, one each where scenarios are compared.  `At` is where each month stands on the
/// axis, in years (July 2027 is 2027.5).
type Balances = { Months: string[]; At: float[]; Lines: (string * float[])[] }

/// What made the net income of a year: what came in, what each cost took, and what is left.
type Bridge = { Year: string; Steps: (string * float)[] }

module Numbers =
    /// The values of a row in some columns; a row that a person has removed or renamed has none.
    let private read (f: Forecast) (code: string) (cols: int[]) : float[] =
        match f.Codes.TryGetValue(code.ToLowerInvariant()) with
        | true, row -> cols |> Array.map (Forecast.number f row)
        | _ -> [||]

    let private months (f: Forecast) : int[] = Array.init f.Layout.Months (fun i -> Layout.monthCol (i + 1))

    let private labels (f: Forecast) (cols: int[]) : string[] = cols |> Array.map (fun c -> f.Layout.Cols.[c].Label)

    let performance (f: Forecast) : Performance =
        let cols = Array.init f.Layout.Quarters (Layout.quarterCol f.Layout)
        { Quarters = labels f cols; Revenue = read f "Revenue" cols; Ebitda = read f "EBITDA" cols }

    /// A month (1 to 12) of a year as a number of years.
    let inYears (year: int, month: int) : float = float year + float (month - 1) / 12.0

    /// The cash of the books given, each under its name.
    let balances (books: (string * Forecast)[]) : Balances =
        if books.Length = 0 then { Months = [||]; At = [||]; Lines = [||] }
        else
            let first = snd books.[0]
            let m = first.Model
            { Months = labels first (months first)
              At = Array.init first.Layout.Months (fun i -> inYears (Calendar.at m.StartYear m.StartMonth (i + 1)))
              Lines = books |> Array.map (fun (name, f) -> name, read f "Cash" (months f)) }

    /// The cash of every scenario of a model, each from a book of its own.
    let compared (m: Model) : Balances = balances (m.Scenarios |> Array.mapi (fun i s -> s.Name, Forecast.create m i))

    /// The bridge from revenue to net income in a year (0 is the first).
    let bridge (f: Forecast) (year: int) : Bridge =
        let col = Layout.yearCol f.Layout (max 0 (min (f.Layout.Years - 1) year))
        let of' (code: string) = Array.sum (read f code [| col |])
        { Year = f.Layout.Cols.[col].Label
          Steps =
            [| "Revenue", of' "Revenue"
               "Cost of sales", -(of' "CostOfSales")
               "Operating costs", -(of' "Opex")
               "Depreciation", -(of' "Depreciation")
               "Interest", -(of' "Interest")
               "Tax", -(of' "Tax")
               "Net income", of' "NetIncome" |] }

    /// The first month (from 1) that ends with less than no cash, by the rule the page warns by.
    let shortfall (cash: float[]) : int option = cash |> Array.tryFindIndex (fun v -> v < -0.5) |> Option.map ((+) 1)

module Figures =
    /// Money on an axis, short enough for a phone: 950, 12.5k, 3M.
    let money (_: float) (v: float) : string =
        let short (x: float) (unit': string) =
            let tenths = int (abs x * 10.0 + 0.5)
            let whole, rest = tenths / 10, tenths % 10
            (if x < 0.0 && tenths > 0 then "-" else "") + string whole + (if rest = 0 then "" else "." + string rest) + unit'
        if abs v >= 999950.0 then short (v / 1000000.0) "M"
        elif abs v >= 1000.0 then short (v / 1000.0) "k"
        else short v ""

    let private moneyAxis (a: AxisSpec) : AxisSpec = { a with Format = Some money; IncludeZero = true }

    let performance (p: Performance) : Spec =
        Plot.create
        |> Plot.title "Revenue and EBITDA"
        |> Plot.categories p.Quarters
        |> Plot.bars "Revenue" p.Revenue
        |> Plot.bars "EBITDA" p.Ebitda
        |> Plot.yAxis moneyAxis

    /// The name of a tick in years: the year where one begins, the month where the tick is another month, nothing between two months.
    /// Stays here until the shared scale and axis layer formats time (fsharp-wasm-graphics#28).
    let monthTick (_: float) (x: float) : string =
        let months = x * 12.0
        let n = int (floor (months + 0.5))
        if abs (months - float n) > 0.01 then ""
        elif n % 12 = 0 then string (n / 12)
        else Calendar.monthNames.[n % 12] + " " + string (n / 12)

    /// Lines over the months.  The axis is in years, so that its ticks fall where years and half years begin, and a line can mark one month.
    let private overMonths (title: string) (b: Balances) : Spec =
        (Plot.create |> Plot.title title, b.Lines)
        ||> Array.fold (fun spec (line, values) -> spec |> Plot.lineXY line b.At values |> Plot.smooth)
        |> Plot.xAxis (fun a -> { a with Format = Some monthTick; Grid = false })
        |> Plot.yAxis moneyAxis

    /// The cash of one scenario (the first line; further ones stand beside it), with the month it runs out marked.  `alert` is the colour of the mark.  The first line is called
    /// "Cash" whatever the scenario, which the title names: so the line moves when another scenario is shown, instead of one line leaving and another growing.
    let cash (alert: FSharp.Math.Color) (b: Balances) : Spec =
        let title =
            match b.Lines |> Array.tryHead with
            | Some(name, _) -> "Cash: " + name
            | None -> "Cash"
        let spec = overMonths title { b with Lines = b.Lines |> Array.mapi (fun i (name, values) -> (if i = 0 then "Cash" else name), values) }
        match b.Lines |> Array.tryHead |> Option.bind (fun (_, values) -> Numbers.shortfall values) with
        | Some month -> spec |> Plot.annotate (VLine(b.At.[month - 1], "Cash runs out: " + b.Months.[month - 1], alert))
        | None -> spec

    let scenarios (b: Balances) : Spec = overMonths "Cash by scenario" b

    /// Lies down, so that every step has its name beside it on a phone; in thousands, so that the numbers on the bars stay short.
    let bridge (b: Bridge) : Spec =
        let names, values = Array.unzip b.Steps
        let thousands = values |> Array.map (fun v -> floor (v / 100.0 + 0.5) / 10.0)
        Plot.create
        |> Plot.title ("Net income " + b.Year + ", thousands")
        |> Plot.categories names
        // the last step is what is left, not another change
        |> Plot.waterfall "Net income" thousands [ names.Length - 1 ]
        |> Plot.horizontal
        |> Plot.labels
        |> Plot.legend NoLegend
        |> Plot.yAxis (fun a -> { a with IncludeZero = true })
