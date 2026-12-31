/// The forecast as a spreadsheet: every row and every column (the months, their quarters and years), as numbers a spreadsheet calculates with (a percent is its fraction).
module ForecastApp.Export

open FSharp.Wasm.Data
open FSharp.Wasm.Formula
open FSharp.Wasm.Forecast

/// A text of a person's that a spreadsheet would read as a formula is kept a text.
let private text (s: string) : string =
    if s.Length > 0 && (s.[0] = '=' || s.[0] = '+' || s.[0] = '-' || s.[0] = '@') then "'" + s else s

let private cell (f: Forecast) (r: int) (c: int) : string =
    match Forecast.value f r c with
    | Number x -> Value.numberText (floor (x * 10000.0 + 0.5) / 10000.0)
    | Err _ -> Forecast.show f r c
    | _ -> ""

let csv (f: Forecast) : string =
    let cols = Layout.visible f.Layout (fun _ -> true)
    let heading = Array.append [| "Row"; "Name in formulas" |] [| for c in cols -> f.Layout.Cols.[c].Label |]
    let rows =
        f.Model.Rows
        |> Array.mapi (fun r row ->
            let name = String.replicate row.Level "  " + text row.Label
            Array.append [| name; row.Code |] [| for c in cols -> if row.Kind = Kind.Header then "" else cell f r c |])
    Csv.write (Array.append [| heading |] rows)

/// A file name out of the company's: letters and digits, the rest a dash.
let fileName (m: Model) : string =
    let safe = m.Name |> String.map (fun c -> if (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') then c else '-')
    "forecast-" + safe.Trim('-') + ".csv"
