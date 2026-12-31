/// What of a forecast a person writes, and what writing it does: a driver's number from a month on, a row's formula, a balance's opening.  Pure but for the book of the
/// forecast, which a driver changes in place (`Forecast.setDriver`); a formula is tried on a book of its own and taken only when no cell is an error.
module ForecastApp.Cells

open FSharp.Wasm.Data
open FSharp.Wasm.Formula
open FSharp.Wasm.Forecast

type Writing =
    | From of month: int
    | Formula
    | Opening

/// What may be written in a cell; None where it is the sum of the rows below it, or nothing.
let writing (f: Forecast) (r: int) (c: int) : Writing option =
    let row = f.Model.Rows.[r]
    let col = f.Layout.Cols.[c]
    match row.Kind, col.Span with
    | Kind.Driver, _ -> Some(From(max 1 col.First))
    // what a row starts from: a balance, or a calc that reads the month before
    | Kind.Calc, Span.Opening -> if row.Fold = Fold.Balance || row.Opening <> "" then Some Opening else None
    | Kind.Calc, _ -> Some Formula
    | _ -> None

let private percent (row: Row) : bool = row.Display = Display.Percent

let title (f: Forecast) (r: int) (w: Writing option) : string =
    let row = f.Model.Rows.[r]
    match w with
    | Some(From m) -> row.Label + (if percent row then " (%)" else "") + " from " + f.Layout.Cols.[Layout.monthCol m].Label + " on"
    | Some Formula -> row.Label + " (" + row.Code + ") ="
    | Some Opening -> row.Label + " at the start"
    | None ->
        row.Label
        + (match row.Kind with
           | Kind.Total -> ": the sum of the rows below it"
           | Kind.Header -> ": a heading"
           | _ -> ": nothing to write here")

/// What is in the field when a cell is opened.
let text (f: Forecast) (r: int) (w: Writing) : string =
    let row = f.Model.Rows.[r]
    match w with
    | From m ->
        let v = Forecast.number f r (Layout.monthCol m)
        Value.numberText (if percent row then v * 100.0 else v)
    | Formula -> row.Formula
    | Opening -> row.Opening

/// A number as a person writes it: thousands may be set off by commas, a percent with or without its sign.
let number (row: Row) (typed: string) : float option =
    Numbers.parseFloat (typed.Replace(",", "").Replace("%", "").Trim())
    |> Option.filter Numbers.isFinite
    |> Option.map (fun v -> if percent row then v / 100.0 else v)

let private inWords (error: string) : string =
    match error with
    | "#NAME?" -> "A name in the formula is not a row."
    | "#CYCLE!" -> "The formula reads itself. Read the month before with [-1]."
    | "#DIV/0!" -> "It divides by zero somewhere. Try IFERROR(…, 0)."
    | "#ERROR!" -> "The formula cannot be read."
    | e -> "The formula gives " + e + "."

/// A forecast of a model, if the model is sound: its outline holds, and no cell of it is an error.
let sound (model: Model) (scenario: int) : Result<Forecast, string> =
    match Validate.model model with
    | [||] ->
        let f = Forecast.create model scenario
        let failed =
            Forecast.problems f
            |> Array.tryPick (fun p ->
                match Forecast.value f p.Row p.Col with
                | Err _ -> Some(Forecast.show f p.Row p.Col)
                | _ -> None)
        match failed with
        | Some e -> Error(inWords e)
        | None -> Ok f
    | problems -> Error problems.[0]

/// The forecast with a row replaced, if it stays sound.
let private tried (f: Forecast) (r: int) (row: Row) : Result<Forecast, string> =
    let rows = Array.copy f.Model.Rows
    rows.[r] <- row
    sound { f.Model with Rows = rows } f.Scenario

/// The forecast with what was typed written into a row, or why it cannot be.
let write (f: Forecast) (r: int) (w: Writing) (typed: string) : Result<Forecast, string> =
    let row = f.Model.Rows.[r]
    match w with
    | From m ->
        match number row typed with
        | Some v -> Ok(Forecast.setDriver f r m v)
        | None -> Error "Type a number, for example 1,200 or 5%."
    | Formula ->
        if typed.Trim() = "" then Error "A row needs a formula."
        else tried f r { row with Formula = typed.Trim() }
    | Opening -> tried f r { row with Opening = typed.Trim() }

/// How far a cell is from the approved budget: the same row (by its name in formulas) in the column of the same time.  None where the budget has no such row or column.
let against (budget: Forecast) (f: Forecast) (r: int) (c: int) : float option =
    let col = f.Layout.Cols.[c]
    let there = budget.Layout.Cols |> Array.tryFindIndex (fun b -> b.Span = col.Span && b.Label = col.Label)
    match budget.Codes.TryGetValue(f.Model.Rows.[r].Code.ToLowerInvariant()), there with
    | (true, br), Some bc ->
        match Forecast.value f r c, Forecast.value budget br bc with
        | FSharp.Wasm.Formula.Number now, FSharp.Wasm.Formula.Number then' -> Some(now - then')
        | _ -> None
    | _ -> None

/// A difference as the row shows its numbers, with its sign; "–" where it would show as nothing.
let signed (display: Display) (x: float) : string =
    let shown = Forecast.format display x
    if shown |> Seq.forall (fun ch -> ch = '0' || ch = '.' || ch = '%' || ch = '-' || ch = '–') then "–"
    elif x > 0.0 then "+" + shown
    else shown
