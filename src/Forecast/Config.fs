/// Configuring a forecast: a row (what it is called, what it is, how it is shown and folded, its place in the outline), the company and its time, and the scenarios.  Each is a
/// form of the toolkit and a function from the model to the model that a field or a button asks for; the outline is changed by `Outline` of the core.
module ForecastApp.Config

open FSharp.Gui
open FSharp.Wasm.Data
open FSharp.Wasm.Forecast

type Section =
    | ThisRow
    | Company
    | Scenarios

type RowAction =
    | AddRow
    | AddSection
    | MoveUp
    | MoveDown
    | Outdent
    | Indent
    | Delete

let private kinds = [ Kind.Driver, "A number I type"; Kind.Calc, "A formula"; Kind.Total, "The sum of the rows below"; Kind.Header, "A heading" ]
let private displays = [ Display.Money, "Money"; Display.Count, "Count"; Display.Percent, "Percent"; Display.Days, "Days"; Display.Ratio, "Ratio" ]
let private folds = [ Fold.Flow, "Added up"; Fold.Balance, "The last month's"; Fold.Rate, "The average"; Fold.Result, "Worked out again" ]
let private yearChoices = [ "1"; "2"; "3"; "4"; "5" ]
let private monthChoices = List.ofArray Calendar.monthNames

let private labelOf (choices: ('a * string) list) (value: 'a) : string = choices |> List.pick (fun (v, label) -> if v = value then Some label else None)
let private choiceOf (choices: ('a * string) list) (label: string) : 'a option = choices |> List.tryPick (fun (v, l) -> if l = label then Some v else None)
let private labels (choices: ('a * string) list) : string list = choices |> List.map snd

let private choice (id: string) (label: string) (choices: ('a * string) list) (value: 'a) : Form.Field = Form.field id label (Form.Choice(labels choices)) (labelOf choices value)

let rowFields (m: Model) (i: int) (pinned: bool) : Form.Field list =
    let row = m.Rows.[i]
    [ Form.field "label" "Name" Form.Line row.Label
      choice "kind" "What it is" kinds row.Kind
      if row.Kind = Kind.Calc then Form.field "formula" "Formula" Form.Line row.Formula
      if row.Kind <> Kind.Header then
          choice "display" "Shown as" displays row.Display
          choice "fold" "Over a quarter or a year" folds row.Fold
          Form.field "pin" "Show on top" Form.Flag (if pinned then "Yes" else "No")
      { Form.field "code" "Name in formulas" Form.Line row.Code with Hint = "Letters, digits and _" } ]

let companyFields (m: Model) : Form.Field list =
    [ Form.field "name" "Company name" Form.Line m.Name
      Form.field "year" "First year" Form.Line (string m.StartYear)
      Form.field "month" "First month" (Form.Choice monthChoices) Calendar.monthNames.[m.StartMonth - 1]
      Form.field "years" "Years" (Form.Choice yearChoices) (string ((m.Months + 11) / 12)) ]

let private follow = "The chosen cell's year"

let private years (l: Layout) : string list = [ for y in 0 .. l.Years - 1 -> l.Cols.[Layout.yearCol l y].Label ]

/// Which year the key values stand for.
let periodField (l: Layout) (period: int option) : Form.Field =
    let labels = years l
    let now = match period with Some y when y < labels.Length -> labels.[y] | _ -> follow
    Form.field "period" "Key values for" (Form.Choice(follow :: labels)) now

/// The switch that stands for the role until accounts say who may approve.
let approverField (approver: bool) : Form.Field = Form.field "approver" "I may approve budgets" Form.Flag (if approver then "Yes" else "No")

let periodOf (l: Layout) (value: string) : int option = years l |> List.tryFindIndex ((=) value)

let scenarioFields (m: Model) (scenario: int) : Form.Field list =
    [ Form.field "scenario" "Name of this scenario" Form.Line m.Scenarios.[scenario].Name ]

/// A row of another kind starts with what it showed: a formula with its number, a number with the first month's.
let private become (kind: Kind) (current: float) (row: Row) : Row =
    match kind with
    | Kind.Calc -> { row with Kind = kind; Formula = FSharp.Wasm.Formula.Value.numberText current }
    | Kind.Driver -> { row with Kind = kind; Formula = ""; Series = Series.constant current; Opening = "" }
    | _ -> { row with Kind = kind; Formula = ""; Opening = "" }

/// The model with a field of row `i` written.  `current` is the number the row shows in its first month.
let setRow (m: Model) (i: int) (current: float) (field: string) (value: string) : Result<Model, string> =
    let row = m.Rows.[i]
    let text = value.Trim()
    let replaced (row: Row) =
        let rows = Array.copy m.Rows
        rows.[i] <- row
        Ok { m with Rows = rows }
    match field with
    | "label" -> if text = "" then Error "A row needs a name." else replaced { row with Label = text }
    | "code" ->
        match Validate.code text with
        | "" -> Ok(Outline.rename i text m)
        | why -> Error why
    | "formula" -> if text = "" then Error "A row needs a formula." else replaced { row with Formula = text }
    | "kind" -> match choiceOf kinds text with Some k when k <> row.Kind -> replaced (become k current row) | _ -> Ok m
    | "display" -> match choiceOf displays text with Some d -> replaced { row with Display = d } | None -> Ok m
    | "fold" -> match choiceOf folds text with Some f -> replaced { row with Fold = f } | None -> Ok m
    | _ -> Ok m

let setCompany (m: Model) (field: string) (value: string) : Result<Model, string> =
    let text = value.Trim()
    match field with
    | "name" -> if text = "" then Error "The company needs a name." else Ok { m with Name = text }
    | "year" ->
        match Numbers.parseInt text with
        | Some y when y >= 1990 && y <= 2100 -> Ok { m with StartYear = y }
        | _ -> Error "A year from 1990 to 2100."
    | "month" -> match List.tryFindIndex ((=) text) monthChoices with Some i -> Ok { m with StartMonth = i + 1 } | None -> Ok m
    | "years" -> match Numbers.parseInt text with Some y -> Ok { m with Months = 12 * y } | None -> Ok m
    | _ -> Ok m

let private withScenarios (scenarios: Scenario[]) (m: Model) : Model = { m with Scenarios = scenarios }

let renameScenario (m: Model) (scenario: int) (value: string) : Result<Model, string> =
    let text = value.Trim()
    if text = "" then Error "A scenario needs a name."
    else Ok(withScenarios (m.Scenarios |> Array.mapi (fun i s -> if i = scenario then { s with Name = text } else s)) m)

/// A scenario made of another, at the end.
let copyScenario (m: Model) (scenario: int) : Model =
    let from = m.Scenarios.[scenario]
    withScenarios (Array.append m.Scenarios [| { from with Name = from.Name + " (copy)" } |]) m

/// The base stays.
let removeScenario (m: Model) (scenario: int) : Model =
    if scenario = 0 then m
    else withScenarios (m.Scenarios |> Array.indexed |> Array.filter (fun (i, _) -> i <> scenario) |> Array.map snd) m

/// What a button of the outline does to row `i`, and the code of the row to look at then.
let act (m: Model) (i: int) (action: RowAction) : Result<Model * string, string> =
    let row = m.Rows.[i]
    let keep (next: Model) = Ok(next, row.Code)
    match action with
    | AddRow ->
        // below a section or a sum the new row is one of its rows; beside any other it is a sibling
        let code = Outline.freeCode m "NewRow"
        let inside = row.Kind = Kind.Header || row.Kind = Kind.Total
        let added = Row.driver code "New row" (if inside then row.Level + 1 else row.Level) Fold.Flow Display.Money 0.0
        Ok(Outline.insert (if inside then i + 1 else Outline.blockEnd m.Rows i) added m, code)
    | AddSection ->
        let code = Outline.freeCode m "Section"
        Ok(Outline.insert m.Rows.Length (Row.header code "New section" 0) m, code)
    | MoveUp -> keep (Outline.move true i m)
    | MoveDown -> keep (Outline.move false i m)
    | Outdent -> keep (Outline.indent -1 i m)
    | Indent -> keep (Outline.indent 1 i m)
    | Delete ->
        match Outline.readers m i with
        | [||] ->
            let next = Outline.remove i m
            if next.Rows.Length = 0 then Error "A forecast needs a row."
            else Ok(next, next.Rows.[min i (next.Rows.Length - 1)].Code)
        | readers -> Error("Still read by " + String.concat ", " (readers |> Array.truncate 3 |> Array.map (fun r -> r.Label)) + ".")
