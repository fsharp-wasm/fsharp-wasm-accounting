/// The forecast a person works on is kept in a `Store` (the browser's storage, a directory, a database): the model, the scenario that is looked at and what stands on top, as one
/// JSON document.  A host makes the store and calls `Open` once, `Frame` on every frame with the time, and `Leave` when it is closed.
module ForecastApp.Keep

open FSharp.Gui
open FSharp.Wasm.Store
open FSharp.Wasm.Data
open FSharp.Wasm.Forecast
open FSharp.Wasm.Persist

/// A moment of quiet before a change is written, and the longest a change may wait under constant changes.
let private quietMs = 400.0
let private longestMs = 4000.0

let private moves = [ Cycle.Submit, "submit"; Cycle.Approve, "approve"; Cycle.Return, "return" ]
let private moveName (move: Cycle.Move) : string = moves |> List.pick (fun (m, name) -> if m = move then Some name else None)

let private event (j: Json) : Cycle.Event option =
    match j with
    | JArr [ JStr name; JNum at; JStr scenario ] ->
        moves |> List.tryPick (fun (move, n) -> if n = name then Some { Cycle.Move = move; Cycle.At = at; Cycle.Scenario = scenario } else None)
    | _ -> None

let private approved (s: Sheet) = s.Budget |> Option.map (fun b -> b.Model, b.Scenario)

let encode (s: Sheet) : string =
    let looked (model: FSharp.Wasm.Forecast.Model) (scenario: int) = [ "model", ModelJson.toJson model; "scenario", JNum(float scenario) ]
    Json.stringify (
        JObj [ yield! looked s.Forecast.Model s.Forecast.Scenario
               yield "pinned", JArr [ for code in s.Pinned -> JStr code ]
               match s.Period with
               | Some year -> yield "period", JNum(float year)
               | None -> ()
               yield "approver", JBool s.Approver
               yield "journal", JArr [ for e in Journal.toArray s.Journal -> JArr [ JStr(moveName e.Move); JNum e.At; JStr e.Scenario ] ]
               match approved s with
               | Some(model, scenario) -> yield "budget", JObj(looked model scenario)
               | None -> () ])

let private looked (j: Json) : Result<FSharp.Wasm.Forecast.Model * int, string> =
    match Json.field "model" j with
    | None -> Error "What was saved is no forecast."
    | Some model ->
        ModelJson.ofJson model
        |> Result.map (fun m -> m, (match Json.field "scenario" j with Some(JNum n) -> max 0 (min (int n) (m.Scenarios.Length - 1)) | _ -> 0))

let decode (text: string) : Result<Kept, string> =
    Json.parse text
    |> Result.bind (fun j ->
        looked j
        |> Result.bind (fun (model, scenario) ->
            let pinned = match Json.field "pinned" j with Some(JArr codes) -> codes |> List.choose (function JStr c -> Some c | _ -> None) | _ -> []
            let period = match Json.field "period" j with Some(JNum n) when n >= 0.0 -> Some(int n) | _ -> None
            let journal = match Json.field "journal" j with Some(JArr events) -> events |> List.choose event | _ -> []
            let approver = match Json.field "approver" j with Some(JBool b) -> b | _ -> true
            let kept = { Model = model; Scenario = scenario; Pinned = pinned; Period = period; Budget = None; Journal = journal; Approver = approver }
            match Json.field "budget" j with
            | None -> Ok kept
            | Some b -> looked b |> Result.map (fun approved -> { kept with Budget = Some approved })))

/// The document of the page, saved when the model, the scenario, the pinned rows or the budget are others.
let document (store: Store) (key: string) (app: Host<State, Msg>) : Document =
    let mutable last : (FSharp.Wasm.Forecast.Model * int * string list * int option * Forecast option * Journal<Cycle.Event> * bool) option = None
    let mutable changes = 0
    Document(store, key, "forecast", quietMs, longestMs,
             (fun () ->
                 match app.Model.Sheet with
                 | Some s ->
                     let same =
                         match last with
                         | Some(model, scenario, pinned, period, budget, journal, approver) ->
                             obj.ReferenceEquals(model, s.Forecast.Model) && scenario = s.Forecast.Scenario && pinned = s.Pinned && period = s.Period && approver = s.Approver && obj.ReferenceEquals(journal, s.Journal)
                             && (match budget, s.Budget with Some a, Some b -> obj.ReferenceEquals(a, b) | None, None -> true | _ -> false)
                         | None -> false
                     if not same then
                         last <- Some(s.Forecast.Model, s.Forecast.Scenario, s.Pinned, s.Period, s.Budget, s.Journal, s.Approver)
                         changes <- changes + 1
                 | None -> ()
                 changes),
             (fun () -> match app.Model.Sheet with Some s -> encode s | None -> ""),
             (fun text ->
                 match decode text with
                 | Ok kept ->
                     app.Dispatch(Restore kept)
                     Ok()
                 | Error why -> Error why),
             (fun text -> app.Dispatch(Notify text)))
