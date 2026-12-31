/// The forecast a person works on is kept in a `Store` (the browser's storage, a directory, a database): the model, the scenario that is looked at and what stands on top, as one
/// JSON document.  A host makes the store and calls `Open` once, `Frame` on every frame with the time, and `Leave` when it is closed.
module ForecastApp.Keep

open FSharp.Gui
open FSharp.Wasm.Store
open FSharp.Wasm.Data
open FSharp.Wasm.Forecast

/// A moment of quiet before a change is written, and the longest a change may wait under constant changes.
let private quietMs = 400.0
let private longestMs = 4000.0

let encode (s: Sheet) : string =
    Json.stringify (
        JObj [ "model", ModelJson.toJson s.Forecast.Model
               "scenario", JNum(float s.Forecast.Scenario)
               "pinned", JArr [ for code in s.Pinned -> JStr code ] ])

/// What was kept: the model, the scenario and the pinned rows.
let decode (text: string) : Result<FSharp.Wasm.Forecast.Model * int * string list, string> =
    Json.parse text
    |> Result.bind (fun j ->
        match Json.field "model" j with
        | None -> Error "What was saved is no forecast."
        | Some model ->
            ModelJson.ofJson model
            |> Result.map (fun m ->
                let scenario = match Json.field "scenario" j with Some(JNum n) -> max 0 (min (int n) (m.Scenarios.Length - 1)) | _ -> 0
                let pinned = match Json.field "pinned" j with Some(JArr codes) -> codes |> List.choose (function JStr c -> Some c | _ -> None) | _ -> []
                m, scenario, pinned))

/// The document of the page, saved when the model, the scenario or the pinned rows are others.
let document (store: Store) (key: string) (app: Host<State, Msg>) : Document =
    let mutable last : (FSharp.Wasm.Forecast.Model * int * string list) option = None
    let mutable changes = 0
    Document(store, key, "forecast", quietMs, longestMs,
             (fun () ->
                 match app.Model.Sheet with
                 | Some s ->
                     let same =
                         match last with
                         | Some(model, scenario, pinned) -> obj.ReferenceEquals(model, s.Forecast.Model) && scenario = s.Forecast.Scenario && pinned = s.Pinned
                         | None -> false
                     if not same then
                         last <- Some(s.Forecast.Model, s.Forecast.Scenario, s.Pinned)
                         changes <- changes + 1
                 | None -> ()
                 changes),
             (fun () -> match app.Model.Sheet with Some s -> encode s | None -> ""),
             (fun text ->
                 match decode text with
                 | Ok(model, scenario, pinned) ->
                     app.Dispatch(Restore(model, scenario, pinned))
                     Ok()
                 | Error why -> Error why),
             (fun text -> app.Dispatch(Notify text)))
