namespace Accounting

open FSharp.Wasm.Data
open FSharp.Wasm.Store

/// A step of the plan as it was taken.  The plan is a document that is changed by steps (a cell written, a block pasted, a line corrected, a step undone), and what is saved is those steps, in
/// order: replaying them on a fresh plan gives the same cells, the same tape and the same undo.  (A snapshot of the cells would be smaller, and it would lose what a person can still take back.)
type PlanOp =
    /// the cells of the plan that one step wrote, as account, month and what was written ("" empties the cell)
    | WriteCells of label: string * cells: (int * int * string) list
    | CorrectLine of label: string * line: int * amount: float
    | UncorrectLine of label: string * line: int
    | UndoStep
    | RedoStep

/// The saved form of the steps: `{ kind: "accounting.plan", version: 1, body: { steps: [ … ] } }` (`Envelope`), so another kind of document or a newer version is refused with a reason.
module PlanLog =

    let kind : string = "accounting.plan"
    let version : int = 1

    let private encodeOp (op: PlanOp) : Json =
        match op with
        | WriteCells(label, cells) ->
            JObj [ "op", JStr "write"; "label", JStr label
                   "cells", JArr [ for (a, p, t) in cells -> JArr [ JNum(float a); JNum(float p); JStr t ] ] ]
        | CorrectLine(label, line, amount) -> JObj [ "op", JStr "correct"; "label", JStr label; "line", JNum(float line); "amount", JNum amount ]
        | UncorrectLine(label, line) -> JObj [ "op", JStr "uncorrect"; "label", JStr label; "line", JNum(float line) ]
        | UndoStep -> JObj [ "op", JStr "undo" ]
        | RedoStep -> JObj [ "op", JStr "redo" ]

    /// The text to save for the steps of a plan, the first step first.
    let encode (ops: PlanOp list) : string = Envelope.wrap kind version (JObj [ "steps", JArr(ops |> List.map encodeOp) ])

    let private decodeCell (j: Json) : Result<int * int * string, string> =
        match j with
        | JArr [ JNum a; JNum p; JStr t ] -> Ok(int a, int p, t)
        | _ -> Error "a cell is [account, month, text]"

    let private decodeOp (j: Json) : Result<PlanOp, string> =
        match Json.field "op" j |> Json.asString with
        | Some "write" ->
            let cells = Json.listOf "cells" j |> List.map decodeCell
            (match cells |> List.tryPick (fun c -> match c with Error e -> Some e | Ok _ -> None) with
             | Some e -> Error e
             | None -> Ok(WriteCells(Json.stringOr "label" "" j, cells |> List.choose (fun c -> match c with Ok x -> Some x | Error _ -> None))))
        | Some "correct" ->
            (match Json.field "line" j |> Json.asNumber, Json.field "amount" j |> Json.asNumber with
             | Some line, Some amount -> Ok(CorrectLine(Json.stringOr "label" "" j, int line, amount))
             | _ -> Error "a correction has a line and an amount")
        | Some "uncorrect" ->
            (match Json.field "line" j |> Json.asNumber with
             | Some line -> Ok(UncorrectLine(Json.stringOr "label" "" j, int line))
             | None -> Error "taking a correction back has a line")
        | Some "undo" -> Ok UndoStep
        | Some "redo" -> Ok RedoStep
        | Some other -> Error("a step that is no " + other)
        | None -> Error "a step has no op"

    /// The steps of a saved plan, the first step first, or why the text is not one.
    let decode (text: string) : Result<PlanOp list, string> =
        match Envelope.unwrap kind version text with
        | Error e -> Error e
        | Ok(_, body) ->
            let rec all (rest: Json list) (acc: PlanOp list) (n: int) : Result<PlanOp list, string> =
                match rest with
                | [] -> Ok(List.rev acc)
                | j :: more ->
                    match decodeOp j with
                    | Ok op -> all more (op :: acc) (n + 1)
                    | Error e -> Error("step " + string (n + 1) + ": " + e)
            all (Json.listOf "steps" body) [] 0
