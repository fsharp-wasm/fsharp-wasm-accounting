namespace Accounting

open FSharp.Wasm.Data
open FSharp.Wasm.Store

/// What of the workbench is kept apart from the plans of its books: the tree of projects and the way it is opened, the books that are open and the one on show.  Where the pointer is, what is being
/// typed and how far the tree is scrolled are not kept: a workbench that is opened again is where a person left their work, not where their hand was.
type Arrangement =
    { Space: Workspace
      Opened: string list
      /// the projects whose books are open, in the order of their tabs
      Books: string list
      Active: string
      Selected: string }

/// The saved form: `{ kind: "accounting.workbench", version: 1, body: { entries: [ … ], next, opened, books, active, selected } }` (`Envelope`).  A project whose ledger would be larger than
/// `maxLines` is refused: a saved text is somebody's input (a store can be shared), and the lines are made in memory when the book is opened.
module Arrangement =

    let kind : string = "accounting.workbench"
    let version : int = 1
    let maxLines : int = 5000000

    let private entryJson (e: Entry) : Json =
        JObj [ "id", JStr e.Id; "name", JStr e.Name; "kind", JStr(match e.Kind with Kind.Group -> "group" | Kind.Project -> "project"); "parent", JStr e.Parent
               "lines", JNum(float e.Lines); "seed", JNum(float e.Seed) ]

    let encode (l: Arrangement) : string =
        Envelope.wrap kind version
            (JObj [ "entries", JArr(l.Space.Entries |> List.map entryJson); "next", JNum(float l.Space.Next)
                    "opened", JArr(l.Opened |> List.map JStr); "books", JArr(l.Books |> List.map JStr); "active", JStr l.Active; "selected", JStr l.Selected ])

    let private entryOf (j: Json) : Result<Entry, string> =
        let id = Json.stringOr "id" "" j
        match Json.stringOr "kind" "" j with
        | _ when id = "" -> Error "an entry has no id"
        | ("group" | "project") as k ->
            let lines = Json.intOr "lines" 0 j
            if lines < 0 || lines > maxLines then Error("the ledger of " + id + " has " + string lines + " lines")
            else
                Ok { Id = id; Name = Json.stringOr "name" "" j; Kind = (if k = "group" then Kind.Group else Kind.Project); Parent = Json.stringOr "parent" "" j
                     Lines = lines; Seed = uint32 (Json.numberOr "seed" 0.0 j) }
        | other -> Error("an entry that is a " + other)

    let private strings (name: string) (j: Json) : string list =
        Json.listOf name j |> List.choose (fun x -> match x with JStr s -> Some s | _ -> None)

    /// The numbers of the ids that the tree made (`p3`, `g12`): the next id must be past all of them.
    let private numberOf (id: string) : int =
        match Numbers.parseInt (id.Substring(min 1 id.Length)) with
        | Some n -> n
        | None -> 0

    /// The layout of a saved text, or why it is none.  What would make the workbench inconsistent is refused here: a repeated id, a parent that is no group (or that is its own descendant), a book of a
    /// project that is not there.  A selection, an open group or an active book that no longer exists is let go rather than refused.
    let decode (text: string) : Result<Arrangement, string> =
        match Envelope.unwrap kind version text with
        | Error e -> Error e
        | Ok(_, j) ->
            let parsed = Json.listOf "entries" j |> List.map entryOf
            match parsed |> List.tryPick (fun r -> match r with Error e -> Some e | Ok _ -> None) with
            | Some e -> Error e
            | None ->
                let entries = parsed |> List.choose (fun r -> match r with Ok e -> Some e | Error _ -> None)
                let ids = entries |> List.map (fun e -> e.Id)
                let find (id: string) = entries |> List.tryFind (fun e -> e.Id = id)
                let rec depth (id: string) (n: int) : bool =
                    // false when the parents lead round in a circle
                    if id = "" then true
                    elif n > entries.Length then false
                    else (match find id with Some e -> depth e.Parent (n + 1) | None -> false)
                if List.length (List.distinct ids) <> ids.Length then Error "an id is used twice"
                elif entries |> List.exists (fun e -> e.Parent <> "" && (match find e.Parent with Some p -> p.Kind <> Kind.Group | None -> true)) then Error "an entry is in a group that is not there"
                elif entries |> List.exists (fun e -> not (depth e.Id 0)) then Error "the groups lead round in a circle"
                else
                    let isProject (id: string) = (match find id with Some e -> e.Kind = Kind.Project | None -> false)
                    let isGroup (id: string) = (match find id with Some e -> e.Kind = Kind.Group | None -> false)
                    let books = strings "books" j |> List.filter isProject |> List.distinct
                    let active = Json.stringOr "active" "" j
                    let selected = Json.stringOr "selected" "" j
                    Ok { Space = { Entries = entries; Next = max (Json.intOr "next" 1 j) (1 + (ids |> List.fold (fun top id -> max top (numberOf id)) 0)) }
                         Opened = strings "opened" j |> List.filter isGroup |> List.distinct
                         Books = books
                         Active = (if List.contains active books then active else "")
                         Selected = (if List.contains selected ids then selected else "") }
