namespace Accounting

/// What an entry of the workspace is: a group holds other entries, a project holds the books of one company.  The cases are named with the type (`Kind.Group`): `Group` is the scene's.
[<RequireQualifiedAccess>]
type Kind =
    | Group
    | Project

/// One entry of the tree of projects.  The tree is the entries and their `Parent`; the order of the entries is the order they are shown in among their neighbours.
type Entry =
    { Id: string
      Name: string
      Kind: Kind
      /// the group it is in, "" for the top level
      Parent: string
      /// of a project: how many journal lines its ledger holds, and the seed they are made from
      Lines: int
      Seed: uint32 }

/// The projects a person manages, as a tree: groups of groups and of projects.  It is a value: every operation answers a new one, so an undo, a patch or a second window can hold the old.
type Workspace = { Entries: Entry list; Next: int }

module Workspace =

    let empty : Workspace = { Entries = []; Next = 1 }

    /// A project made new starts with this many journal lines.
    let newLines = 100000

    let find (w: Workspace) (id: string) : Entry option = w.Entries |> List.tryFind (fun e -> e.Id = id)

    /// The entries directly in a group (`""` for the top level), in order.
    let children (w: Workspace) (parent: string) : Entry list = w.Entries |> List.filter (fun e -> e.Parent = parent)

    /// An entry and everything below it, the entry first.
    let rec subtree (w: Workspace) (id: string) : string list =
        id :: (children w id |> List.collect (fun c -> subtree w c.Id))

    /// Where an entry made now goes when `id` is selected: in the group itself, or beside a project in the group the project is in.
    let home (w: Workspace) (id: string) : string =
        match find w id with
        | Some e when e.Kind = Kind.Group -> e.Id
        | Some e -> e.Parent
        | None -> ""

    /// The groups an entry is in, the nearest first: what has to be open for the entry to be seen.
    let rec ancestors (w: Workspace) (id: string) : string list =
        match find w id with
        | Some e when e.Parent <> "" -> e.Parent :: ancestors w e.Parent
        | _ -> []

    /// The names from the top down to an entry: "Acme Holding / Acme GmbH".
    let path (w: Workspace) (id: string) : string =
        let rec up (id: string) (acc: string list) =
            match find w id with
            | Some e -> up e.Parent (e.Name :: acc)
            | None -> acc
        String.concat " / " (up id [])

    /// `name`, or the first of "name 2", "name 3" ... that no other entry of the group has: two neighbours are never called the same.
    let unique (w: Workspace) (parent: string) (except: string) (name: string) : string =
        let taken (candidate: string) = children w parent |> List.exists (fun e -> e.Id <> except && e.Name = candidate)
        let rec go (n: int) =
            let candidate = if n = 1 then name else name + " " + string n
            if taken candidate then go (n + 1) else candidate
        go 1

    /// A new entry at the end of a group.  The group must exist (or be the top level, `""`); an unknown one is taken for the top level.
    let add (w: Workspace) (kind: Kind) (parent: string) (name: string) : Workspace * Entry =
        let parent = (match find w parent with Some p when p.Kind = Kind.Group -> parent | _ -> "")
        let e =
            { Id = (if kind = Kind.Group then "g" else "p") + string w.Next
              Name = unique w parent "" (if name.Trim() = "" then (if kind = Kind.Group then "New group" else "New project") else name.Trim())
              Kind = kind
              Parent = parent
              Lines = (if kind = Kind.Project then newLines else 0)
              Seed = uint32 w.Next * 2654435761u }
        { Entries = w.Entries @ [ e ]; Next = w.Next + 1 }, e

    /// An entry under another name (trimmed; a blank name changes nothing).
    let rename (w: Workspace) (id: string) (name: string) : Workspace =
        match find w id with
        | Some e when name.Trim() <> "" ->
            let name' = unique w e.Parent id (name.Trim())
            { w with Entries = w.Entries |> List.map (fun x -> if x.Id = id then { x with Name = name' } else x) }
        | _ -> w

    /// An entry and everything below it gone, and which entries those were.
    let delete (w: Workspace) (id: string) : Workspace * string list =
        let gone = subtree w id
        { w with Entries = w.Entries |> List.filter (fun e -> not (List.contains e.Id gone)) }, (if (find w id).IsSome then gone else [])

    /// An entry one place up (`-1`) or down (`+1`) among its neighbours.
    let reorder (w: Workspace) (id: string) (delta: int) : Workspace =
        match find w id with
        | None -> w
        | Some e ->
            let sibs = children w e.Parent
            let i = sibs |> List.findIndex (fun s -> s.Id = id)
            let j = i + delta
            if j < 0 || j >= sibs.Length then w
            else
                let swapped = sibs |> List.mapi (fun k s -> if k = i then sibs.[j] elif k = j then sibs.[i] else s)
                // the neighbours go back to the places they had, in their new order
                let rec place (all: Entry list) (queue: Entry list) : Entry list =
                    match all, queue with
                    | [], _ -> []
                    | x :: rest, q :: qs when x.Parent = e.Parent -> q :: place rest qs
                    | x :: rest, _ -> x :: place rest queue
                { w with Entries = place w.Entries swapped }

    /// An entry into another group (`""`: the top level), at its end.  Not into itself or what is below it, not into a project: those change nothing.
    let move (w: Workspace) (id: string) (target: string) : Workspace =
        match find w id with
        | Some e when e.Parent <> target && not (List.contains target (subtree w id)) && (target = "" || (match find w target with Some t -> t.Kind = Kind.Group | None -> false)) ->
            let name' = unique w target id e.Name
            let moved = { e with Parent = target; Name = name' }
            { w with Entries = (w.Entries |> List.filter (fun x -> x.Id <> id)) @ [ moved ] }
        | _ -> w

    /// How many projects are in a group and below it, or 1 for a project.
    let projects (w: Workspace) (id: string) : int =
        subtree w id |> List.filter (fun i -> match find w i with Some e -> e.Kind = Kind.Project | None -> false) |> List.length

    /// Four projects in two groups: a holding with three companies, and an archive.  The first is the ledger of the single-page grid (a million lines of the same seed).
    let demo : Workspace =
        let g (id: string) (name: string) (parent: string) = { Id = id; Name = name; Kind = Kind.Group; Parent = parent; Lines = 0; Seed = 0u }
        let p (id: string) (name: string) (parent: string) (lines: int) (seed: uint32) = { Id = id; Name = name; Kind = Kind.Project; Parent = parent; Lines = lines; Seed = seed }
        { Entries =
            [ g "g1" "Acme Holding" ""
              p "p2" "Acme GmbH" "g1" 1000000 20261123u
              p "p3" "Acme Ltd" "g1" 250000 7u
              p "p4" "Acme Inc" "g1" 120000 11u
              g "g5" "Archive" ""
              p "p6" "Acme GmbH, closed year" "g5" 400000 2024u ]
          Next = 7 }
