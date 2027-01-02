namespace Accounting

open System.Collections.Generic
open FSharp.Wasm.Data
open FSharp.Wasm.Frame

/// A journal as a file: a CSV with one line of the journal per record, under a first line that names the columns.  `account` is the path of the account, the levels separated by colons
/// (`Revenue:Product sales:4000 Domestic`, as ledger-cli writes it), `date` a day (`2026-03-31`, or `31.03.2026`), `amount` what was booked (income positive, costs negative); `cost centre`
/// (a path too) and `budget` may be left out.  Semicolons and a decimal comma, as a German spreadsheet writes, are read as well.
module JournalFile =

    let private columns = [| "account"; "cost centre"; "date"; "amount"; "budget" |]
    /// the cost centre of a line that names none
    [<Literal>]
    let private Unassigned = "Unassigned"
    /// how many wrong lines are said before the reading gives up
    [<Literal>]
    let private Problems = 5
    /// a ledger of more years than this has a date that was mistyped
    [<Literal>]
    let private MostYears = 50

    /// What tells one file from another (FNV-1a of its text): the plan of an opened ledger is kept under it.
    let fingerprint (text: string) : string =
        let mutable h = 2166136261u
        for c in text do h <- (h ^^^ uint32 c) * 16777619u
        string h

    let write (journal: Journal) : string =
        let f = journal.Facts
        let pathOf (dim: int) : int -> string =
            let d = f.Dimensions.[dim]
            let rec path (n: int) : string =
                let node = d.Tree.Nodes.[n]
                if node.Parent = 0 then node.Label else path node.Parent + ":" + node.Label
            let paths = d.Tree.LeafNodes |> Array.map path
            fun line -> paths.[d.Leaf.[line]]
        let account, centre = pathOf Ledger.Accounts, pathOf Ledger.Centres
        Array.init (f.Count + 1) (fun i ->
            if i = 0 then columns
            else
                let l = i - 1
                [| account l; centre l; Ledger.dateOf f journal.Days.[l] l; Format.editable f.Values.[0].[l]; Format.editable f.Values.[1].[l] |])
        |> Csv.write

    /// The texts of a column, each one once, by number, as they come.
    type private Texts() =
        let ids = Dictionary<string, int>()
        let all = ResizeArray<string>()
        member _.Id(text: string) : int =
            match ids.TryGetValue text with
            | true, i -> i
            | _ ->
                ids.[text] <- all.Count
                all.Add text
                all.Count - 1
        member _.All = all.ToArray()

    /// The paths, those that begin alike next to each other, in the order in which each beginning comes first.
    let rec private grouped (level: int) (paths: string[][]) : string[][] =
        if paths.Length <= 1 then paths
        else
            paths
            |> Array.groupBy (fun p -> if level < p.Length then p.[level] else "")
            |> Array.collect (fun (_, same) -> grouped (level + 1) same)

    /// The tree of the paths that `texts` write, and the leaf of every text.  The leaves go by `order` (accounts by their number, cost centres by name).
    let private hierarchy (what: string) (levels: int) (order: string[] -> string) (texts: string[]) : Result<Hierarchy * int[], string> =
        let joined (p: string[]) = String.concat ":" p
        let paths = texts |> Array.map (fun t -> t.Split(':') |> Array.map (fun part -> part.Trim()))
        let distinct = Dictionary<string, string[]>()
        for p in paths do distinct.[joined p] <- p
        let beginnings = HashSet<string>()
        for p in distinct.Values do
            for n in 1 .. p.Length - 1 do beginnings.Add(joined p.[0 .. n - 1]) |> ignore
        let wrong =
            distinct.Values
            |> Seq.tryPick (fun p ->
                if p |> Array.exists (fun part -> part = "") then Some "has an empty name"
                elif p.Length < levels then Some ("has fewer than " + string levels + " levels")
                elif beginnings.Contains(joined p) then Some "has lines of its own and accounts under it"
                else None
                |> Option.map (fun why -> what + " " + joined p + " " + why))
        match wrong with
        | Some why -> Error why
        | None ->
            let leaves =
                distinct.Values
                |> Seq.toArray
                |> Array.sortWith (fun a b ->
                    let first = compare (order a) (order b)
                    if first <> 0 then first else compare (joined a) (joined b))
                |> grouped 0
            let leafOf = Dictionary<string, int>()
            leaves |> Array.iteri (fun i p -> leafOf.[joined p] <- i)
            Ok(Hierarchy.ofPaths leaves, paths |> Array.map (fun p -> leafOf.[joined p]))

    let private amount (separator: char) (text: string) : float option =
        let t = text.Trim()
        Numbers.parseFloat (if separator = ';' then t.Replace(",", ".") else t) |> Option.filter Numbers.isFinite

    /// The journal of the records under a header: what every line says, or what is wrong with the first of those that say nothing.
    let private lines (separator: char) (records: string[][]) (columns: int) (account: int) (date: int) (booked: int) (centre: int option) (budget: int option) : Result<Journal, string> =
        let count = records.Length - 1
        let accounts, centres = Texts(), Texts()
        let accountOf : int[] = Array.zeroCreate count
        let centreOf : int[] = Array.zeroCreate count
        let month : int[] = Array.zeroCreate count
        let days : byte[] = Array.zeroCreate count
        let actual : float[] = Array.zeroCreate count
        let planned : float[] = Array.zeroCreate count
        let needed = [ Some account; Some date; Some booked; centre; budget ] |> List.choose id |> List.max
        let wrong = ResizeArray<string>()
        let mutable i = 0
        while i < count && wrong.Count < Problems do
            let r = records.[i + 1]
            let bad (why: string) = wrong.Add("line " + string (i + 2) + " " + why)
            if r.Length <= needed then bad "has fewer columns than the first"
            // an amount with a separator in it that is not in quotes would otherwise be read as another amount
            elif r.Length > columns && (r |> Array.skip columns |> Array.exists (fun c -> c.Trim() <> "")) then bad "has more columns than the first"
            else
                accountOf.[i] <- accounts.Id(r.[account].Trim())
                let named = match centre with Some c -> r.[c].Trim() | None -> ""
                centreOf.[i] <- centres.Id(if named = "" then Unassigned else named)
                (match Dates.tryParse r.[date] with
                 | Some day ->
                     let y, m, d = Dates.civil day
                     month.[i] <- y * 12 + m - 1
                     days.[i] <- byte d
                 | None -> bad ("has no date: " + r.[date]))
                (match amount separator r.[booked] with
                 | Some v -> actual.[i] <- v
                 | None -> bad ("has no amount: " + r.[booked]))
                match budget with
                | Some b when r.[b].Trim() <> "" ->
                    (match amount separator r.[b] with
                     | Some v -> planned.[i] <- v
                     | None -> bad ("has no budget: " + r.[b]))
                | _ -> ()
            i <- i + 1
        if wrong.Count > 0 then Error(String.concat "; " wrong)
        else
            let first, last = Array.min month / 12, Array.max month / 12
            if last - first >= MostYears then Error("the dates go from " + string first + " to " + string last)
            else
                match hierarchy "account" 2 (fun p -> p.[p.Length - 1]) accounts.All, hierarchy "cost centre" 1 (String.concat ":") centres.All with
                | Error why, _
                | _, Error why -> Error why
                | Ok(accountTree, accountLeaf), Ok(centreTree, centreLeaf) ->
                    let periods = Hierarchy.ofPaths (Ledger.periodPaths first (last - first + 1))
                    Ok { Facts =
                            { Count = count
                              Dimensions =
                                [| { Name = "Account"; Tree = accountTree; Leaf = accountOf |> Array.map (fun a -> accountLeaf.[a]) }
                                   { Name = "Cost centre"; Tree = centreTree; Leaf = centreOf |> Array.map (fun c -> centreLeaf.[c]) }
                                   { Name = "Period"; Tree = periods; Leaf = month |> Array.map (fun m -> m - first * 12) } |]
                              Measures = Ledger.measures
                              Values = [| actual; planned |] }
                         Days = days }

    /// The journal of a file, or why it is none.
    let read (text: string) : Result<Journal, string> =
        let firstLine = match text.IndexOf '\n' with -1 -> text | at -> text.Substring(0, at)
        let separator = if firstLine.Contains ";" then ';' else ','
        match Csv.parseWith separator text with
        | Error why -> Error why
        | Ok records when records.Length < 2 -> Error "the file has no lines of a journal"
        | Ok records ->
            let header = records.[0] |> Array.map (fun c -> c.Trim().ToLowerInvariant())
            let column (name: string) = Array.tryFindIndex (fun h -> h = name) header
            match column "account", column "date", column "amount" with
            | Some a, Some d, Some m -> lines separator records header.Length a d m (column "cost centre") (column "budget")
            | _ -> Error "the first line names the columns: account, date and amount, and cost centre and budget where there are"
