namespace Accounting

open FSharp.Wasm.Frame

/// The charts of a ledger.
type Chart =
    | Flow
    | Accounts
    | Places

/// What the charts show, taken from the cubes, and which journal lines a pressed part of a chart is about.  No drawing.
module Report =

    let charts : (Chart * string)[] = [| Flow, "Money flow"; Accounts, "Accounts"; Places, "Places" |]

    /// What can be chosen as the year: all of them, or one.
    let years (facts: Facts) : string[] =
        let years = Ledger.years facts
        Array.append [| if years.Length = 2 then "Both years" else "All years" |] years

    /// The node of the periods for a choice of `years`: the total, or the year.
    let period (periods: Hierarchy) (year: int) : int = if year = 0 then 0 else periods.Nodes.[0].Children.[year - 1]

    /// Where the money comes from and where it goes, out of accounts × months: the groups of revenue into one, out of it the classes of costs and their groups, and what is left
    /// (the profit) or what was missing (the loss).
    let flow (cube: Cube) (measure: int) (period: int) : Network =
        let tree = cube.RowTree
        let value (node: int) : float = Cube.value cube measure node period
        let links = ResizeArray<string * string * float>()
        let mutable income = 0.0
        let mutable spent = 0.0
        for c in tree.Nodes.[0].Children do
            let cls = tree.Nodes.[c]
            if Cube.value cube 0 c 0 > 0.0 then
                for g in cls.Children do
                    let v = value g
                    income <- income + v
                    links.Add((tree.Nodes.[g].Label, "Money in", v))
            else
                // costs are booked against the result: they are negative in the cube
                let cost = -(value c)
                spent <- spent + cost
                links.Add(("Money in", cls.Label, cost))
                for g in cls.Children do links.Add((cls.Label, tree.Nodes.[g].Label, -(value g)))
        links.Add(if spent > income then ("Loss", "Money in", spent - income) else ("Money in", "Profit", income - spent))
        Network.make [] links

    /// The size of every account, out of accounts × months: what was booked on it, without its sign.
    let accounts (cube: Cube) (measure: int) (period: int) : float[] =
        Array.init cube.RowTree.Leaves (fun a -> abs (Cube.value cube measure cube.RowTree.LeafNodes.[a] period))

    /// The costs of every cost centre (rows) in every month, as positive numbers: the lines of revenue count nothing.  One pass over the lines.
    let costs (facts: Facts) : Cube =
        let account = facts.Dimensions.[Ledger.Accounts].Leaf
        let centre = facts.Dimensions.[Ledger.Centres]
        let month = facts.Dimensions.[Ledger.Periods]
        let revenue = Ledger.revenue facts
        let values = facts.Values |> Array.map (Array.mapi (fun i v -> if revenue.[account.[i]] then 0.0 else -v))
        Cube.build centre.Tree month.Tree facts.Measures [||] centre.Leaf month.Leaf values

    /// Every cost centre with its costs.
    let places (costs: Cube) (measure: int) (period: int) : (string * float)[] =
        costs.RowTree.LeafNodes |> Array.map (fun node -> costs.RowTree.Nodes.[node].Label, Cube.value costs measure node period)

    /// The node that a pressed part of a chart is about, as the dimension and the node.  A chart names what a part is about from the whole to the particular (a path such as
    /// "Revenue / Services" in a treemap, a label elsewhere); the last name that is a node counts.  `None` for what is none (the money in, the profit).
    let picked (facts: Facts) (chart: Chart) (names: string[]) : (int * int) option =
        let dim = match chart with Places -> Ledger.Centres | Flow | Accounts -> Ledger.Accounts
        let tree = facts.Dimensions.[dim].Tree
        let rec path (k: int) : string =
            let n = tree.Nodes.[k]
            if n.Parent = 0 then n.Label else path n.Parent + " / " + n.Label
        let nodeOf (name: string) : int option =
            tree.Nodes |> Array.tryFind (fun n -> n.Id > 0 && (n.Label = name || path n.Id = name)) |> Option.map (fun n -> n.Id)
        names |> Array.rev |> Array.tryPick nodeOf |> Option.map (fun node -> dim, node)

    /// The journal lines of a node in a period; of a cost centre only the costs, which is what the map shows.
    let lines (facts: Facts) (dim: int) (node: int) (period: int) : int[] =
        let found = Facts.entries facts dim node Ledger.Periods period
        if dim <> Ledger.Centres then found
        else
            let account = facts.Dimensions.[Ledger.Accounts].Leaf
            let revenue = Ledger.revenue facts
            found |> Array.filter (fun i -> not revenue.[account.[i]])
