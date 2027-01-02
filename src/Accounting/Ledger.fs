namespace Accounting

open FSharp.Wasm.Data
open FSharp.Wasm.Frame

/// A journal that is open: its lines as facts, and the day of the month of every line.
type Journal = { Facts: Facts; Days: byte[] }

/// The shape of a ledger (accounts, cost centres, months; booked and planned), and a ledger to look at: a chart of accounts, cost centres, two years of months, and journal lines made from a
/// seed.  The same lines under .NET and as WebAssembly GC, so a number in a test is the number on the page.
module Ledger =

    /// The dimensions of the facts, by number.
    [<Literal>]
    let Accounts = 0
    [<Literal>]
    let Centres = 1
    [<Literal>]
    let Periods = 2

    /// A class of accounts, the way its lines count in a result (revenue for it, costs against it), its first account number, and its groups.
    type private Class = { Name: string; Sign: float; First: int; Groups: (string * string[])[] }

    let private chart : Class[] =
        [| { Name = "Revenue"; Sign = 1.0; First = 4000
             Groups = [| "Product sales", [| "Domestic"; "EU"; "US"; "Asia"; "Other" |]
                         "Services", [| "Consulting"; "Support"; "Training"; "Projects"; "Other" |]
                         "Licences", [| "Subscription"; "Perpetual"; "OEM"; "Royalties"; "Other" |] |] }
           { Name = "Cost of sales"; Sign = -1.0; First = 5000
             Groups = [| "Materials", [| "Raw"; "Components"; "Packaging"; "Tooling"; "Scrap" |]
                         "Freight", [| "Inbound"; "Outbound"; "Customs"; "Insurance"; "Other" |]
                         "Production labour", [| "Direct"; "Overtime"; "Agency"; "Bonus"; "Other" |] |] }
           { Name = "Operating expenses"; Sign = -1.0; First = 6000
             Groups = [| "People", [| "Salaries"; "Social security"; "Pensions"; "Training"; "Recruiting" |]
                         "Premises", [| "Rent"; "Utilities"; "Cleaning"; "Repairs"; "Insurance" |]
                         "Marketing", [| "Advertising"; "Events"; "Content"; "Tools"; "Agencies" |]
                         "IT", [| "Hosting"; "Licences"; "Hardware"; "Support"; "Security" |]
                         "Travel", [| "Flights"; "Hotels"; "Meals"; "Rail"; "Other" |] |] }
           { Name = "Financial"; Sign = -1.0; First = 7000
             Groups = [| "Interest", [| "Loans"; "Deposits"; "Leasing"; "Fees"; "Other" |]
                         "Currency", [| "Gains"; "Losses"; "Hedging"; "Revaluation"; "Other" |] |] } |]

    /// The paths of the accounts (class, group, account), in the order of the chart: the order of the leaves.
    let accountPaths : string[][] =
        let out = ResizeArray<string[]>()
        for c in chart do
            for g in 0 .. c.Groups.Length - 1 do
                let name, accounts = c.Groups.[g]
                for a in 0 .. accounts.Length - 1 do
                    out.Add [| c.Name; name; string (c.First + g * 10 + a) + " " + accounts.[a] |]
        out.ToArray()

    /// +1 for an account of revenue, -1 for the others: what a line of that account does to the result.
    let private signs : float[] = [| for c in chart do for _, accounts in c.Groups do for _ in accounts -> c.Sign |]

    /// Which accounts (by leaf) are revenue: those of a class whose booked total is positive.  Income is booked positive and costs negative, whatever the chart calls them.
    let revenue (f: Facts) : bool[] =
        let d = f.Dimensions.[Accounts]
        let booked : float[] = Array.zeroCreate d.Tree.Leaves
        for i in 0 .. f.Count - 1 do booked.[d.Leaf.[i]] <- booked.[d.Leaf.[i]] + f.Values.[0].[i]
        let out : bool[] = Array.zeroCreate d.Tree.Leaves
        for c in d.Tree.Nodes.[0].Children do
            let cls = d.Tree.Nodes.[c]
            let mutable total = 0.0
            for a in cls.Lo .. cls.Hi - 1 do total <- total + booked.[a]
            for a in cls.Lo .. cls.Hi - 1 do out.[a] <- total > 0.0
        out

    let centrePaths : string[][] =
        [| [| "EMEA"; "Berlin" |]; [| "EMEA"; "Paris" |]; [| "EMEA"; "London" |]
           [| "Americas"; "New York" |]; [| "Americas"; "Austin" |]
           [| "APAC"; "Singapore" |]; [| "APAC"; "Tokyo" |] |]

    /// Where cost centres are (longitude, latitude), by name: a centre that is not here is not on the map.
    let centreLocations : (string * (float32 * float32))[] =
        [| "Berlin", (13.40f, 52.52f); "Paris", (2.35f, 48.86f); "London", (-0.13f, 51.51f)
           "New York", (-74.01f, 40.71f); "Austin", (-97.74f, 30.27f)
           "Singapore", (103.82f, 1.35f); "Tokyo", (139.69f, 35.68f) |]

    /// The months of `years` years from `first`, as year, quarter and month ("FY 2026", "Q3 2026", "Sep 2026").
    let periodPaths (first: int) (years: int) : string[][] =
        [| for y in first .. first + years - 1 do
             let year = string y
             for m in 0 .. 11 -> [| "FY " + year; "Q" + string (m / 3 + 1) + " " + year; Dates.monthNames.[m] + " " + year |] |]

    /// The years of a ledger, as they are written ("2025").
    let years (f: Facts) : string[] =
        let t = f.Dimensions.[Periods].Tree
        t.Nodes.[0].Children |> Array.map (fun y -> t.Nodes.[y].Label.Substring 3)

    /// The measures of a line: what was booked, and what was planned; both add up along the rows and the columns.
    let measures : Measure[] =
        [| { Name = "Actual"; OverRows = Sum; OverCols = Sum }
           { Name = "Budget"; OverRows = Sum; OverCols = Sum } |]

    /// Formulas over them: taken of the totals of a group, not of its lines.
    let formulas : (string * Expr)[] =
        [| "Variance", Sub(M "Actual", M "Budget")
           "Variance %", Div(Mul(Sub(M "Actual", M "Budget"), Num 100.0), M "Budget") |]

    /// `count` journal lines made from `seed`: an account, a cost centre, a month and an amount in whole cents (revenue counts for the result, costs against it), and what was
    /// planned for the line, 90 to 110 percent of it.
    let facts (count: int) (seed: uint32) : Facts =
        let accounts = Hierarchy.ofPaths accountPaths
        let centres = Hierarchy.ofPaths centrePaths
        let periods = Hierarchy.ofPaths (periodPaths 2025 2)
        let account : int[] = Array.zeroCreate count
        let centre : int[] = Array.zeroCreate count
        let period : int[] = Array.zeroCreate count
        let actual : float[] = Array.zeroCreate count
        let budget : float[] = Array.zeroCreate count
        let mutable s = seed
        for i in 0 .. count - 1 do
            s <- s * 1664525u + 1013904223u
            let r1 = int (s >>> 8)
            s <- s * 1664525u + 1013904223u
            let r2 = int (s >>> 8)
            s <- s * 1664525u + 1013904223u
            let r3 = int (s >>> 8)
            let a = r1 % accounts.Leaves
            account.[i] <- a
            centre.[i] <- r2 % centres.Leaves
            period.[i] <- (r2 / 7 + r1 / 13) % periods.Leaves
            let cents = 2000 + r3 % 250000
            let line = float cents / 100.0 * signs.[a]
            actual.[i] <- line
            budget.[i] <- floor (line * (0.90 + float (r3 / 4096 % 21) / 100.0) * 100.0 + 0.5) / 100.0
        { Count = count
          Dimensions = [| { Name = "Account"; Tree = accounts; Leaf = account }
                          { Name = "Cost centre"; Tree = centres; Leaf = centre }
                          { Name = "Period"; Tree = periods; Leaf = period } |]
          Measures = measures
          Values = [| actual; budget |] }

    /// The made-up ledger as a journal: the day of a line, from 1 to 28, is decided by its position.
    let journal (count: int) (seed: uint32) : Journal =
        { Facts = facts count seed; Days = Array.init count (fun i -> byte (1 + (i * 7) % 28)) }

    /// What a dimension calls one of its leaves (an account, a centre, a month).
    let leafLabel (f: Facts) (dim: int) (leaf: int) : string =
        let t = f.Dimensions.[dim].Tree
        t.Nodes.[t.LeafNodes.[leaf]].Label

    /// The date of a line: its month (the periods are whole years of months), and its day.
    let dateOf (f: Facts) (day: byte) (line: int) : string =
        let p = f.Dimensions.[Periods].Leaf.[line]
        let two (n: int) = (if n < 10 then "0" else "") + string n
        let label = leafLabel f Periods p
        label.Substring(label.Length - 4) + "-" + two (p % 12 + 1) + "-" + two (int day)
