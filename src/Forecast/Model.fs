/// The state of the forecast and what a message does to it.  The `Forecast` is one mutable book over an immutable `Model` (FSharp.Wasm.Forecast): what a view shows of it
/// (folded rows, open columns, the scenario) is kept here.
namespace ForecastApp

open FSharp.Math
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Wasm.Forecast

/// How deep the time axis stands open.
type Depth =
    | Years
    | Quarters
    | Months

type Page =
    | Table
    | Values
    | Checks

/// What the first page asks before a forecast is made.
type Setup = { Template: string; Name: TextBuf; Year: int }

type Sheet =
    { Forecast: Forecast
      /// Codes of the rows that are folded
      Folded: Set<string>
      /// Keys of the columns that are open
      Open: Set<string>
      Grid: Grid.State
      Page: Page
      ScenarioOpen: bool
      /// Found when the book changes, not on every frame
      Problems: Problem[]
      /// The first month that ends with less than no cash, as its column says it
      Shortfall: string option }

type State =
    { Setup: Setup
      Sheet: Sheet option
      Viewport: Vec2
      Drawer: bool }

type Msg =
    | UiMsg of UiMsg
    | Resize of Vec2
    | PickTemplate of string
    | NameText of string
    | NameCaret of int * bool
    | SetYear of int
    | Create
    | Restart
    | Show of Page
    | Drawer of bool
    | ToggleRow of int
    | ToggleCol of int
    | SetDepth of Depth
    | FoldAll of bool
    | GridState of Grid.State
    | ToggleScenarios
    | Scenario of int
    | Key of name: string * shift: bool
    | Typed of string

module State =
    let months = 36

    let init (year: int) : State =
        { Setup = { Template = "products"; Name = TextBuf.create "My company"; Year = year }
          Sheet = None
          Viewport = Vec2.create 1200.0f 800.0f
          Drawer = false }

    /// The rows and the columns that are on show, as their indices in the forecast.
    let rows (s: Sheet) : int[] = Row.visible s.Forecast.Model.Rows (fun code -> Set.contains code s.Folded)
    /// The opening column is there when a row on show has an opening to say: the statements of a period have none.
    let cols (s: Sheet) : int[] =
        let visible = Layout.visible s.Forecast.Layout (fun key -> Set.contains key s.Open)
        if rows s |> Array.exists (fun r -> s.Forecast.Model.Rows.[r].Opening <> "") then visible
        else visible |> Array.filter (fun c -> s.Forecast.Layout.Cols.[c].Span <> Span.Opening)

    let private openAt (l: Layout) (depth: Depth) : Set<string> =
        match depth with
        | Years -> Set.empty
        | Quarters -> Set.ofList [ for y in 0 .. l.Years - 1 -> l.Cols.[Layout.yearCol l y].Key ]
        | Months ->
            Set.ofList
                [ for y in 0 .. l.Years - 1 -> l.Cols.[Layout.yearCol l y].Key
                  for q in 0 .. l.Quarters - 1 -> l.Cols.[Layout.quarterCol l q].Key ]

    /// The sections a new forecast shows folded: the statements a person reads first are open.
    let private foldedAtStart = [ "Drivers"; "Stock"; "BalanceSheet"; "CashFlow" ]

    /// What has to be found anew when a number changes.
    let private checkedSheet (s: Sheet) : Sheet =
        let f = s.Forecast
        let shortfall =
            match f.Codes.TryGetValue "cash" with
            | true, row ->
                seq { 1 .. f.Layout.Months }
                |> Seq.map Layout.monthCol
                |> Seq.tryFind (fun col -> Forecast.number f row col < -0.5)
                |> Option.map (fun col -> f.Layout.Cols.[col].Label)
            | _ -> None
        { s with Problems = Forecast.problems f; Shortfall = shortfall }

    let private sheet (compact: bool) (m: State) (setup: Setup) : Sheet =
        let name = setup.Name.Text.Trim()
        let model = Templates.make setup.Template (if name = "" then "My company" else name) setup.Year months
        let f = Forecast.create model 0
        // a phone shows the years; a wider window has the quarters of the first year too
        let opened = if compact then Set.empty else Set.ofList [ f.Layout.Cols.[Layout.yearCol f.Layout 0].Key ]
        { Forecast = f
          Folded = Set.ofList foldedAtStart
          Open = opened
          Grid = Grid.start
          Page = Table
          ScenarioOpen = false
          Problems = [||]
          Shortfall = None }
        |> checkedSheet

    let private toggle (key: string) (set: Set<string>) : Set<string> = if Set.contains key set then Set.remove key set else Set.add key set

    let private onSheet (change: Sheet -> Sheet) (m: State) : State = { m with Sheet = m.Sheet |> Option.map change }

    /// The key of a list that is open closes it, the others move in the table.
    let private onKey (name: string) (s: Sheet) : Sheet =
        if s.ScenarioOpen && name = "Escape" then { s with ScenarioOpen = false } else s

    let update (compact: bool) (m: State) (msg: Msg) : State =
        match msg with
        | UiMsg _ -> m
        | Resize size -> { m with Viewport = size }
        | PickTemplate id -> { m with Setup = { m.Setup with Template = id } }
        | NameText t -> { m with Setup = { m.Setup with Name = TextBuf.create (TextBuf.line t) } }
        | NameCaret(i, extend) -> { m with Setup = { m.Setup with Name = TextBuf.moveTo i extend m.Setup.Name } }
        | SetYear y -> { m with Setup = { m.Setup with Year = max 1990 (min 2100 y) } }
        | Create -> { m with Sheet = Some(sheet compact m m.Setup) }
        | Restart -> { m with Sheet = None; Drawer = false }
        | Show page -> { onSheet (fun s -> { s with Page = page; ScenarioOpen = false }) m with Drawer = false }
        | Drawer isOpen -> { m with Drawer = isOpen }
        | ToggleRow i ->
            m |> onSheet (fun s ->
                let visible = rows s
                if i < visible.Length then { s with Folded = toggle s.Forecast.Model.Rows.[visible.[i]].Code s.Folded } else s)
        | ToggleCol i ->
            m |> onSheet (fun s ->
                let visible = cols s
                if i < visible.Length then { s with Open = toggle s.Forecast.Layout.Cols.[visible.[i]].Key s.Open } else s)
        | SetDepth d -> m |> onSheet (fun s -> { s with Open = openAt s.Forecast.Layout d })
        | FoldAll fold ->
            m |> onSheet (fun s ->
                let all = s.Forecast.Model.Rows
                let groups = [ for i in 0 .. all.Length - 1 do if Row.hasChildren all i then all.[i].Code ]
                { s with Folded = if fold then Set.ofList groups else Set.empty })
        | GridState g -> m |> onSheet (fun s -> { s with Grid = g })
        | ToggleScenarios -> m |> onSheet (fun s -> { s with ScenarioOpen = not s.ScenarioOpen })
        | Scenario i ->
            m |> onSheet (fun s ->
                checkedSheet { s with Forecast = Forecast.useScenario s.Forecast i; ScenarioOpen = false })
        | Key(name, shift) ->
            match m.Sheet with
            | Some _ -> m |> onSheet (onKey name)
            | None when name = "Enter" -> { m with Sheet = Some(sheet compact m m.Setup) }
            | None ->
                match TextBuf.key shift name m.Setup.Name with
                | Some buf -> { m with Setup = { m.Setup with Name = buf } }
                | None -> m
        | Typed text ->
            match m.Sheet with
            | Some _ -> m
            | None -> { m with Setup = { m.Setup with Name = TextBuf.typed text m.Setup.Name } }
