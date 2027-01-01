/// The module that becomes ForecastApp.wasm: the exports that runtime/gfx.js (`mount`) calls, and the counts the page's tests read (a canvas has no DOM).
module ForecastApp.Browser.Exports

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Canvas
open FSharp.Wasm.Edit
open FSharp.Wasm.Data
open ForecastApp

type Page() =
    let text = CanvasTextEngine() :> ITextEngine
    let host = CanvasHost text
    // a forecast is of what is coming: from October on the next year is offered.  The day is the host's clock, its calendar that of the core (the compiler has no DateTime yet:
    // known gap in its docs/STATUS.md)
    let app =
        let year, month, _ = Dates.civil (int (Browser.Timing.jsNow () / 86_400_000.0))
        App.create text (if month >= 10 then year + 1 else year) Gfx.now
            { Save = fun name csv -> Browser.Files.download name "text/csv" csv
              Pick = fun got -> Browser.Files.pick ".csv,text/csv" (fun _ text -> got text)
              Today = Browser.Timing.jsNow }
    let mutable seen = -1
    // the forecast is kept in the store that the address asks for (the browser's storage unless it says another)
    let keep = Keep.document (Browser.Stores.ofLocation "forecast/") "forecast" app

    member _.State = app.Model
    member _.Open() = keep.Open()
    member _.Leave() = keep.Leave()
    member _.Writes = keep.Writes
    member _.Resize(w: float32, h: float32, r: float32) = host.Resize(w, h, r)
    member _.Input(evt: InputEvent) = host.Input evt
    member _.Finger(finger: bool) =
        app.Finger finger
        host.Invalidate()
    member _.Keyboard = View.keyboard app.State.Focus app.Model
    member _.Frame(nowMs: float) =
        keep.Frame nowMs
        // a chart on its way to new numbers (or answering the pointer) is drawn again without the model having changed
        let moving = match app.Model.Sheet with Some s -> s.Charts.Advance(float32 nowMs) | None -> false
        if app.Version <> seen || moving then
            seen <- app.Version
            host.Invalidate()
        host.Frame(nowMs, false, 0.0f, fun time size -> app.Build(time, size))

let private page = Page()

[<CompiledName("start")>]
let start () : unit =
    Gfx.init "gfx"
    page.Open()

/// The page is being left: what has not been saved is saved now.
[<CompiledName("onLeave")>]
let onLeave () : unit = page.Leave()

/// How often the forecast was written to its store.
[<CompiledName("budget")>]
let budget () : int = match page.State.Sheet with Some s when s.Budget.IsSome -> 1 | _ -> 0

/// Where the budget is in its life: 0 draft, 1 in review, 2 approved.
[<CompiledName("stage")>]
let stage () : int =
    match page.State.Sheet with
    | Some s -> (match Cycle.stage s.Journal with Cycle.Draft -> 0 | Cycle.InReview -> 1 | Cycle.Approved -> 2)
    | None -> 0

/// How many months of rows have an actual.
[<CompiledName("actuals")>]
let actuals () : int = match page.State.Sheet with Some s -> s.Variances.Length | None -> 0

/// Whether the table shows the differences to the budget.
[<CompiledName("comparing")>]
let comparing () : int = match page.State.Sheet with Some s when s.Variance -> 1 | _ -> 0

[<CompiledName("writes")>]
let writes () : int = page.Writes

[<CompiledName("onResize")>]
let onResize (w: float) (h: float) (ratio: float) : unit = page.Resize(float32 w, float32 h, float32 ratio)

[<CompiledName("onPointer")>]
let onPointer (kind: int) (x: float) (y: float) (button: int) : unit =
    let p = Vec2.create (float32 x) (float32 y)
    let evt =
        match kind with
        | 0 -> PointerDown(p, button)
        | 1 -> PointerUp(p, button)
        | 2 -> PointerMove p
        | _ -> PointerLeave p
    page.Input evt |> ignore

[<CompiledName("onWheel")>]
let onWheel (dx: float) (dy: float) : unit = page.Input(Scroll(Vec2.create (float32 dx) (float32 dy))) |> ignore

[<CompiledName("onKey")>]
let onKey (kind: int) : unit =
    let key = Gfx.pendingKey ()
    page.Input(if kind = 0 then KeyDown key else KeyUp key) |> ignore

[<CompiledName("onText")>]
let onText () : unit = page.Input(TextInput(Gfx.pendingKey ())) |> ignore

[<CompiledName("onChord")>]
let onChord () : unit =
    match TextBuf.chord (Gfx.pendingKey ()) with
    | Chord.Press k -> page.Input(KeyDown k) |> ignore
    | _ -> ()

[<CompiledName("onFinger")>]
let onFinger (finger: int) : unit = page.Finger(finger <> 0)

[<CompiledName("keyboard")>]
let keyboard () : int = page.Keyboard

[<CompiledName("frame")>]
let frame (nowMs: float) : unit = page.Frame nowMs

/// Whether a forecast has been made.
[<CompiledName("made")>]
let made () : bool = page.State.Sheet.IsSome

[<CompiledName("rowsShown")>]
let rowsShown () : int = match page.State.Sheet with Some s -> (State.rows s).Length | None -> 0

[<CompiledName("colsShown")>]
let colsShown () : int = match page.State.Sheet with Some s -> (State.cols s).Length | None -> 0

[<CompiledName("scenario")>]
let scenario () : int = match page.State.Sheet with Some s -> s.Forecast.Scenario | None -> -1

[<CompiledName("problems")>]
let problems () : int = match page.State.Sheet with Some s -> s.Problems.Length | None -> -1

/// 0 the table, 1 the key values, 2 the set-up, 3 the checks.
[<CompiledName("onPage")>]
let onPage () : int = match page.State.Sheet with Some s -> (match s.Page with Table -> 0 | Overview -> 1 | SetUp -> 2 | Checks -> 3 | PlanActual -> 4) | None -> -1

/// Whether a month ends with less than no cash.
[<CompiledName("runsOut")>]
let runsOut () : bool = match page.State.Sheet with Some s -> s.Shortfall.IsSome | None -> false

/// Whether a cell is opened.
[<CompiledName("writing")>]
let writing () : bool = match page.State.Sheet with Some s -> s.Target.IsSome | None -> false

/// The changes that can be taken back.
[<CompiledName("steps")>]
let steps () : int = match page.State.Sheet with Some s -> s.Past.Length | None -> 0
