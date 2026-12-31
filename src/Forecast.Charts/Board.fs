/// The charts of one forecast on the data graph (FSharp.Graphics.Charts.Live).  The numbers of each chart are a source; a change of a driver or of the scenario sets them, and only the
/// charts whose numbers are others are laid out again, their marks moving to the new places.  One object for one sheet: the page keeps it beside the forecast.
namespace ForecastApp.Charts

open FSharp.Math
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot
open FSharp.Graphics.Plot.Live
open FSharp.Wasm.Graph
open FSharp.Wasm.Forecast

type Kind =
    | RevenueAndEbitda
    | Cash
    | NetIncomeBridge
    | Scenarios

/// A chart and the numbers it is drawn from.  It is made when it is first shown (it grows in then), at the size asked for.
type private Live<'n when 'n: equality>(doc: Doc, first: 'n, draw: Theme -> 'n -> Spec) =
    let numbers = Source<'n>(doc.Engine, first, fun a b -> a = b)
    let mutable chart : LivePlot option = None
    let mutable size = Vec2.zero
    let mutable colors : Theme option = None

    member _.Set(n: 'n) : unit = numbers.Set n |> ignore

    member _.Scene(theme: Theme, w: float32, h: float32, now: float32) : Scene =
        let live =
            match chart with
            | Some c -> c
            | None ->
                let c = PlotLive.chart doc (PlotLive.spec doc (fun () -> draw theme numbers.Value)) theme w h now
                chart <- Some c
                size <- Vec2.create w h
                colors <- Some theme
                c
        if size.X <> w || size.Y <> h then
            size <- Vec2.create w h
            live.Resize(w, h) |> ignore
        if colors <> Some theme then
            colors <- Some theme
            live.View.Set { live.View.Peek with Theme = theme } |> ignore
        doc.Engine.Flush() |> ignore
        live.Scene.Value

    /// True when a frame is to be drawn.
    member _.Advance(now: float32) : bool =
        match chart with
        | Some c -> c.Advance now
        | None -> false

/// `alert` colours the month the cash runs out; the other colours are of the theme each scene is asked with.
type Board(forecast: Forecast, alert: FSharp.Math.Color) =
    let doc = Doc(1)
    let mutable forecast = forecast
    let mutable year = 0
    let mutable time = 0.0f
    /// A book of each scenario of one model: made again when a driver or a row changed (the model is another one), not when the page shows another scenario.
    let mutable books : (Model * (string * Forecast)[]) option = None

    let compared () : (string * Forecast)[] =
        match books with
        | Some(model, made) when obj.ReferenceEquals(model, forecast.Model) -> made
        | _ ->
            let model = forecast.Model
            let made = model.Scenarios |> Array.mapi (fun i s -> s.Name, Forecast.create model i)
            books <- Some(model, made)
            made

    let shown () : (string * Forecast)[] =
        let name = if forecast.Scenario < forecast.Model.Scenarios.Length then forecast.Model.Scenarios.[forecast.Scenario].Name else "Cash"
        [| name, forecast |]

    let performance = Live<Performance>(doc, Numbers.performance forecast, fun _ n -> Figures.performance n)
    let cash = Live<Balances>(doc, Numbers.balances (shown ()), fun _ n -> Figures.cash alert n)
    let bridge = Live<Bridge>(doc, Numbers.bridge forecast year, fun _ n -> Figures.bridge n)
    let scenarios = Live<Balances>(doc, Numbers.balances (compared ()), fun _ n -> Figures.scenarios n)

    let refresh () : unit =
        performance.Set(Numbers.performance forecast)
        cash.Set(Numbers.balances (shown ()))
        bridge.Set(Numbers.bridge forecast year)
        scenarios.Set(Numbers.balances (compared ()))
        doc.Engine.Flush() |> ignore

    /// After a driver, a row or the scenario changed: the forecast as it is now.
    member _.Follow(f: Forecast) : unit =
        forecast <- f
        refresh ()

    /// The year of the bridge (0 is the first).
    member _.Year
        with get () = year
        and set (y: int) =
            year <- max 0 (min (forecast.Layout.Years - 1) y)
            refresh ()

    /// The scene of a chart in a box of `w` by `h` in the colours of the page (`ChartTheme.ofTheme ui.Theme` of FSharp.Gui.Charts), with its hover card and its legend's switches.
    member _.Scene(kind: Kind, colors: Theme, w: float32, h: float32) : Scene =
        match kind with
        | RevenueAndEbitda -> performance.Scene(colors, w, h, time)
        | Cash -> cash.Scene(colors, w, h, time)
        | NetIncomeBridge -> bridge.Scene(colors, w, h, time)
        | Scenarios -> scenarios.Scene(colors, w, h, time)

    /// One frame at `now` (the host's clock in milliseconds): true when the page is to be drawn again.  A board at rest costs nothing.
    member _.Advance(now: float32) : bool =
        time <- now
        // every chart takes the frame: `||` would leave the later ones standing
        let a = performance.Advance now
        let b = cash.Advance now
        let c = bridge.Advance now
        let d = scenarios.Advance now
        a || b || c || d
