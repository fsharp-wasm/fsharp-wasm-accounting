/// The charts of a page on the data graph (FSharp.Graphics.Charts.Live): the page says what each shows, a `Spec`, every time it is built; a chart whose numbers are others is laid
/// out again and its marks move to their new places, one whose numbers are the same costs nothing.  One board for one sheet: the page keeps it beside the forecast.
namespace ForecastApp.Plots

open System.Collections.Generic
open FSharp.Math
open FSharp.Graphics.Scene
open FSharp.Graphics.Charts
open FSharp.Graphics.Plot
open FSharp.Graphics.Plot.Live
open FSharp.Wasm.Graph

module private Specs =
    /// Whether two specs draw the same.  The axes hold functions and have no equality; what they format is the rest.
    let same (a: Spec) (b: Spec) : bool =
        a.Title = b.Title && a.Categories = b.Categories && a.Series = b.Series && a.Annotations = b.Annotations && a.Horizontal = b.Horizontal

type private Live(doc: Doc, first: Spec, colors: Theme, w: float32, h: float32, now: float32) =
    let spec = Source<Spec>(doc.Engine, first, Specs.same)
    let plot = PlotLive.chart doc (PlotLive.spec doc (fun () -> spec.Value)) colors w h now

    member _.Plot : LivePlot = plot

    member _.Scene(figure: Spec, colors: Theme, w: float32, h: float32) : Scene =
        spec.Set figure |> ignore
        let view = plot.View.Peek
        if view.Size.X <> w || view.Size.Y <> h || view.Theme <> colors then
            plot.View.Set { view with Size = Vec2.create w h; Theme = colors } |> ignore
        doc.Engine.Flush() |> ignore
        plot.Scene.Value

type Board() =
    let doc = Doc(1)
    let charts = Dictionary<string, Live>()
    let mutable time = 0.0f

    /// The scene of the chart `key` showing `figure` in a box of `w` by `h`, in the colours of the page (`ChartTheme.ofTheme ui.Theme` of FSharp.Gui.Charts).  It answers the
    /// pointer (the card of a mark) and clicks (an item of the legend switches its series) itself.  A chart grows in when it is first shown.
    member _.Scene(key: string, figure: Spec, colors: Theme, w: float32, h: float32) : Scene =
        match charts.TryGetValue key with
        | true, chart -> chart.Scene(figure, colors, w, h)
        | _ ->
            let chart = Live(doc, figure, colors, w, h, time)
            charts.[key] <- chart
            chart.Scene(figure, colors, w, h)

    /// The chart of a key once it has been shown, for reading what it draws.
    member _.Chart(key: string) : LivePlot option =
        match charts.TryGetValue key with
        | true, chart -> Some chart.Plot
        | _ -> None

    /// One frame at `now` (the host's clock in milliseconds): true when the page is to be drawn again.  A board at rest costs nothing.
    member _.Advance(now: float32) : bool =
        time <- now
        // every chart takes the frame: stopping at the first that moves would leave the later ones standing
        let mutable due = false
        for chart in charts.Values do
            due <- chart.Plot.Advance now || due
        due
