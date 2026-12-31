namespace ForecastApp

open FSharp.Graphics.Core
open FSharp.Gui

/// The forecast as a program, and the host that runs it.
module App =
    let program : Program<State, Msg> =
        { Update = fun m msg -> State.update (Shell.isCompact m.Viewport) m msg
          Lift = UiMsg
          Unlift = (function UiMsg u -> Some u | _ -> None)
          Focus = fun _ _ -> None
          Theme = fun size _ -> View.themeFor size
          Fit = fun size m -> if size.X <> m.Viewport.X || size.Y <> m.Viewport.Y then Some(Resize size) else None
          View = fun ui size m -> View.view ui size m }

    /// `year` is the first year the start page offers; `clock` reads milliseconds.
    let create (text: ITextEngine) (year: int) (clock: unit -> float) : Host<State, Msg> = Host(text, program, State.init year, clock)
