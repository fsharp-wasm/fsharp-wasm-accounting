namespace ForecastApp

open FSharp.Graphics.Core
open FSharp.Gui

/// The forecast as a program, and the host that runs it.
module App =
    /// `save` hands a file to the person: its name and its text.
    let program (save: string -> string -> unit) (today: unit -> float) : Program<State, Msg> =
        { Update =
            fun m msg ->
                let msg =
                    match msg, m.Sheet with
                    | Download, Some s ->
                        save (Export.fileName s.Forecast.Model) (Export.csv s.Forecast)
                        msg
                    | Request move, Some s -> Advance { Move = move; At = today (); Scenario = s.Forecast.Model.Scenarios.[s.Forecast.Scenario].Name }
                    | _ -> msg
                State.update (Shell.isCompact m.Viewport) m msg
          Lift = UiMsg
          Unlift = (function UiMsg u -> Some u | _ -> None)
          Focus = fun _ _ -> None
          Theme = fun size _ -> View.themeFor size
          Fit = fun size m -> if size.X <> m.Viewport.X || size.Y <> m.Viewport.Y then Some(Resize size) else None
          View = fun ui size m -> View.view ui size m }

    /// `year` is the first year the start page offers; `clock` reads milliseconds for the frames, `today` those since 1970 for the journal.
    let create (text: ITextEngine) (year: int) (clock: unit -> float) (today: unit -> float) (save: string -> string -> unit) : Host<State, Msg> =
        Host(text, program save today, State.init year, clock)
