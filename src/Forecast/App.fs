namespace ForecastApp

open FSharp.Graphics.Core
open FSharp.Gui

/// The forecast as a program, and the host that runs it.
module App =
    /// What the host does for the application: hand a file to the person, ask them for one (its text comes later), and say the time (milliseconds since 1970).
    type Ports =
        { Save: string -> string -> unit
          Pick: (string -> unit) -> unit
          Today: unit -> float }

    let private program (ports: Ports) (later: Msg -> unit) : Program<State, Msg> =
        { Update =
            fun m msg ->
                let msg =
                    match msg, m.Sheet with
                    | Download, Some s ->
                        ports.Save (Export.fileName s.Forecast.Model) (Export.csv s.Forecast)
                        msg
                    | ImportActuals, Some _ ->
                        ports.Pick(fun text -> later (Imported text))
                        msg
                    | Request move, Some s -> Advance { Move = move; At = ports.Today(); Scenario = s.Forecast.Model.Scenarios.[s.Forecast.Scenario].Name }
                    | _ -> msg
                State.update (Shell.isCompact m.Viewport) m msg
          Lift = UiMsg
          Unlift = (function UiMsg u -> Some u | _ -> None)
          Focus = fun _ _ -> None
          Theme = fun size _ -> View.themeFor size
          Fit = fun size m -> if size.X <> m.Viewport.X || size.Y <> m.Viewport.Y then Some(Resize size) else None
          View = fun ui size m -> View.view ui size m }

    /// `year` is the first year the start page offers; `clock` reads milliseconds for the frames.
    let create (text: ITextEngine) (year: int) (clock: unit -> float) (ports: Ports) : Host<State, Msg> =
        let mutable app : Host<State, Msg> option = None
        let host = Host(text, program ports (fun msg -> app |> Option.iter (fun a -> a.Dispatch msg)), State.init year, clock)
        app <- Some host
        host
