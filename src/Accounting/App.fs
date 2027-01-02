namespace Accounting

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Gui

/// The single page as a program, and the host that runs it (`FSharp.Gui.Host`).  `clock` reads milliseconds: the host's `Gfx.now` in the browser, a stopwatch under .NET.
module App =
    let program (clock: unit -> float) : Program<Model, Msg> =
        { Update = fun m msg -> fst (Model.update clock m msg)
          Lift = UiMsg
          Unlift = (function UiMsg u -> Some u | _ -> None)
          Focus = fun _ _ -> None
          Theme = fun size _ -> View.themeFor size
          Fit = fun size m -> if size.X <> m.Viewport.X || size.Y <> m.Viewport.Y then Some(Resize size) else None
          View = fun ui size m -> View.view ui size m }

    /// The same page as a program of the one Elmish loop (`FSharp.Wasm.Elmish`): the model and its update as they are, with the commands that `Model.update` returns.
    let core (lines: int) (clock: unit -> float) : FSharp.Wasm.Elmish.Program<Model, Msg> =
        { Init = fun () -> Model.init lines clock
          Update = Model.update clock
          Subscribe = fun _ -> [] }

    /// What the host does for the application: hand a file to the person, and ask them for one (its text comes later).
    type Files =
        { Save: string -> string -> unit
          Open: string -> (string -> unit) -> unit }

    let private perform (files: Files) (dispatch: Msg -> unit) (cmd: FSharp.Wasm.Elmish.Cmd<Msg>) : unit =
        for c in FSharp.Wasm.Elmish.Cmd.flatten cmd do
            match c with
            | FSharp.Wasm.Elmish.Call(Services.OpenFile, accept, reply) -> files.Open accept (reply >> dispatch)
            | FSharp.Wasm.Elmish.Call(Services.SaveFile, text, _) -> files.Save "ledger.csv" text
            | _ -> failwith (sprintf "unhandled command (%d asked)" (List.length (FSharp.Wasm.Elmish.Cmd.asked c)))

    /// A host for a ledger of `lines` journal lines.  What the last message cost is `LastUpdateMs` (opening the lines behind a cell is one pass over the journal; turning the table builds the cube again).
    let create (text: ITextEngine) (lines: int) (clock: unit -> float) (files: Files) : Host<Model, Msg> =
        Host.ofCore text (program clock) (core lines clock) (perform files) clock
