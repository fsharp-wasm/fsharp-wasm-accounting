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

    /// The same page as a program of the one Elmish loop (`FSharp.Wasm.Elmish`): the model and its update as they are, with the command that `Model.update` returns (none today) kept instead of dropped.
    let core (lines: int) (clock: unit -> float) : FSharp.Wasm.Elmish.Program<Model, Msg> =
        { Init = fun () -> Model.init lines clock
          Update = Model.update clock
          Subscribe = fun _ -> [] }

    /// A host for a ledger of `lines` journal lines.  What the last message cost is `LastUpdateMs` (opening the lines behind a cell is one pass over the journal; turning the table builds the cube again).
    /// A command is a fault here until the page asks one: there is nothing that performs it.
    let create (text: ITextEngine) (lines: int) (clock: unit -> float) : Host<Model, Msg> =
        Host.ofCore text (program clock) (core lines clock) (fun _ cmd -> failwith (sprintf "unhandled command (%d asked)" (List.length (FSharp.Wasm.Elmish.Cmd.asked cmd)))) clock
