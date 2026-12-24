namespace Accounting.Desktop

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Render
open FSharp.Graphics.Host
open FSharp.Gui
open FSharp.Wasm.Edit
open FSharp.Wasm.Store
open Accounting

/// The clipboard of the system, as the session needs it.
type Clipboard = { Read: unit -> string; Write: string -> unit }

/// The accounting workbench as a program under .NET: the application of the browser (`Workbench`), the text shaped by GlyphAura, the frame made by the same `Stage` that every host of the scene graph
/// uses, and what a person did kept in a `Store` (`Keep.WorkbenchKeeper`: files, here).  It has no window of its own: the window, or a script, gives it events and the time and takes the frames.
type Session(fonts: FontStore, store: Store, space: Workspace, clipboard: Clipboard, now: unit -> float) =
    let text = GlyphAuraTextEngine fonts :> ITextEngine
    let app = Workbench.start text space now
    let keep = Keep.WorkbenchKeeper(store, app)
    let stage = Stage(text, 1280.0f, 800.0f)
    let mutable size = Vec2.create 1280.0f 800.0f
    let mutable framed = -1

    member _.App = app
    /// How many times what is kept was written (a test of the autosave counts it).
    member _.Writes = keep.Writes

    /// Read what was kept: the tree, the open books and their plans (see `Keep.WorkbenchKeeper`).
    member _.Open() : unit = keep.Open()

    member _.Resize(w: float32, h: float32) : unit =
        size <- Vec2.create w h
        stage.Resize(w, h)

    /// The next frame: what is kept is looked after (written a moment after the last change), then the scene of the workbench as it is now, as the command stream that a painter draws.
    member _.Frame() : struct (byte[] * int) =
        keep.Frame(now ())
        framed <- app.Version
        stage.Frame(app.Build(float32 (now ()), size))

    /// A pointer, the wheel, a key or text goes to the handlers of the last frame; a key or a press that follows an event which already changed the workbench within the same frame meets
    /// the handlers of the state it is meant for (the frame is made again first), as the host of a browser does.
    member this.Input(e: InputEvent) : unit =
        let discrete = (match e with KeyDown _ | KeyUp _ | TextInput _ | PointerDown _ | PointerUp _ -> true | _ -> false)
        if discrete && app.Version <> framed then this.Frame() |> ignore
        stage.Input e |> ignore

    /// An editing chord: a copy and a cut put what is selected on the clipboard, a paste takes the clipboard's text, the others are keys (Ctrl+Left, Ctrl+Backspace, Ctrl+A).
    member this.Chord(name: string) : unit =
        let copy () = Workbench.clipboardText app.Model |> Option.iter clipboard.Write
        match TextBuf.chord name with
        | Chord.Copy -> copy ()
        | Chord.Cut -> copy (); this.Input(KeyDown "Ctrl+X")
        | Chord.Paste -> app.Dispatch(WbPaste(clipboard.Read()))
        | Chord.Press k -> this.Input(KeyDown k)

    member this.Event(e: DesktopEvent) : unit =
        match e with
        | DesktopEvent.Input i -> this.Input i
        | DesktopEvent.Chord c -> this.Chord c

    /// The window is closing: what waits is written now.
    member _.Leave() : unit = keep.Leave()
