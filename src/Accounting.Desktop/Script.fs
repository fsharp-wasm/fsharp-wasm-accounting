namespace Accounting.Desktop

open System
open System.IO
open FSharp.Math
open FSharp.Graphics.Scene
open FSharp.Graphics.Host

/// A clock that moves when it is told to: a script (and a test) decides how much time has passed, so that the autosave and the caret are the same on every run.
type ManualClock() =
    let mutable ms = 0.0
    member _.Now = ms
    member _.Advance(by: float) = ms <- ms + by

/// A step of a script: what a person would do at the window, and what to look at.
type Step =
    | Size of width: int * height: int
    | Click of x: float32 * y: float32
    | Key of string
    | Type of string
    | Chord of string
    | Wait of ms: float
    | Shot of path: string

/// A script of events for the session, and a way to see what they did without a window: `--script FILE --shot OUT.png`.  One step to a line (`#` starts a comment):
///
///     size 1280 800        the size of the window
///     click 120 240        a press and a release of the left button at a place
///     key Enter            a key under the name of a browser's `key`: Enter, ArrowDown, Backspace, Tab, Escape, " " (the space is written as `space`)
///     type Acme Ltd        text, as typed
///     chord Ctrl+K         an editing chord: Ctrl+C, Ctrl+V, Ctrl+Shift+Left, …  (Ctrl+Z is `key Undo`)
///     wait 800             the time passes, in frames of 100 ms (what is kept is written after a quiet moment)
///     shot out.png         the window as a PNG
module Script =

    let parse (text: string) : Result<Step list, string> =
        let one (n: int) (line: string) : Result<Step option, string> =
            let line = line.TrimEnd('\r')
            if line.Trim() = "" || line.TrimStart().StartsWith "#" then Ok None
            else
                let word, rest = (match line.Trim().IndexOf ' ' with -1 -> line.Trim(), "" | i -> line.Trim().Substring(0, i), line.Trim().Substring(i + 1))
                let nums () = rest.Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries) |> Array.map (fun s -> match Double.TryParse(s, Globalization.NumberStyles.Float, Globalization.CultureInfo.InvariantCulture) with | true, v -> Some v | _ -> None)
                let bad (why: string) = Error("line " + string n + ": " + why)
                match word with
                | "size" -> (match nums () with [| Some w; Some h |] -> Ok(Some(Size(int w, int h))) | _ -> bad "size takes a width and a height")
                | "click" -> (match nums () with [| Some x; Some y |] -> Ok(Some(Click(float32 x, float32 y))) | _ -> bad "click takes x and y")
                | "key" -> if rest = "" then bad "key takes a name" else Ok(Some(Key(if rest = "space" then " " else rest)))
                | "type" -> Ok(Some(Type rest))
                | "chord" -> if rest = "" then bad "chord takes a name" else Ok(Some(Chord rest))
                | "wait" -> (match nums () with [| Some ms |] when ms >= 0.0 -> Ok(Some(Wait ms)) | _ -> bad "wait takes milliseconds")
                | "shot" -> if rest = "" then bad "shot takes a file" else Ok(Some(Shot rest))
                | other -> bad ("a step that is no " + other)
        let steps = text.Split('\n') |> Array.mapi (fun i l -> one (i + 1) l)
        match steps |> Array.tryPick (fun r -> match r with Error e -> Some e | Ok _ -> None) with
        | Some e -> Error e
        | None -> Ok(steps |> Array.choose (fun r -> match r with Ok s -> s | Error _ -> None) |> List.ofArray)

    /// Run the steps on a session.  Every event is followed by a frame, so that the next one meets the handlers of the state it is meant for, and the time of a `wait` passes in frames.
    let run (session: Session) (clock: ManualClock) (painter: Painter) (steps: Step list) : unit =
        let mutable w, h = 1280, 800
        let frame () = session.Frame()
        session.Resize(float32 w, float32 h)
        frame () |> ignore
        for step in steps do
            match step with
            | Size(nw, nh) ->
                w <- nw; h <- nh
                session.Resize(float32 w, float32 h)
                frame () |> ignore
            | Click(x, y) ->
                let at = Vec2.create x y
                for e in [ PointerMove at; PointerDown(at, 0); PointerUp(at, 0) ] do
                    session.Input e
                    frame () |> ignore
            | Key name ->
                session.Input(KeyDown name); frame () |> ignore
                session.Input(KeyUp name); frame () |> ignore
            | Type text ->
                for c in text do
                    session.Input(TextInput(string c))
                    frame () |> ignore
            | Chord name -> session.Chord name; frame () |> ignore
            | Wait ms ->
                let mutable left = ms
                while left > 0.0 do
                    let by = min 100.0 left
                    clock.Advance by
                    frame () |> ignore
                    left <- left - by
            | Shot path ->
                let struct (buf, len) = frame ()
                File.WriteAllBytes(path, painter.Png(w, h, buf, len))
