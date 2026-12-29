/// The accounting workbench in a native window, keeping what a person did in files.
///
///   dotnet run --project src/Accounting.Desktop -- [--dir PATH] [--software] [--font PATH]
///   dotnet run --project src/Accounting.Desktop -- --script FILE --shot OUT.png [--dir PATH] [--font PATH]      (no window: a script of events, see `Script`)
///
/// What is kept lives in `--dir` (default: the application data folder of the user, `fsharp-wasm-accounting`): the arrangement of the workbench (`workbench`) and the plan of each book (`plan/<id>`),
/// one file for each, as `FSharp.Wasm.Store.Files` writes them.  F12 saves a screenshot next to them.
module Accounting.Desktop.Program

open System
open System.IO
open SkiaSharp
open FSharp.Graphics.Host
open FSharp.Wasm.Store
open FSharp.Wasm.Store.Files
open Accounting

/// The session as an application of the window: the keys and the mouse go to it, a frame is drawn by the painter.
type WindowApp(session: Session, painter: Painter, services: DesktopServices, dir: string, software: bool) =
    let mutable shots = 0
    interface IDesktopApp with
        member _.Raw(key, down) =
            if down && key = Silk.NET.Input.Key.F12 then
                let size = services.Size ()
                let struct (buf, len) = session.Frame()
                shots <- shots + 1
                let path = Path.Combine(dir, sprintf "screenshot-%d.png" shots)
                Directory.CreateDirectory dir |> ignore
                File.WriteAllBytes(path, painter.Png(int size.X, int size.Y, buf, len))
                printfn "saved %s" path
                true
            else false
        member _.Event e = session.Event e
        member _.Render(canvas, w, h, sx, sy) =
            session.Resize(float32 w, float32 h)
            let struct (buf, len) = session.Frame()
            painter.Draw(canvas, w, h, sx, sy, buf, len, software)
        member _.Title fps = sprintf "Accounting | %s | %.0f fps" dir fps
        member _.Closing() = session.Leave()

type Options =
    { Dir: string
      Software: bool
      Font: string option
      Script: string option
      Shot: string option }

let rec private parse (o: Options) (args: string list) : Options =
    match args with
    | [] -> o
    | "--dir" :: d :: t -> parse { o with Dir = d } t
    | "--software" :: t -> parse { o with Software = true } t
    | "--font" :: f :: t -> parse { o with Font = Some f } t
    | "--script" :: f :: t -> parse { o with Script = Some f } t
    | "--shot" :: f :: t -> parse { o with Shot = Some f } t
    | x :: _ -> failwithf "unknown argument '%s'" x

[<EntryPoint>]
let main argv =
    let defaults =
        { Dir = Path.Combine(Environment.GetFolderPath Environment.SpecialFolder.LocalApplicationData, "fsharp-wasm-accounting")
          Software = false; Font = None; Script = None; Shot = None }
    let o = parse defaults (List.ofArray argv)
    o.Font |> Option.iter (fun f -> Environment.SetEnvironmentVariable("FSG_FONT", f))
    let fonts = FontLocator.loadDefault ()
    let store = FileStore.create o.Dir
    let painter = Painter fonts
    match o.Script with
    | Some file ->
        // no window: the events of a script, the time of a manual clock, a PNG of what is on the screen at the end
        let clock = ManualClock()
        let session = Session(fonts, store, Workspace.demo, { Read = (fun () -> ""); Write = ignore }, (fun () -> clock.Now))
        match Script.parse (File.ReadAllText file) with
        | Error e -> eprintfn "%s: %s" file e; 2
        | Ok steps ->
            session.Open()
            Script.run session clock painter (steps @ (match o.Shot with Some p -> [ Shot p ] | None -> []))
            session.Leave()
            0
    | None ->
        let clock = Diagnostics.Stopwatch.StartNew()
        Window.run "Accounting" 1280 800 (fun services ->
            let clipboard : Clipboard = { Read = services.ReadClipboard; Write = services.WriteClipboard }
            let session = Session(fonts, store, Workspace.demo, clipboard, (fun () -> clock.Elapsed.TotalMilliseconds))
            session.Open()
            WindowApp(session, painter, services, o.Dir, o.Software) :> IDesktopApp)
