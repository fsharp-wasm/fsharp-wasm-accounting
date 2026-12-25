/// The module that becomes AccountingWorkbench.wasm: the exports are what runtime/gfx.js (`mount`) calls, plus the counts and places that the page's tests read (a canvas has no DOM to read).
///   start()                         bind the canvas
///   onResize(w, h, ratio)           CSS size of the canvas and the device pixel ratio
///   onPointer(kind, x, y, button)   kind 0 down, 1 up, 2 move, 3 leave
///   onWheel(dx, dy)
///   onKey(kind)                     kind 0 down, 1 up; the key name is fetched with Gfx.pendingKey
///   onChord()                       a chord (Ctrl+C, Ctrl+V, Ctrl+Left ...), fetched with Gfx.pendingKey: a copy, a cut and a paste go through the clipboard, the others are keys
///   onText()                        what the person typed (the character, as the platform made it), fetched with Gfx.pendingKey; the glue sends characters here and the other keys to onKey
///   onFinger(finger)                what points, 1 a finger, 0 a mouse or a pen: a finger moves the table, a mouse selects in it
///   keyboard()                      asked after a tap of a finger: 1 where what has the focus is typed into, and the glue opens the on-screen keyboard
///   frame(nowMs)                    build, resolve, draw (when the workbench changed, an event was taken: see CanvasHost.Frame)
module Accounting.Browser.AccountingWorkbench

open FSharp.Math
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.Canvas
open FSharp.Gui
open FSharp.Wasm.Edit
open Accounting

/// All mutable state of the page, in one object (a module-level `let mutable` is a wasm global; this keeps it together).
type Page() =
    let text = CanvasTextEngine() :> ITextEngine
    let host = CanvasHost text
    let app = Workbench.start text Workspace.demo Gfx.now
    let mutable seen = -1
    // when a finger starts to write a cell: `?keyboard=second-tap` in the address, else with the first tap
    do app.Dispatch(WbTypeOn(TypeOn.ofName (Browser.Location.queryParam "keyboard")))
    // the tree, the open books and the plan of each are kept in the store that the address asks for (the browser's storage unless it says another): see `Keep.WorkbenchKeeper`
    let keep = Keep.WorkbenchKeeper(Browser.Stores.ofLocation "accounting-workbench/", app)

    member _.Open() = keep.Open()
    member _.Leave() = keep.Leave()
    member _.Writes = keep.Writes

    member _.App = app
    member _.Resize(w: float32, h: float32, r: float32) = host.Resize(w, h, r)
    member _.Input(evt: InputEvent) = host.Input evt
    /// The pointer is another one: the scene is built again before its event, so that it meets the handlers that know.
    member _.Finger(finger: bool) =
        app.Finger finger
        host.Invalidate()
    member _.Keyboard = Workbench.keyboard app.State.Focus app.Model
    member _.Size = Vec2.create host.Width host.Height

    /// A chord of the host: a copy and a cut put what is selected on the clipboard, a paste takes the clipboard's text, the others are keys (Ctrl+Left, Ctrl+Backspace, Ctrl+A).
    member this.Chord(name: string) =
        let copy () = Workbench.clipboardText app.Model |> Option.iter (fun t -> Browser.Clipboard.writeText t ignore ignore)
        match TextBuf.chord name with
        | Chord.Copy -> copy ()
        | Chord.Cut -> copy (); this.Input(KeyDown "Ctrl+X") |> ignore
        | Chord.Paste -> Browser.Clipboard.readText (fun t -> app.Dispatch(WbPaste t)) ignore
        | Chord.Press k -> this.Input(KeyDown k) |> ignore
    member _.Frame(nowMs: float) =
        keep.Frame nowMs
        // the workbench changes in `app.Dispatch`, which a handler calls; this keeps the picture true whatever calls Dispatch
        if app.Version <> seen then
            seen <- app.Version
            host.Invalidate()
        host.Frame(nowMs, false, 0.0f, fun time size -> app.Build(time, size))

    /// The centre of the n-th element of a kind, as the scene is drawn now: where a test clicks.  The kinds: 0 a row of the tree, 1 a tool of the explorer, 2 a tab of a book, 3 the close mark of a tab,
    /// 4 a button of the question before a delete, 5 an item of the navigation, 6 the name that is typed, 7 the way back from a book to the tree (a compact window).
    member this.Probe(kind: int, n: int) : Vec2 option =
        let scene = app.Build(0.0f, this.Size)
        let nodes = SemanticTree.collect (Resolve.resolve text 10000.0f scene)
        let wanted (s: Semantics) : bool =
            match kind with
            | 0 -> s.Role = Role.TreeItem
            | 1 -> s.Role = Role.Button && (s.Id.StartsWith "wb/tools/" || s.Id.StartsWith "wb/order/")
            | 2 -> s.Role = Role.Tab && s.Id.StartsWith "wb/books/" && not (s.Id.StartsWith "wb/books/close/")
            | 3 -> s.Role = Role.Button && s.Id.StartsWith "wb/books/close/"
            | 4 -> s.Role = Role.Button && s.Id.StartsWith "wb/confirm/"
            | 5 -> s.Role = Role.Tab && s.Id.StartsWith "shell/nav/"
            | 6 -> s.Role = Role.TextBox && s.Id = "wb/name"
            | _ -> s.Role = Role.Button && s.Id.StartsWith "wb/back/"
        let found = nodes |> Array.filter (fun n -> wanted n.Info && n.Visible)
        if n < 0 || n >= found.Length then None
        else
            let b = found.[n].Bounds
            Some(Vec2.create (b.X + b.W * 0.5f) (b.Y + b.H * 0.5f))

let private page = Page()

[<CompiledName("start")>]
let start () : unit =
    Gfx.init "gfx"
    page.Open()

/// The page is hidden or closed: what the autosave still waits to write is written at once.
[<CompiledName("onLeave")>]
let onLeave () : unit = page.Leave()

[<CompiledName("onResize")>]
let onResize (w: float) (h: float) (ratio: float) : unit = page.Resize(float32 w, float32 h, float32 ratio)

[<CompiledName("onPointer")>]
let onPointer (kind: int) (x: float) (y: float) (button: int) : unit =
    let p = Vec2.create (float32 x) (float32 y)
    let evt =
        match kind with
        | 0 -> PointerDown(p, button)
        | 1 -> PointerUp(p, button)
        | 2 -> PointerMove p
        | _ -> PointerLeave p
    page.Input evt |> ignore

[<CompiledName("onWheel")>]
let onWheel (dx: float) (dy: float) : unit = page.Input(Scroll(Vec2.create (float32 dx) (float32 dy))) |> ignore

[<CompiledName("onKey")>]
let onKey (kind: int) : unit =
    let key = Gfx.pendingKey ()
    page.Input(if kind = 0 then KeyDown key else KeyUp key) |> ignore

[<CompiledName("onFinger")>]
let onFinger (finger: int) : unit = page.Finger(finger <> 0)

[<CompiledName("keyboard")>]
let keyboard () : int = page.Keyboard

[<CompiledName("onText")>]
let onText () : unit = page.Input(TextInput(Gfx.pendingKey ())) |> ignore

[<CompiledName("onChord")>]
let onChord () : unit = page.Chord(Gfx.pendingKey ())

[<CompiledName("frame")>]
let frame (nowMs: float) : unit = page.Frame nowMs

// ── what the page's tests read ─────────────────────────────────────────────

/// How many projects there are in the tree, how many rows of it are on show, and which of them is selected (-1: none).
[<CompiledName("projects")>]
let projects () : int = Workspace.projects page.App.Model.Space ""

[<CompiledName("rowsShown")>]
let rowsShown () : int =
    let wb = page.App.Model
    (Tree.rows (Workbench.isOpen wb) (Workbench.nodes wb.Space)).Length

[<CompiledName("selectedRow")>]
let selectedRow () : int =
    let wb = page.App.Model
    Tree.indexOf (Tree.rows (Workbench.isOpen wb) (Workbench.nodes wb.Space)) wb.Selected

/// The books that are open, the place of the one on show among them (-1: none), and how many journal lines it holds (-1: none).
[<CompiledName("booksOpen")>]
let booksOpen () : int = page.App.Model.Books.Length

[<CompiledName("activeBook")>]
let activeBook () : int =
    let wb = page.App.Model
    match wb.Books |> List.tryFindIndex (fun b -> b.Project = wb.Active) with
    | Some i -> i
    | None -> -1

[<CompiledName("activeLines")>]
let activeLines () : int =
    let wb = page.App.Model
    match Workbench.book wb wb.Active with
    | Some b -> b.Ledger.Facts.Count
    | None -> -1

/// The name of the entry that is selected, a character at a time (a module cannot hand a string to its host: the length, then the UTF-16 unit at an index; -1 when there is none).
[<CompiledName("nameLength")>]
let nameLength () : int = match Workbench.selected page.App.Model with Some e -> e.Name.Length | None -> -1

[<CompiledName("nameAt")>]
let nameAt (i: int) : int =
    match Workbench.selected page.App.Model with
    | Some e when i >= 0 && i < e.Name.Length -> int e.Name.[i]
    | _ -> -1

/// 1 while a name is being typed, and how many characters have been typed (-1 when none is).
[<CompiledName("renaming")>]
let renaming () : int = match page.App.Model.Renaming with Some r -> r.Text.Length | None -> -1

/// Where the caret is in the name that is typed, and where the selection began (-1 when none is typed).
[<CompiledName("renameCaret")>]
let renameCaret () : int = match page.App.Model.Renaming with Some r -> r.Buf.Caret | None -> -1

[<CompiledName("renameAnchor")>]
let renameAnchor () : int = match page.App.Model.Renaming with Some r -> r.Buf.Anchor | None -> -1

/// Whether the command palette is open, how many commands it lists for its query, and the measure of the ledger on show (-1: none).
[<CompiledName("paletteOpen")>]
let paletteOpen () : bool = page.App.Model.Palette.IsSome

[<CompiledName("paletteHits")>]
let paletteHits () : int =
    let wb = page.App.Model
    match wb.Palette with
    | Some p -> (fst (Palette.hits Workbench.commands wb p)).Length
    | None -> -1

[<CompiledName("activeMeasure")>]
let activeMeasure () : int =
    let wb = page.App.Model
    match Workbench.book wb wb.Active with
    | Some b -> b.Ledger.Measure
    | None -> -1

/// How many times the workbench was written to its store, how many cells of the plan of the book on show hold something (-1: none), how many steps its log holds, and whether the status
/// bar says something that is no part of a ledger.
[<CompiledName("keepWrites")>]
let keepWrites () : int = page.Writes

[<CompiledName("activePlanCells")>]
let activePlanCells () : int =
    let wb = page.App.Model
    match Workbench.book wb wb.Active with
    | Some b -> Planning.count b.Ledger.G
    | None -> -1

[<CompiledName("activeLogged")>]
let activeLogged () : int =
    let wb = page.App.Model
    match Workbench.book wb wb.Active with
    | Some b -> b.Ledger.Logged
    | None -> -1

[<CompiledName("notice")>]
let notice () : int = page.App.Model.Notice.Length

[<CompiledName("deleting")>]
let deleting () : bool = page.App.Model.Deleting <> ""

/// Where the n-th element of a kind is (see `Page.Probe`): the x and the y of its centre, in canvas pixels, -1 when there is no such element.
[<CompiledName("probeX")>]
let probeX (kind: int) (n: int) : float = match page.Probe(kind, n) with Some p -> float p.X | None -> -1.0

[<CompiledName("probeY")>]
let probeY (kind: int) (n: int) : float = match page.Probe(kind, n) with Some p -> float p.Y | None -> -1.0

[<CompiledName("updateMs")>]
let updateMs () : float = page.App.LastUpdateMs
