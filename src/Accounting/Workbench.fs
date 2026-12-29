namespace Accounting

open FSharp.Math
open FSharp.Wasm.Frame
open FSharp.Wasm.Edit
open FSharp.Wasm.Icons
open FSharp.Graphics.Core
open FSharp.Graphics.Scene
open FSharp.Graphics.SceneDsl
open FSharp.Graphics.Icons
open FSharp.Gui

/// The ledger of one project: made when the project is opened, dropped when its tab is closed.
type Book = { Project: string; Ledger: Model }

/// The name of an entry being typed.  It starts out selected as a whole: the first character typed replaces it, and Backspace takes all of it away; the caret moves and the selection
/// extends as in any line of text (`TextBuf`).
type Renaming =
    { Target: string; Buf: TextBuf }
    member r.Text = r.Buf.Text
    member r.Selected = TextBuf.hasSelection r.Buf

/// The accounting workbench: the shell of the gui library around a tree of projects (groups and the companies in them) and the books that are open, each with the ledger of the single-page grid.
type Workbench =
    { Space: Workspace
      /// the entry of the tree that is selected, "" for none
      Selected: string
      /// the groups that are open
      Opened: string list
      Books: Book list
      /// the project whose book is on show, "" for none
      Active: string
      Renaming: Renaming option
      /// the command palette (Ctrl+K), when it is open, and where the focus returns when it closes (the tree row it was opened from; none: the ledger's keys)
      Palette: PaletteState option
      PaletteFrom: string option
      /// the entry that waits for a second word before it is deleted, "" for none
      Deleting: string
      /// how far the tree is scrolled, in pixels
      Scrolled: float32
      Drawer: bool
      /// a compact window shows the tree or the book, never both
      Browsing: bool
      Window: Vec2
      /// something for the status bar that is no part of a ledger (the saved workbench could not be opened)
      Notice: string
      /// the size of the page of a ledger: what is left of the window beside the tree and under the strip of the books
      BookSize: Vec2
      /// the settings of every ledger, of those that are opened later too
      Settings: Settings
      /// whether the screen's own pointer is a finger, as the host first said it: the ledgers are told, those that are opened later too
      Thumb: bool voption
      Shift: bool }

type WbMsg =
    | Gui of UiMsg
    /// the window and the page of a ledger have this size now
    | Fit of window: Vec2 * book: Vec2
    /// a row of the tree: a project opens its book
    | Pick of string
    | Flip of string
    | Show of string
    | CloseBook of string
    | AddProject
    | AddGroup
    | BeginRename
    | NameText of string
    | OpenPalette
    /// from the explorer: the focus returns to its tree row
    | OpenPaletteFrom of string option
    | ClosePalette
    /// the caret goes to this place of the name (a press in it), and with `true` the selection is extended to it (a drag)
    | NameCaret of int * bool
    /// a text from the clipboard: into the name that is typed, or into the ledger on show
    | WbPaste of string
    | CommitRename
    | CancelRename
    | AskDelete
    | ConfirmDelete
    | CancelDelete
    | MoveUp
    | MoveDown
    | Indent
    | Outdent
    | Scrolled of float32
    | Drawer of bool
    | Browse of bool
    /// a message of the ledger of a project
    | InBook of string * Msg
    /// what the host sets, for every ledger
    | WbConfigure of Settings
    /// a key that the toolkit did not take, and whether the focus is in the explorer (the tree, its tools, the name that is typed)
    | WbKey of string * bool
    | WbText of string * bool
    /// the text that was saved for this workbench (the host loaded it): its tree and its open books take the place of the ones that it started with
    | WbRestore of string
    /// something for the status bar that the host knows (the workbench could not be saved)
    | WbNotify of string

module Workbench =

    // ── where things are ───────────────────────────────────────────────────

    /// The navigation is the pictures only below this width.
    let private collapsedBelow = 900.0f

    /// The frame, as far as the places depend on it.
    let private placing (window: Vec2) : Shell.Frame =
        { Shell.make "" [] "" ignore with Collapsed = window.X < collapsedBelow }

    /// What the page of the shell is, for a window.
    let area (window: Vec2) : Rect = Shell.content (placing window) window

    /// The tree is a third of the page, between 280 and 336 pixels; a compact window gives it the whole page.
    let explorerWidth (window: Vec2) : float32 =
        let a = area window
        if Shell.isCompact window then a.W else max 240.0f (min 336.0f (a.W * 0.4f))

    /// The theme of a window: a phone is touched.
    let themeFor (window: Vec2) : Theme = View.themeFor window

    /// What is above the page of a ledger: the strip of the books, and in a compact window the row that leads back to the tree.
    let private above (th: Theme) (window: Vec2) : float32 =
        (th.ControlHeight + 4.0f) + (if Shell.isCompact window then max th.Target th.ControlHeight + 8.0f else 0.0f)

    /// The size of the page of a ledger for a window.
    let bookSize (th: Theme) (window: Vec2) : Vec2 =
        let a = area window
        let w = if Shell.isCompact window then a.W else a.W - explorerWidth window
        Vec2.create (max 200.0f w) (max 120.0f (a.H - above th window))

    // ── the model ──────────────────────────────────────────────────────────

    let init (space: Workspace) : Workbench =
        { Space = space
          Selected = ""
          Opened = space.Entries |> List.filter (fun e -> e.Kind = Kind.Group) |> List.map (fun e -> e.Id)
          Books = []
          Active = ""
          Renaming = None
          Palette = None
          PaletteFrom = None
          Deleting = ""
          Scrolled = 0.0f
          Drawer = false
          Browsing = true
          Window = Vec2.create 1280.0f 800.0f
          Notice = ""
          BookSize = bookSize Theme.dark (Vec2.create 1280.0f 800.0f)
          Settings = Settings.standard
          Thumb = ValueNone
          Shift = false }

    let isOpen (wb: Workbench) (id: string) : bool = List.contains id wb.Opened

    /// What is kept of the workbench besides the plans of its books (see `Arrangement`).
    let arrangement (wb: Workbench) : Arrangement =
        { Space = wb.Space; Opened = wb.Opened; Books = wb.Books |> List.map (fun b -> b.Project); Active = wb.Active; Selected = wb.Selected }

    let book (wb: Workbench) (id: string) : Book option = wb.Books |> List.tryFind (fun b -> b.Project = id)

    let selected (wb: Workbench) : Entry option = Workspace.find wb.Space wb.Selected

    /// The entry just before this one among its neighbours, when it is a group: the one that "indent" moves it into.
    let private previousGroup (w: Workspace) (e: Entry) : string option =
        let sibs = Workspace.children w e.Parent
        match sibs |> List.findIndex (fun s -> s.Id = e.Id) with
        | 0 -> None
        | i -> (let p = sibs.[i - 1] in if p.Kind = Kind.Group then Some p.Id else None)

    /// What can be done with the entry that is selected.
    let canUp (wb: Workbench) : bool =
        match selected wb with
        | Some e -> (Workspace.children wb.Space e.Parent).Head.Id <> e.Id
        | None -> false

    let canDown (wb: Workbench) : bool =
        match selected wb with
        | Some e -> (List.last (Workspace.children wb.Space e.Parent)).Id <> e.Id
        | None -> false

    let canIndent (wb: Workbench) : bool =
        match selected wb with
        | Some e -> (previousGroup wb.Space e).IsSome
        | None -> false

    let canOutdent (wb: Workbench) : bool =
        match selected wb with
        | Some e -> e.Parent <> ""
        | None -> false

    let private idle (wb: Workbench) : bool = wb.Renaming.IsNone && wb.Deleting = ""

    /// The groups that have to be open for an entry to be on show, opened.
    let private reveal (wb: Workbench) (id: string) : Workbench =
        { wb with Opened = Workspace.ancestors wb.Space id |> List.fold (fun opened g -> if List.contains g opened then opened else g :: opened) wb.Opened }

    // ── update ─────────────────────────────────────────────────────────────

    let private mapBook (wb: Workbench) (id: string) (f: Model -> Model) : Workbench =
        { wb with Books = wb.Books |> List.map (fun b -> if b.Project = id then { b with Ledger = f b.Ledger } else b) }

    let private update1 (clock: unit -> float) (m: Model) (msg: Msg) : Model = fst (Model.update clock m msg)

    /// The book of a project, made when it is not open yet: the ledger of its lines and its seed, at the size of the page.
    let private openBook (clock: unit -> float) (wb: Workbench) (e: Entry) : Workbench =
        if (book wb e.Id).IsSome then wb
        else
            let pointer = wb.Thumb |> ValueOption.toList |> List.map (UiMsg.Finger >> UiMsg)
            let ledger = [ Resize wb.BookSize; Configure wb.Settings ] @ pointer |> List.fold (update1 clock) (fst (Model.initWith e.Lines e.Seed clock))
            { wb with Books = wb.Books @ [ { Project = e.Id; Ledger = ledger } ] }

    /// A saved workbench taken up: the tree, the groups that are open, the books (made as they are when a project is opened, so that their plans can come after) and the one on show.  A workbench
    /// that has a book open or a name being typed is refused: what a person did while the saved text was on its way is not thrown away, and the text is kept by the host.
    let private restore (clock: unit -> float) (wb: Workbench) (text: string) : Workbench =
        if not wb.Books.IsEmpty || wb.Renaming.IsSome then { wb with Notice = "The saved workbench was not opened: something had been done already." }
        else
            match Arrangement.decode text with
            | Error e -> { wb with Notice = "The saved workbench could not be read: " + e + "." }
            | Ok l ->
                let space = { wb with Space = l.Space; Opened = l.Opened; Selected = l.Selected; Notice = "" }
                let opened = l.Books |> List.fold (fun w id -> match Workspace.find l.Space id with Some e -> openBook clock w e | None -> w) space
                { opened with Active = l.Active; Browsing = l.Active = "" }

    /// What is typed into a name is applied when another thing is asked for.
    let private commitRename (wb: Workbench) : Workbench =
        match wb.Renaming with
        | Some r -> { wb with Space = Workspace.rename wb.Space r.Target r.Text; Renaming = None }
        | None -> wb

    let private beginRename (wb: Workbench) : Workbench =
        match selected wb with
        | Some e when idle wb -> { wb with Renaming = Some { Target = e.Id; Buf = TextBuf.selectedAll e.Name } }
        | _ -> wb

    /// A new entry in the group that is selected (or beside the project that is): selected, on show, and waiting for its name.
    let private add (clock: unit -> float) (wb: Workbench) (kind: Kind) : Workbench =
        if not (idle wb) then wb
        else
            let parent = Workspace.home wb.Space wb.Selected
            let space, e = Workspace.add wb.Space kind parent ""
            let wb1 = reveal { wb with Space = space; Selected = e.Id } e.Id
            // the tools are in the explorer: a compact window that adds an entry is still showing it, and the name is typed there
            beginRename (if kind = Kind.Project then { (openBook clock wb1 e) with Active = e.Id } else wb1)

    let private pick (clock: unit -> float) (wb: Workbench) (id: string) : Workbench =
        let wb = commitRename wb
        match Workspace.find wb.Space id with
        | Some e when e.Kind = Kind.Project -> { (openBook clock wb e) with Selected = id; Active = id; Browsing = false }
        | Some _ -> { wb with Selected = id }
        | None -> wb

    /// The project of the book that was opened last, "" when none is open.
    let private lastProject (books: Book list) : string =
        match List.rev books with
        | b :: _ -> b.Project
        | [] -> ""

    let private closeBook (wb: Workbench) (id: string) : Workbench =
        let books = wb.Books |> List.filter (fun b -> b.Project <> id)
        { wb with Books = books; Active = (if wb.Active = id then lastProject books else wb.Active) }

    let private delete (wb: Workbench) : Workbench =
        match Workspace.find wb.Space wb.Deleting with
        | None -> { wb with Deleting = "" }
        | Some e ->
            let space, gone = Workspace.delete wb.Space e.Id
            let books = wb.Books |> List.filter (fun b -> not (List.contains b.Project gone))
            { wb with
                Space = space
                Deleting = ""
                Selected = e.Parent
                Opened = wb.Opened |> List.filter (fun g -> not (List.contains g gone))
                Books = books
                Active = (if List.contains wb.Active gone then lastProject books else wb.Active) }

    let private arrange (wb: Workbench) (f: Workspace -> Entry -> Workspace) : Workbench =
        match selected wb with
        | Some e when idle wb -> reveal { wb with Space = f wb.Space e } e.Id
        | _ -> wb

    let private renameKey (wb: Workbench) (r: Renaming) (k: string) : Workbench =
        match k with
        | "Enter" -> commitRename wb
        | "Escape" -> { wb with Renaming = None }
        | _ -> (match TextBuf.key wb.Shift k r.Buf with Some b -> { wb with Renaming = Some { r with Buf = b } } | None -> wb)      // a longer name is a key of the keyboard (Down, Tab), not text

    let private same (a: Vec2) (b: Vec2) : bool = a.X = b.X && a.Y = b.Y

    let private bookOn (wb: Workbench) : bool = wb.Active <> "" && (book wb wb.Active).IsSome

    /// A ledger is being written into (a cell of the plan, a corrected amount): its keys are the text's, not the commands'.
    let private writing (wb: Workbench) : bool =
        match book wb wb.Active with
        | Some b -> b.Ledger.Editing.IsSome || b.Ledger.Correcting.IsSome
        | None -> false

    /// What the workbench can do, once: the explorer, the ledger on show, the window.  The palette (Ctrl+K), the keys and the help read this list; a new command is one entry.  Plain letters are
    /// not keys of a command here: they start a cell of the plan.
    let commands : Command<Workbench, WbMsg> list =
        let icon (g: Icon) : float32 -> Color -> Scene = fun size c -> IconScene.view size c g
        let inBook (m: Msg) : Workbench -> WbMsg = fun wb -> InBook(wb.Active, m)
        let projects (wb: Workbench) = idle wb
        let selectedProject (wb: Workbench) = idle wb && (selected wb).IsSome
        [ yield Commands.make "project" "Projects" "New project" [] (fun _ -> AddProject) |> Commands.withIcon (icon Lucide.filePlus) |> Commands.whenEnabled projects
          yield Commands.make "group" "Projects" "New group" [] (fun _ -> AddGroup) |> Commands.withIcon (icon Lucide.folderPlus) |> Commands.whenEnabled projects
          yield Commands.make "rename" "Projects" "Rename the selected entry" [] (fun _ -> BeginRename) |> Commands.withIcon (icon Lucide.pencil) |> Commands.whenEnabled selectedProject
          yield Commands.make "delete" "Projects" "Delete the selected entry" [] (fun _ -> AskDelete) |> Commands.withIcon (icon Lucide.trash2) |> Commands.whenEnabled selectedProject
          yield Commands.make "up" "Projects" "Move the entry up" [] (fun _ -> MoveUp) |> Commands.withIcon (icon Lucide.arrowUp) |> Commands.whenEnabled (fun wb -> selectedProject wb && canUp wb)
          yield Commands.make "down" "Projects" "Move the entry down" [] (fun _ -> MoveDown) |> Commands.withIcon (icon Lucide.arrowDown) |> Commands.whenEnabled (fun wb -> selectedProject wb && canDown wb)
          yield Commands.make "indent" "Projects" "Move the entry into the group above" [] (fun _ -> Indent) |> Commands.withIcon (icon Lucide.indentIncrease) |> Commands.whenEnabled (fun wb -> selectedProject wb && canIndent wb)
          yield Commands.make "outdent" "Projects" "Move the entry out of its group" [] (fun _ -> Outdent) |> Commands.withIcon (icon Lucide.indentDecrease) |> Commands.whenEnabled (fun wb -> selectedProject wb && canOutdent wb)
          yield Commands.make "undo" "Edit" "Undo the last step of the plan" [ "Ctrl+Z" ] (inBook Undo) |> Commands.withIcon (icon Lucide.undo2) |> Commands.whenEnabled bookOn
          yield Commands.make "redo" "Edit" "Redo" [ "Ctrl+Y" ] (inBook Redo) |> Commands.withIcon (icon Lucide.redo2) |> Commands.whenEnabled bookOn
          for i in 0 .. Pivots.all.Length - 1 do
              yield Commands.make ("pivot-" + string i) "View" ("Table: " + Pivots.all.[i].Title) [] (inBook (SetPivot i)) |> Commands.whenEnabled bookOn
                    |> Commands.whenActive (fun wb -> (match book wb wb.Active with Some b -> b.Ledger.Pivot = i | None -> false))
          for i in 0 .. Model.measureCount - 1 do
              yield Commands.make ("measure-" + string i) "View" ("Measure: " + Model.measureName i) [] (inBook (SetMeasure i)) |> Commands.whenEnabled bookOn
                    |> Commands.whenActive (fun wb -> (match book wb wb.Active with Some b -> b.Ledger.Measure = i | None -> false))
          yield Commands.make "fill-down" "Edit" "Fill down: the first row of the selection into the rest" [ "Ctrl+D" ] (inBook (Key "Ctrl+D")) |> Commands.withIcon (icon Lucide.arrowDown) |> Commands.whenEnabled bookOn
          yield Commands.make "fill-right" "Edit" "Fill right: the first column of the selection into the rest" [ "Ctrl+R" ] (inBook (Key "Ctrl+R")) |> Commands.withIcon (icon Lucide.indentIncrease) |> Commands.whenEnabled bookOn
          yield Commands.make "open-all" "View" "Open every row and column" [] (inBook (Fold true)) |> Commands.whenEnabled bookOn
          yield Commands.make "fold-all" "View" "Fold every row and column" [] (inBook (Fold false)) |> Commands.whenEnabled bookOn
          yield Commands.make "close-book" "View" "Close the book on show" [] (fun wb -> CloseBook wb.Active) |> Commands.whenEnabled bookOn
          yield Commands.make "palette" "Help" "Command palette" [ "Ctrl+K" ] (fun _ -> OpenPalette) |> Commands.withIcon (icon Lucide.command) ]

    /// The name the host gives a chord that a command is shown under: Ctrl+Z reaches the module as `Undo`, Ctrl+Y as `Redo`.
    let private chordName (k: string) : string =
        match k with
        | "Undo" -> "Ctrl+Z"
        | "Redo" -> "Ctrl+Y"
        | other -> other

    let rec update (clock: unit -> float) (wb: Workbench) (msg: WbMsg) : Workbench =
        match msg with
        | Gui(UiMsg.Shift v) -> { wb with Shift = v }
        | Gui(UiMsg.Finger f) when wb.Thumb.IsNone ->
            { wb with Thumb = ValueSome f; Books = wb.Books |> List.map (fun b -> { b with Ledger = update1 clock b.Ledger (UiMsg(UiMsg.Finger f)) }) }
        | Gui _ -> wb
        | Fit(window, size) ->
            if same size wb.BookSize && same window wb.Window then wb
            else
                let resized = if same size wb.BookSize then wb else { wb with Books = wb.Books |> List.map (fun b -> { b with Ledger = update1 clock b.Ledger (Resize size) }) }
                { resized with Window = window; BookSize = size }
        | WbConfigure s -> { wb with Settings = s; Books = wb.Books |> List.map (fun b -> { b with Ledger = update1 clock b.Ledger (Configure s) }) }
        | WbRestore text -> restore clock wb text
        | WbNotify text -> { wb with Notice = text }
        | Pick id -> pick clock wb id
        | Flip id -> { wb with Opened = (if isOpen wb id then wb.Opened |> List.filter (fun g -> g <> id) else id :: wb.Opened) }
        | Show id -> (match book wb id with Some _ -> reveal { (commitRename wb) with Active = id; Selected = id } id | None -> wb)
        | CloseBook id -> closeBook wb id
        | AddProject -> add clock wb Kind.Project
        | AddGroup -> add clock wb Kind.Group
        | BeginRename -> beginRename wb
        | OpenPalette -> if wb.Renaming.IsNone then { wb with Palette = Some Palette.start } else wb
        | ClosePalette -> { wb with Palette = None }
        | OpenPaletteFrom back -> update clock { wb with PaletteFrom = back } OpenPalette
        | NameText t -> (match wb.Renaming with Some r -> { wb with Renaming = Some { r with Buf = TextBuf.create t } } | None -> wb)
        | NameCaret(i, extend) -> (match wb.Renaming with Some r -> { wb with Renaming = Some { r with Buf = TextBuf.moveTo i extend r.Buf } } | None -> wb)
        | WbPaste t ->
            (match wb.Renaming with
             | Some r -> { wb with Renaming = Some { r with Buf = TextBuf.insert t r.Buf } }
             | None -> if wb.Deleting = "" && wb.Active <> "" then update clock wb (InBook(wb.Active, Pasted t)) else wb)
        | CommitRename -> commitRename wb
        | CancelRename -> { wb with Renaming = None }
        | AskDelete -> (match selected wb with Some e when idle wb -> { wb with Deleting = e.Id } | _ -> wb)
        | ConfirmDelete -> delete wb
        | CancelDelete -> { wb with Deleting = "" }
        | MoveUp -> arrange wb (fun w e -> Workspace.reorder w e.Id -1)
        | MoveDown -> arrange wb (fun w e -> Workspace.reorder w e.Id 1)
        | Indent ->
            (match selected wb |> Option.bind (previousGroup wb.Space) with
             | Some g -> arrange wb (fun w e -> Workspace.move w e.Id g)
             | None -> wb)
        | Outdent -> arrange wb (fun w e -> if e.Parent = "" then w else Workspace.move w e.Id (match Workspace.find w e.Parent with Some p -> p.Parent | None -> ""))
        | Scrolled y -> { wb with Scrolled = y }
        | Drawer o -> { wb with Drawer = o }
        | Browse b -> { wb with Browsing = b }
        | InBook(id, m) -> mapBook wb id (fun l -> update1 clock { l with Shift = wb.Shift } m)
        | WbText(t, _) when wb.Palette.IsSome -> { wb with Palette = Some(Palette.text t wb.Palette.Value) }
        | WbText(t, inExplorer) ->
            // what a person typed, as the platform made it (an umlaut, an AltGr character): into the name, or as the character that it is into the ledger on show
            (match wb.Renaming with
             | Some r -> { wb with Renaming = Some { r with Buf = TextBuf.typed t r.Buf } }
             | None -> if wb.Deleting = "" && not inExplorer && wb.Active <> "" then update clock wb (InBook(wb.Active, Key t)) else wb)
        | WbKey(k, inExplorer) ->
            match wb.Palette with
            | Some p ->
                (match Palette.key wb.Shift commands wb k p with
                 | PaletteOutcome.Stay p2 -> { wb with Palette = Some p2 }
                 | PaletteOutcome.Close -> { wb with Palette = None }
                 | PaletteOutcome.Do m -> update clock { wb with Palette = None } m)
            | None ->
            // a command of the list that has this key, when no text is being written (the palette itself is always at hand)
            let command = if (wb.Renaming.IsNone && wb.Deleting = "" && not (writing wb)) || k = "Ctrl+K" then Commands.resolve commands wb (chordName k) else None
            match command with
            | Some OpenPalette -> update clock wb (OpenPaletteFrom(if inExplorer then Some("wb/tree/" + wb.Selected) else None))
            | Some m -> update clock wb m
            | None ->
            match wb.Renaming with
            | Some r -> renameKey wb r k
            | None ->
                if wb.Deleting <> "" then
                    (match k with
                     | "Escape" -> update clock wb CancelDelete
                     | "Delete" -> update clock wb ConfirmDelete
                     | _ -> wb)
                elif inExplorer then
                    (match k with
                     | "F2" -> beginRename wb
                     | "Delete" -> update clock wb AskDelete
                     | _ -> wb)
                elif wb.Active <> "" then update clock wb (InBook(wb.Active, Key k))
                else wb

    /// Where the keyboard focus goes when a message changed the mode: into the name that is typed, onto the safe button of a question, back on the tree when one of them is over.  The host applies it.
    let focusRequest (before: Workbench) (after: Workbench) : string option =
        match before.Renaming, after.Renaming with
        | None, Some _ -> Some "wb/name"
        | Some _, None -> Some("wb/tree/" + after.Selected)
        | _ ->
            if before.Deleting = "" && after.Deleting <> "" then Some "wb/confirm/cancel"
            elif before.Deleting <> "" && after.Deleting = "" then Some("wb/tree/" + after.Selected)
            elif before.Palette.IsNone && after.Palette.IsSome then Some Palette.id
            elif before.Palette.IsSome && after.Palette.IsNone then after.PaletteFrom
            else None

    // ── view ───────────────────────────────────────────────────────────────

    let private clip (w: float32) (h: float32) (s: Scene) : Scene = Clip(Rect.create 0.0f 0.0f w h, s)

    /// The workspace as the nodes of the tree widget: a project says how many lines its books hold, a group how many projects are in it.
    let nodes (w: Workspace) : Tree.Node list =
        let rec below (parent: string) : Tree.Node list =
            Workspace.children w parent
            |> List.map (fun e ->
                { Id = e.Id
                  Label = e.Name
                  Detail = (if e.Kind = Kind.Project then Format.count (int64 e.Lines) else string (Workspace.projects w e.Id))
                  Children = (if e.Kind = Kind.Group then below e.Id else []) })
        below ""

    /// The tools above the tree: what is done with the entry that is selected, and how it is arranged.
    let private tools (ui: Ui<WbMsg>) (wb: Workbench) : Toolbar.Entry list * Toolbar.Entry list =
        let free = idle wb
        let on = free && (selected wb).IsSome
        let tool (id: string) (label: string) (g: Icon) (enabled: bool) (msg: WbMsg) = Toolbar.item id label (View.icon g) enabled (fun () -> ui.Send msg)
        [ tool "project" "New project" Lucide.filePlus free AddProject
          tool "group" "New group" Lucide.folderPlus free AddGroup
          Toolbar.Separator
          tool "rename" "Rename" Lucide.pencil on BeginRename
          tool "delete" "Delete" Lucide.trash2 on AskDelete ],
        [ tool "up" "Move up" Lucide.arrowUp (on && canUp wb) MoveUp
          tool "down" "Move down" Lucide.arrowDown (on && canDown wb) MoveDown
          tool "indent" "Move into the group above" Lucide.indentIncrease (on && canIndent wb) Indent
          tool "outdent" "Move out of its group" Lucide.indentDecrease (on && canOutdent wb) Outdent ]

    /// The question that waits for an answer before an entry and everything in it is deleted.
    let private confirmation (ui: Ui<WbMsg>) (wb: Workbench) (w: float32) : Scene * float32 =
        let th = ui.Theme
        match Workspace.find wb.Space wb.Deleting with
        | None -> Empty, 0.0f
        | Some e ->
            let projects = Workspace.projects wb.Space e.Id
            let open' = Workspace.subtree wb.Space e.Id |> List.filter (fun i -> (book wb i).IsSome) |> List.length
            let line = th.FontSize * 1.5f
            let said = "Delete " + e.Name + "?"
            let what =
                (if e.Kind = Kind.Group then string projects + (if projects = 1 then " project goes with it" else " projects go with it") else "Its ledger goes with it")
                + (if open' > 0 then ", and what was planned in the open books" else "")
            let h = 12.0f + line * 2.0f + 8.0f + th.ControlHeight + 12.0f
            let danger = Button.view ui "wb/confirm/delete" { Button.make "Delete" (fun () -> ui.Send ConfirmDelete) with Variant = Button.Danger }
            let cancel = Button.view ui "wb/confirm/cancel" { Button.make "Cancel" (fun () -> ui.Send CancelDelete) with Variant = Button.Secondary }
            Semantic(Semantics.create "wb/confirm" Role.Region ("Delete " + e.Name),
                     Group [ rectangle { bounds 8.0f 0.0f (w - 16.0f) h; radius th.Radius; fill th.SurfaceRaised }
                             shift 20.0f 12.0f (clip (w - 40.0f) line (Text(said, Ui.textStyle ui th.FontSize th.Text)))
                             shift 20.0f (12.0f + line) (clip (w - 40.0f) line (Text(what, Ui.textStyle ui (th.FontSize - 1.0f) th.TextMuted)))
                             shift 20.0f (12.0f + line * 2.0f + 8.0f) danger
                             shift (20.0f + th.PadX * 2.0f + Ui.textWidth ui th.FontSize "Delete" + th.Gap) (12.0f + line * 2.0f + 8.0f) cancel ]), h

    /// The tree of projects with what is done to it: the tools, the name or the question when there is one, and the tree itself, scrolled.
    let private explorer (ui: Ui<WbMsg>) (wb: Workbench) (w: float32) (h: float32) : Scene =
        let th = ui.Theme
        let side = Toolbar.toolSize ui
        let rowH = side + 8.0f
        let (project, order) = tools ui wb
        // one row of tools when both groups fit beside each other, two when they do not
        let wa, wo = Toolbar.width ui project, Toolbar.width ui order
        let oneRow = wa + 12.0f + wo + 16.0f <= w
        let bars =
            Group [ shift 8.0f 4.0f (Toolbar.view ui "wb/tools" "Projects" project)
                    (if oneRow then shift (8.0f + wa + 12.0f) 4.0f (Toolbar.view ui "wb/order" "Arrange" order)
                     else shift 8.0f (4.0f + rowH) (Toolbar.view ui "wb/order" "Arrange" order)) ]
        let barsH = if oneRow then rowH else rowH * 2.0f
        let extra, extraH =
            match wb.Renaming with
            | Some r ->
                let field =
                    TextField.viewEditing ui "wb/name" "Name" (fun t -> ui.Send(NameText t)) (fun i extend -> ui.Send(NameCaret(i, extend)))
                        { Value = r.Text; Placeholder = "Name"; Width = w - 16.0f; Height = 0.0f; Caret = r.Buf.Caret; Anchor = r.Buf.Anchor; Active = true }
                shift 8.0f 0.0f field, th.ControlHeight + 8.0f
            | None ->
                let s, eh = confirmation ui wb w
                s, (if eh > 0.0f then eh + 8.0f else 0.0f)
        let top = barsH + extraH
        let tree =
            Tree.view ui "wb/tree" "Projects"
                { Tree.make (nodes wb.Space) wb.Selected (isOpen wb) (fun id -> ui.Send(Pick id)) (fun id -> ui.Send(Flip id)) with
                    Width = w
                    Icon =
                        (fun n c ->
                            match Workspace.find wb.Space n.Id with
                            | Some e when e.Kind = Kind.Group -> IconScene.view 16.0f c (if isOpen wb e.Id then Lucide.folderOpen else Lucide.folder)
                            | _ -> IconScene.view 16.0f c Lucide.bookOpen) }
        let list =
            if wb.Space.Entries.IsEmpty then shift 16.0f 12.0f (Label.view ui Label.Muted "No projects yet: start with New project.")
            else ScrollView.viewNamed ui "wb/scroll" "Projects" { Width = w; Height = max 0.0f (h - top); Offset = wb.Scrolled; OnScroll = fun y -> ui.Send(Scrolled y) } tree
        Semantic(Semantics.create "wb/explorer" Role.Region "Project explorer",
                 Group [ rectangle { bounds 0.0f 0.0f w h; fill th.Surface }
                         bars
                         shift 0.0f barsH extra
                         shift 0.0f top (clip w (max 0.0f (h - top)) list)
                         rectangle { bounds (w - 1.0f) 0.0f 1.0f h; fill th.Border } ])

    /// The ledger of a project as a page of its own (its messages come back as `InBook`, what is common to the window as `Gui`).
    let private bookUi (ui: Ui<WbMsg>) (id: string) : Ui<Msg> =
        { Theme = ui.Theme
          Text = ui.Text
          State = ui.State
          Time = ui.Time
          Lift = UiMsg
          Send = fun m -> (match m with UiMsg u -> ui.Send(ui.Lift u) | other -> ui.Send(InBook(id, other))) }

    let private emptyBooks (ui: Ui<WbMsg>) (w: float32) (h: float32) : Scene =
        let th = ui.Theme
        Group [ rectangle { bounds 0.0f 0.0f w h; fill th.Background }
                shift 24.0f 28.0f (Label.view ui Label.Heading "No book is open")
                shift 24.0f 60.0f (clip (w - 48.0f) (th.FontSize * 1.5f) (Label.view ui Label.Muted "Choose a project in the tree: its ledger opens here, and stays open in a tab.")) ]

    /// The books that are open, as tabs, and the ledger of the one on show.
    let private books (ui: Ui<WbMsg>) (wb: Workbench) (w: float32) (h: float32) (leading: float32) : Scene =
        let th = ui.Theme
        match book wb wb.Active with
        | None -> emptyBooks ui w h
        | Some active ->
            let tab (b: Book) : Tabs.Tab =
                { Id = b.Project; Title = (match Workspace.find wb.Space b.Project with Some e -> e.Name | None -> b.Project); Closable = true }
            let strip =
                Tabs.viewNamed ui "wb/books" "Open projects"
                    { Tabs.make (wb.Books |> List.map tab) wb.Active (fun id -> ui.Send(Show id)) with Width = w; OnClose = fun id -> ui.Send(CloseBook id) }
            let stripH = Tabs.height ui
            let page = View.page (bookUi ui active.Project) (Workspace.path wb.Space active.Project) wb.BookSize active.Ledger
            Group [ rectangle { bounds 0.0f 0.0f w h; fill th.Background }
                    shift 0.0f leading strip
                    shift 0.0f (leading + stripH) (clip w (max 0.0f (h - leading - stripH)) page) ]

    /// The row of a compact window that leads back from a book to the tree.
    let private back (ui: Ui<WbMsg>) (wb: Workbench) (w: float32) : Scene * float32 =
        let th = ui.Theme
        let side = Toolbar.toolSize ui
        let h = max th.Target th.ControlHeight + 8.0f
        let name = match Workspace.find wb.Space wb.Active with Some e -> e.Name | None -> ""
        Group [ rectangle { bounds 0.0f 0.0f w h; fill th.Surface }
                rectangle { bounds 0.0f (h - 1.0f) w 1.0f; fill th.Border }
                shift 4.0f ((h - side) * 0.5f) (Toolbar.view ui "wb/back" "Navigation" [ Toolbar.item "back" "Back to the projects" (View.icon Lucide.listTree) true (fun () -> ui.Send(Browse true)) ])
                shift (side + 12.0f) ((h - th.FontSize * 1.2f) * 0.5f) (clip (w - side - 24.0f) (th.FontSize * 1.4f) (Text(name, Ui.textStyle ui th.FontSize th.Text))) ], h

    let private brand (ui: Ui<WbMsg>) : Scene =
        Group [ rectangle { bounds 0.0f 0.0f 28.0f 28.0f; radius 7.0f; fill ui.Theme.Accent }
                shift 5.0f 5.0f (IconScene.view 18.0f ui.Theme.OnAccent Lucide.bookOpen) ]

    let private frame (ui: Ui<WbMsg>) (wb: Workbench) (window: Vec2) : Shell.Frame =
        let projects = Workspace.projects wb.Space ""
        let nav : Shell.NavItem = { Id = "projects"; Title = "Projects"; Icon = IconScene.view 22.0f ui.Theme.TextMuted Lucide.listTree; Hint = ""; Badge = None }
        let said = match book wb wb.Active with Some b -> Format.count (int64 b.Ledger.Facts.Count) + " journal lines" | None -> "no book open"
        { Shell.make "Accounting" [ nav ] "projects" ignore with
            Subtitle = "Workbench"
            Brand = brand ui
            Header = [ { Text = string projects + (if projects = 1 then " project" else " projects"); Tone = Shell.Neutral } ]
            Collapsed = window.X < collapsedBelow
            DrawerOpen = wb.Drawer
            OnDrawer = (fun o -> ui.Send(Drawer o))
            Left = [ { Text = (match selected wb with Some e -> Workspace.path wb.Space e.Id | None -> "nothing selected"); Tone = Shell.Neutral } ]
            Right = (if wb.Notice = "" then [] else [ { Text = wb.Notice; Tone = Shell.Alert } ]) @ [ { Text = said; Tone = Shell.Neutral } ] }

    /// The whole window.  `ui.State` is the one state of everything on the canvas, the ledgers' included.
    let view (ui: Ui<WbMsg>) (wb: Workbench) (window: Vec2) : Scene =
        let compact = Shell.isCompact window
        let shell = frame ui wb window
        let a = Shell.content shell window
        let page =
            if compact then
                if wb.Browsing || wb.Active = "" then explorer ui wb a.W a.H
                else
                    let row, rowH = back ui wb a.W
                    Group [ books ui wb a.W a.H rowH; row ]
            else
                let ew = explorerWidth window
                Group [ explorer ui wb ew a.H; shift ew 0.0f (books ui wb (a.W - ew) a.H 0.0f) ]
        let inExplorer = (match ui.State.Focus with Some f -> f.StartsWith "wb/" | None -> false)
        let palette =
            match wb.Palette with
            | Some p -> Palette.view ui commands wb p window (Palette.look "Type a command: table, measure, new project, undo …") (fun () -> ui.Send ClosePalette) (fun m -> ui.Send m)
            | None -> Empty
        Ui.rootClaiming (View.claims ("wb/name" :: View.writtenFields) ui) ui (fun k -> if not (Shell.key shell k) then ui.Send(WbKey(k, inExplorer))) (fun t -> ui.Send(WbText(t, inExplorer))) (Group [ Shell.view ui "shell" shell window page; palette ])

    /// The keyboard of the platform, as `View.keyboard` asks for it: also for the name that is typed and for the command palette.
    let keyboard (focus: string option) (wb: Workbench) : int =
        match focus with
        | Some "wb/name" when wb.Renaming.IsSome -> 1
        | _ when wb.Palette.IsSome -> 1
        | _ -> book wb wb.Active |> Option.map (fun b -> View.keyboard focus b.Ledger) |> Option.defaultValue 0

    /// The workbench as a program for a host: the window's own messages are `Gui`, a window of another size is told to the workbench together with the size that a ledger gets in it.
    let program (clock: unit -> float) : Program<Workbench, WbMsg> =
        { Update = update clock
          Lift = Gui
          Unlift = (function Gui u -> Some u | _ -> None)
          Focus = focusRequest
          Theme = fun size _ -> themeFor size
          Fit =
            (fun size wb ->
                let page = bookSize (themeFor size) size
                if same size wb.Window && same page wb.BookSize then None else Some(Fit(size, page)))
          View = fun ui size wb -> view ui wb size }

    /// A host that runs the workbench over a workspace.  A message is handled at once, so that what a click does is on the screen in the next frame.
    /// What a copy puts on the clipboard: the selected text of the name that is typed, or what the ledger on show copies (see `Model.clipboardText`).
    let clipboardText (wb: Workbench) : string option =
        match wb.Renaming with
        | Some r -> (let t = TextBuf.selected r.Buf in if t = "" then None else Some t)
        | None -> if wb.Deleting = "" then (match book wb wb.Active with Some b -> Model.clipboardText b.Ledger | None -> None) else None

    let start (text: ITextEngine) (space: Workspace) (clock: unit -> float) : Host<Workbench, WbMsg> = Host(text, program clock, init space, clock)

/// What runs the workbench: see `Workbench.start`.
type WorkbenchApp = Host<Workbench, WbMsg>
