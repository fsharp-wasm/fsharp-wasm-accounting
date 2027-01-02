namespace Accounting

open System.Collections.Generic
open FSharp.Gui
open FSharp.Wasm.Store

/// How the accounting hosts keep what a person did, on any `Store`: the browser's storage, a directory of files, SurrealDB.  A host (the page of a browser, a program under .NET, a test) makes
/// the store and calls `Open` once, `Frame` on every frame with the time, and `Leave` when it is closed; what is kept, when, and what is told when it cannot be, is here and not in the host.
module Keep =

    /// A moment of quiet before a change is written, and the longest a change may wait under constant changes.
    let private quietMs : float = 400.0
    let private longestMs : float = 4000.0

    /// The plan of the single page: the log of its steps (`PlanLog`), taken again on a fresh plan when the page is opened.  The made-up ledger keeps it under `key`, a ledger of a file under
    /// `key/<its fingerprint>`, so that the same file brings its plan back and no plan is written over another ledger.  Call `Leave` before the ledger is changed: it writes what waits.
    type PlanKeeper(store: Store, key: string, app: Host<Model, Msg>) =
        let document (source: string) =
            Document(store, (if source = "" then key else key + "/" + source), "plan", quietMs, longestMs,
                     (fun () -> app.Model.Logged),
                     (fun () -> PlanLog.encode (List.rev app.Model.Log)),
                     (fun text ->
                         app.Dispatch(Restore text)
                         if app.Model.Notice = "" then Ok() else Error app.Model.Notice),
                     (fun text -> app.Dispatch(Notify text)))

        let mutable source = app.Model.Source
        let mutable current = document source

        member _.Open() : unit = current.Open()
        member _.Writes : int = current.Writes

        /// Call it on every frame, with the time.
        member _.Frame(nowMs: float) : unit =
            if app.Model.Source <> source then
                source <- app.Model.Source
                current <- document source
                current.Open()
            current.Frame nowMs

        /// What waits is written now (the page is hidden or closed, or another ledger is about to be opened).
        member _.Leave() : unit =
            if app.Model.Source = source then current.Leave()

    let plan (store: Store) (key: string) (app: Host<Model, Msg>) : PlanKeeper = PlanKeeper(store, key, app)

    /// The workbench: its arrangement (the tree of projects, the open books and the one on show) as one document, and the plan of each book that is open as a document of its own
    /// (`plan/<id>`), made when the book is opened and written once more when it is closed.  What a project's plan is when its book is opened again is what was saved, not the ledger as it
    /// started.  A project that is deleted takes its saved plan with it.
    type WorkbenchKeeper(store: Store, app: WorkbenchApp) =
        let mutable last = Workbench.arrangement app.Model
        let mutable changes = 0
        let books = Dictionary<string, Document>()
        let mutable projects : Set<string> option = None

        let projectIds (wb: Workbench) : Set<string> =
            wb.Space.Entries |> List.filter (fun e -> e.Kind = Kind.Project) |> List.map (fun e -> e.Id) |> Set.ofList

        let bookOf (id: string) : Book option = Workbench.book app.Model id

        let layout =
            Document(store, "workbench", "workbench", quietMs, longestMs,
                     (fun () ->
                         let now = Workbench.arrangement app.Model
                         if now <> last then
                             last <- now
                             changes <- changes + 1
                         changes),
                     (fun () -> Arrangement.encode (Workbench.arrangement app.Model)),
                     (fun text ->
                         app.Dispatch(WbRestore text)
                         if app.Model.Notice = "" then Ok() else Error app.Model.Notice),
                     (fun text -> app.Dispatch(WbNotify text)))

        let bookDocument (id: string) : Document =
            Document(store, "plan/" + id, "plan of " + (match Workspace.find app.Model.Space id with Some e -> e.Name | None -> id), quietMs, longestMs,
                     (fun () -> match bookOf id with Some b -> b.Ledger.Logged | None -> 0),
                     (fun () -> match bookOf id with Some b -> PlanLog.encode (List.rev b.Ledger.Log) | None -> ""),
                     (fun text ->
                         app.Dispatch(InBook(id, Restore text))
                         match bookOf id with
                         | Some b when b.Ledger.Notice <> "" -> Error b.Ledger.Notice
                         | _ -> Ok()),
                     (fun text -> app.Dispatch(InBook(id, Notify text))))

        /// Read what was saved.  The books of the workbench that was saved are made by it, and their plans are read as soon as they are there (`Frame`).
        member _.Open() : unit = layout.Open()

        /// Call it on every frame, with the time.
        member _.Frame(nowMs: float) : unit =
            layout.Frame nowMs
            if layout.Ready then
                let open' = app.Model.Books |> List.map (fun b -> b.Project)
                for id in open' do
                    if not (books.ContainsKey id) then
                        let d = bookDocument id
                        books.[id] <- d
                        d.Open()
                for id in books.Keys |> List.ofSeq do
                    if not (List.contains id open') then
                        books.[id].Leave()
                        books.Remove id |> ignore
                for d in books.Values do d.Frame nowMs
                // a project that is gone from the tree has no plan to keep
                let now = projectIds app.Model
                (match projects with
                 | Some before -> for id in Set.difference before now do store.Remove ("plan/" + id) ignore
                 | None -> ())
                projects <- Some now

        /// The page is hidden or closed: what waits is written now.
        member _.Leave() : unit =
            layout.Leave()
            for d in books.Values do d.Leave()

        member _.Writes : int = layout.Writes + (books.Values |> Seq.sumBy (fun d -> d.Writes))
