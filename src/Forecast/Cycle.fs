/// The life of a budget: a draft is sent for review, what is reviewed is approved or goes back, and what is approved stays as it is until it is taken back.  Nothing holds the
/// stage: it is what the journal of the moves says last (`FSharp.Wasm.Persist.Journal`).
module ForecastApp.Cycle

open FSharp.Wasm.Persist

type Stage =
    | Draft
    | InReview
    | Approved

type Move =
    | Submit
    | Approve
    | Return

type Event =
    { Move: Move
      /// Milliseconds since 1970
      At: float
      /// The scenario that was looked at: what was approved
      Scenario: string }

let private after (move: Move) : Stage =
    match move with
    | Submit -> InReview
    | Approve -> Approved
    | Return -> Draft

let stage (j: Journal<Event>) : Stage =
    match Journal.tryGet (Journal.count j - 1) j with
    | Some e -> after e.Move
    | None -> Draft

/// What is reviewed or approved is not changed.
let locked (j: Journal<Event>) : bool = stage j <> Draft

/// What may be done now; only an approver decides.
let moves (approver: bool) (j: Journal<Event>) : Move list =
    match stage j with
    | Draft -> [ Submit ]
    | InReview -> if approver then [ Approve; Return ] else [ Return ]
    | Approved -> if approver then [ Return ] else []

let journal (events: Event list) : Journal<Event> = events |> List.fold (fun j e -> Journal.append [] e j) Journal.empty
