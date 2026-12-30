import Db
import Wichtel.Rules.Compile

/-!
# Storage

Through the `db` library, on SQLite. Five tables:

- `round`: a Wichtel round, with its rules and settings, and the hash of its organiser's token;
- `participant`: who takes part, with the hash of the token of their private link and their
  wish list;
- `link`: every link a participant was given, when, and when it first showed them a receiver;
- `assignment`: the draw, one row per giver. Nothing in the organiser's API reads it unless the
  round was drawn with `revealed` set (by the `reveal` rule or the organiser's setting, fixed at
  the time of the draw); a participant's link reads their own row only;
- `message`: the anonymous messages between a giver and their receiver, by the pair's giver.

Tokens are never stored, only their SHA-256: someone with the database file cannot open a
participant's page with it. They can read the draw, though; whoever runs the server is trusted
with that, as with any database.
-/

open HasModel DBMonadWithMigrations Db.Query.DSL

namespace Wichtel

initialize_database wichteldb

/-- A Wichtel round. -/
@[model (dbName := "round") (primaryKey := ["id"]) wichteldb]
structure Round where
  id : String
  /-- Rounds of one series are one history: `gave(G, R, Ago)` looks back through them. -/
  series : String
  name : String
  /-- When the presents are exchanged, as the organiser writes it (`2026-12-24`). -/
  date : String
  budget : String
  description : String
  rules : String
  /-- `de` or `en`: the language of the messages sent. -/
  locale : String
  /-- The organiser's setting: the organiser may read the draw. -/
  organiserMaySee : Bool
  organiserHash : String
  createdAt : Int
  drawnAt : Option Int
  /-- Whether the organiser may read this draw: the setting or the `reveal` rule, as they were
      when it was drawn. -/
  revealed : Bool
  /-- How often a draw of this round was undone; participants are shown it. -/
  undoneDraws : Int
  /-- When a draw of this round was last undone. -/
  undoneAt : Option Int
  /-- The round this one was made from with "create the next round", empty for none: `gave`
      looks back through these. -/
  previous : String
  deriving Repr, Inhabited

/-- A participant of a round. -/
@[model (dbName := "participant") (primaryKey := ["id"]) wichteldb]
structure Participant where
  id : String
  roundId : String
  position : Int
  /-- How the rules name them. -/
  key : String
  name : String
  /-- Empty for none. -/
  email : String
  /-- The Zulip account (its email address), empty for none. -/
  zulip : String
  household : String
  /-- One per line. -/
  groups : String
  /-- The partner's key, empty for none. -/
  partner : String
  /-- One per line. -/
  tags : String
  /-- The SHA-256 of the token of their private link; empty until a link is made. -/
  tokenHash : String
  wishlist : String
  /-- When their current link first showed whom they give to in the current draw. A new link
      starts without it, and has to be revealed again. -/
  seenAt : Option Int
  /-- When an earlier link first showed them whom they give to in the current draw. -/
  seenEarlierAt : Option Int
  /-- How many links they were given; every one after the first replaced the one before. -/
  linksIssued : Int
  /-- When their link first showed them a receiver of a draw of this round that was undone
      since. -/
  seenBefore : Option Int
  deriving Repr, Inhabited

/-- A link given to a participant. Only the one whose hash the participant holds works. -/
@[model (dbName := "link") (primaryKey := ["tokenHash"]) wichteldb]
structure Link where
  tokenHash : String
  roundId : String
  participant : String
  /-- 1 for their first link, and so on. -/
  number : Int
  issuedAt : Int
  /-- When this link first showed them whom they give to. -/
  shownAt : Option Int
  deriving Repr, Inhabited

/-- One pair of a draw. -/
@[model (dbName := "assignment") (primaryKey := ["roundId", "giver"]) wichteldb]
structure Assignment where
  roundId : String
  /-- Participant ids. -/
  giver : String
  receiver : String
  deriving Repr, Inhabited

/-- A message between a giver and their receiver. -/
@[model (dbName := "message") wichteldb]
structure Message where
  id : AutoKey
  roundId : String
  /-- The pair it belongs to, by its giver's id. -/
  pairGiver : String
  /-- Whether the giver wrote it (else the receiver did). -/
  fromGiver : Bool
  text : String
  sentAt : Int
  deriving Repr, Inhabited

def lines (s : String) : Array String :=
  (s.splitOn "\n").toArray.map (fun l => l.trimAscii.toString) |>.filter (!·.isEmpty)

def unlines (a : Array String) : String := "\n".intercalate a.toList

def Participant.person (p : Participant) : Rules.Person :=
  { key := p.key, name := p.name
    household := if p.household.isEmpty then none else some p.household
    groups := lines p.groups
    partner := if p.partner.isEmpty then none else some p.partner
    tags := lines p.tags }

namespace Store

abbrev M := Sqlite.M

def migrate : M Unit := autoUpdate (%database wichteldb)

def open_ (path : System.FilePath) : IO SQLite := do
  let conn ← SQLite.open path
  conn.exec "PRAGMA journal_mode = WAL"
  conn.exec "PRAGMA busy_timeout = 5000"
  migrate.run conn
  return conn

def round? (id : String) : M (Option Round) := do
  let rs ← fetch <| query% do
    let r ← from Round
    guard r.id = id
    select r
  return rs[0]?

def roundByOrganiser? (hash : String) : M (Option Round) := do
  if hash.isEmpty then return none
  let rs ← fetch <| query% do
    let r ← from Round
    guard r.organiserHash = hash
    select r
  return rs[0]?

def saveRound (r : Round) : M Unit := save r

def participants (roundId : String) : M (Array Participant) := do
  fetch <| query% do
    let p ← from Participant
    guard p.roundId = roundId
    select p
    order_by p.position

def participant? (id : String) : M (Option Participant) := do
  let ps ← fetch <| query% do
    let p ← from Participant
    guard p.id = id
    select p
  return ps[0]?

def participantByToken? (hash : String) : M (Option Participant) := do
  if hash.isEmpty then return none
  let ps ← fetch <| query% do
    let p ← from Participant
    guard p.tokenHash = hash
    select p
  return ps[0]?

def saveParticipant (p : Participant) : M Unit := save p

def deleteParticipant (id : String) : M Unit := do
  let _ ← HasModel.delete (α := Participant) (.eq (.var ParticipantIndex.id .text) (.text id))
  let _ ← HasModel.delete (α := Link) (.eq (.var LinkIndex.participant .text) (.text id))

def assignments (roundId : String) : M (Array Assignment) := do
  fetch <| query% do
    let a ← from Assignment
    guard a.roundId = roundId
    select a

def receiverOf? (roundId giver : String) : M (Option String) := do
  let as ← fetch <| query% do
    let a ← from Assignment
    guard a.roundId = roundId
    guard a.giver = giver
    select a
  return as[0]?.map (·.receiver)

def giverOf? (roundId receiver : String) : M (Option String) := do
  let as ← fetch <| query% do
    let a ← from Assignment
    guard a.roundId = roundId
    guard a.receiver = receiver
    select a
  return as[0]?.map (·.giver)

/-- Store a draw of the participants `ids` and mark the round drawn: all or nothing. The round
and its participants are read again inside the transaction, so that nothing changed in the
meantime is overwritten; the draw is refused, and nothing is stored, if the round has been drawn
since or its participants are no longer `ids`. -/
def storeDraw (roundId : String) (ids : Array String) (pairs : Array (String × String))
    (drawnAt : Int) (revealed : Bool) : M (Except String Round) :=
  DBMonadTransactional.withTransaction (m := Sqlite.M) do
    let some cur ← round? roundId | return .error "the round is gone"
    if cur.drawnAt.isSome then return .error "the round is drawn already: undo the draw to draw again"
    if (← participants roundId).map (·.id) != ids then
      return .error "the participants changed while drawing: draw again"
    let _ ← HasModel.delete (α := Assignment) (.eq (.var AssignmentIndex.roundId .text) (.text roundId))
    for (g, rc) in pairs do
      insert ({ roundId, giver := g, receiver := rc } : Assignment)
    let r := { cur with drawnAt := some drawnAt, revealed }
    save r
    return .ok r

/-- Undo a draw: the pairs and the messages go. That someone had looked stays, as
`seenBefore`, and the round counts the undo, so that a draw looked at and then replaced remains
visible to the participants. The round and its participants are read inside the transaction, so
that a reveal or a wish list written just before is kept. The round and its participants as they
are now; `none` if it is not drawn. -/
def clearDraw (roundId : String) (now : Int) : M (Option (Round × Array Participant)) :=
  DBMonadTransactional.withTransaction (m := Sqlite.M) do
    let some r ← round? roundId | return none
    if r.drawnAt.isNone then return none
    let _ ← HasModel.delete (α := Assignment) (.eq (.var AssignmentIndex.roundId .text) (.text r.id))
    let _ ← HasModel.delete (α := Message) (.eq (.var MessageIndex.roundId .text) (.text r.id))
    let mut ps := #[]
    for p in ← participants roundId do
      let first := match p.seenAt, p.seenEarlierAt with
        | some a, some b => some (min a b)
        | a, b => a.orElse fun _ => b
      let p := if first.isSome then
          { p with seenAt := none, seenEarlierAt := none
                   seenBefore := p.seenBefore.orElse fun _ => first }
        else p
      if first.isSome then save p
      ps := ps.push p
    let r' := { r with drawnAt := none, revealed := false, undoneDraws := r.undoneDraws + 1
                       undoneAt := some now }
    save r'
    return some (r', ps)

/-- Give the participant `id` the link with the token hash `hash`, replacing the one they had.
The new link has not shown anything yet: a look through the old one moves to `seenEarlierAt`.
The participant as they are now; `none` if they are gone. -/
def issueLink (id hash : String) (now : Int) : M (Option Participant) :=
  DBMonadTransactional.withTransaction (m := Sqlite.M) do
    let some p ← participant? id | return none
    let p := { p with tokenHash := hash, linksIssued := p.linksIssued + 1, seenAt := none
                      seenEarlierAt := p.seenEarlierAt.orElse fun _ => p.seenAt }
    save p
    save ({ tokenHash := hash, roundId := p.roundId, participant := p.id, number := p.linksIssued
            issuedAt := now, shownAt := none } : Link)
    return some p

/-- The links the participant `id` was given, the first first. -/
def links (id : String) : M (Array Link) := do
  fetch <| query% do
    let l ← from Link
    guard l.participant = id
    select l
    order_by l.number

/-- Record that the link `hash` of the participant `id` shows them their receiver, unless it
did already. The participant as they are now; `none` if this is not their link any more. -/
def markShown (id hash : String) (now : Int) : M (Option Participant) :=
  DBMonadTransactional.withTransaction (m := Sqlite.M) do
    let some p ← participant? id | return none
    if p.tokenHash != hash then return none
    if p.seenAt.isSome then return some p
    let p := { p with seenAt := some now }
    save p
    let ls ← fetch <| query% do
      let l ← from Link
      guard l.tokenHash = hash
      select l
    if let some l := ls[0]? then
      if l.shownAt.isNone then save { l with shownAt := some now }
    return some p

/-- Change the wish list of the participant `id` alone. -/
def setWishlist (id wishlist : String) : M Unit :=
  DBMonadTransactional.withTransaction (m := Sqlite.M) do
    if let some p ← participant? id then save { p with wishlist }

def messages (roundId pairGiver : String) : M (Array Message) := do
  fetch <| query% do
    let m ← from Message
    guard m.roundId = roundId
    guard m.pairGiver = pairGiver
    select m
    order_by m.id

def addMessage (m : Message) : M Unit := insert m

def countMessages (roundId pairGiver : String) : M Nat := do
  return (← messages roundId pairGiver).size

/-- The drawn rounds `r` was made from, the latest first: the round it was created from with
"create the next round", the one that was created from, and so on. Rounds of the series made
later, and draws of them, are not among them: a round whose draw was undone does not look at the
rounds that came after it. -/
def ancestors (r : Round) : M (Array Round) := do
  let mut out := #[]
  let mut id := r.previous
  let mut seen : List String := [r.id]
  while !id.isEmpty && !seen.contains id do
    let some p ← round? id | break
    seen := id :: seen
    if p.drawnAt.isSome then out := out.push p
    id := p.previous
  return out

/-- The pairs of the rounds `r` was made from, by key, `ago` counting back from 1 through its
drawn `ancestors`.

Only rounds whose draw the organiser could read (`revealed`) contribute: the rules, the check and
the draw are run by the organiser, and whatever reaches them — the check's messages, whether a
draw exists, the receiver a participant of their choosing is given — must not depend on a draw
that was secret. The pairs of a secret round are left out, and the round is still counted, so
that `Ago <= 2` keeps meaning "the last two rounds". -/
def history (r : Round) : M (Array Rules.Past) := do
  let rounds ← ancestors r
  let mut out := #[]
  for (past, i) in rounds.toList.zipIdx do
    if !past.revealed then continue
    let ps ← participants past.id
    let keyOf (id : String) := (ps.find? (·.id == id)).map (·.key)
    for a in ← assignments past.id do
      if let (some g, some rc) := (keyOf a.giver, keyOf a.receiver) then
        out := out.push { giver := g, receiver := rc, ago := i + 1 }
  return out

end Store

end Wichtel
