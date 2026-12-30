import Std.Http
import Std.Sync.Mutex
import Wichtel.Db
import Wichtel.Notify
import Wichtel.Crypto

/-!
# The JSON API

Three kinds of caller, told apart by their bearer token:

- **anyone**: creates a round (with the creation token, if the configuration asks for one) and
  checks a rule text;
- **the organiser** of a round (`o_…`, handed out when the round is created): edits the round,
  its participants and its rules, checks whether a draw is possible, draws, and hands out the
  links nobody could be sent. The draw itself is not theirs to read unless the round was drawn
  with `revealed` set: by the `reveal` rule, or by their setting, as either stood at the draw;
- **a participant** (`p_…`, the private link): reads the round, writes their wish list, and after
  the draw learns whom they give to and reads that person's wish list, and writes anonymous
  messages to them and to the one who gives to them.

A token is shown once and stored only as its SHA-256.
-/

open Lean Std.Http

namespace Wichtel.Api

structure Ctx where
  config : Config
  db : Std.Mutex SQLite
  notifier : Notifier

def Ctx.withDb {α : Type} (ctx : Ctx) (act : Store.M α) : IO α :=
  ctx.db.atomically do act.run (← get)

structure Req where
  method : Method
  segments : List String
  body : String := ""
  header : String → Option String := fun _ => none

structure ApiResponse where
  status : Status := .ok
  body : Json := Json.mkObj []

inductive ApiError where
  | badRequest (msg : String)
  | unauthorized (msg : String)
  | forbidden (msg : String)
  | notFound (msg : String)
  | conflict (msg : String)
  /-- The request was understood, but what it asks for cannot be done; the body says why. -/
  | unprocessable (msg : String) (details : List (String × Json))
  | tooLarge
  | server (msg : String)

/-- The largest request body read. -/
def maxBodyBytes : Nat := 64 * 1024

def ApiError.toResponse : ApiError → ApiResponse
  | .badRequest m => { status := .badRequest, body := Json.mkObj [("error", m)] }
  | .unauthorized m => { status := .unauthorized, body := Json.mkObj [("error", m)] }
  | .forbidden m => { status := .forbidden, body := Json.mkObj [("error", m)] }
  | .notFound m => { status := .notFound, body := Json.mkObj [("error", m)] }
  | .conflict m => { status := .conflict, body := Json.mkObj [("error", m)] }
  | .unprocessable m d => { status := .unprocessableEntity, body := Json.mkObj ([("error", Json.str m)] ++ d) }
  | .tooLarge => { status := .payloadTooLarge
                   body := Json.mkObj [("error", s!"a request body is at most {maxBodyBytes} bytes")] }
  | .server m => { status := .internalServerError, body := Json.mkObj [("error", m)] }

abbrev ApiM := ExceptT ApiError IO

def fail {α : Type} (e : ApiError) : ApiM α := throwThe ApiError e
def ok (j : Json) : ApiM ApiResponse := pure { body := j }
def liftIO {α : Type} (act : IO α) : ApiM α := ExceptT.lift act
def Ctx.dbM {α : Type} (ctx : Ctx) (act : Store.M α) : ApiM α := liftIO (ctx.withDb act)

def parseJson (body : String) : ApiM Json :=
  match Json.parse body with
  | .ok j => pure j
  | .error e => fail (.badRequest s!"invalid JSON: {e}")

def field {α : Type} [FromJson α] (j : Json) (k : String) : ApiM (Option α) :=
  match optField j k with
  | .ok v => pure v
  | .error e => fail (.badRequest e)

/-! ## Limits and validation -/

def maxParticipants : Nat := 500
def maxRulesBytes : Nat := 20000
def maxWishlist : Nat := 4000
def maxMessage : Nat := 2000
def maxMessagesPerPair : Nat := 200

def lineField (j : Json) (k : String) (max : Nat) (dflt : String := "") : ApiM String := do
  let v : String := (← field j k).getD dflt
  let v := v.trimAscii.toString
  if v.length > max then fail (.badRequest s!"'{k}' is at most {max} characters")
  if !plainLine v then fail (.badRequest s!"'{k}' is one line of plain text")
  return v

def textField (j : Json) (k : String) (max : Nat) (dflt : String := "") : ApiM String := do
  let v : String := (← field j k).getD dflt
  if v.length > max then fail (.badRequest s!"'{k}' is at most {max} characters")
  if !plainText v then fail (.badRequest s!"'{k}' is plain text")
  return v

def listField (j : Json) (k : String) : ApiM (Array String) := do
  let v : Array String := (← field j k).getD #[]
  if v.size > 20 then fail (.badRequest s!"'{k}' has at most 20 entries")
  let v := v.map (·.trimAscii.toString) |>.filter (!·.isEmpty)
  for x in v do
    if x.length > 60 || !plainLine x then
      fail (.badRequest s!"each of '{k}' is one line of at most 60 characters")
  return v.toList.eraseDups.toArray

/-- A key as the rules write it: a lowercase letter, then lowercase letters, digits and `_`. -/
def validKey (s : String) : Bool :=
  Rules.isAtomName s && s.length ≤ 40 && s.all fun c => c.isLower || c.isDigit || c == '_'

/-- A key made from a name: `Jörg Müller` → `joerg_mueller`. -/
def slugOf (name : String) : String := Id.run do
  let fold (c : Char) : String := match c with
    | 'ä' => "ae" | 'ö' => "oe" | 'ü' => "ue" | 'ß' => "ss"
    | 'à' | 'á' | 'â' | 'ã' | 'å' => "a" | 'è' | 'é' | 'ê' | 'ë' => "e"
    | 'ì' | 'í' | 'î' | 'ï' => "i" | 'ò' | 'ó' | 'ô' | 'õ' | 'ø' => "o"
    | 'ù' | 'ú' | 'û' => "u" | 'ç' => "c" | 'ñ' => "n"
    | c => if (c.isLower || c.isDigit) && c.toNat < 128 then c.toString else "_"
  let raw := String.join (name.toList.map (fun c => fold (if c.toNat < 128 then c.toLower else
    match c with | 'Ä' => 'ä' | 'Ö' => 'ö' | 'Ü' => 'ü' | c => c)))
  -- Collapse runs of `_`, trim them, start with a letter, keep it short.
  let mut out := ""
  for c in raw.toList do
    if !(c == '_' && (out.isEmpty || out.endsWith "_")) then out := out.push c
  while out.endsWith "_" do out := String.ofList out.toList.dropLast
  if out.isEmpty || !(out.toList.head!.isLower) then out := "p_" ++ out
  return String.ofList (out.toList.take 40)

/-- `base`, or `base_2`, `base_3`, … whichever is not taken. -/
def freshKey (base : String) (taken : List String) : String := Id.run do
  if !taken.contains base then return base
  let mut i := 2
  while taken.contains s!"{base}_{i}" do i := i + 1
  return s!"{base}_{i}"

/-! ## Rendering -/

def diagJson (d : Rules.Diagnostic) : Json :=
  Json.mkObj [("line", d.pos.line), ("column", d.pos.col), ("message", d.message),
    ("warning", d.warning)]

def clauseJson (prog : Rules.Program) (n : Nat) : Json :=
  match prog.clauses[n - 1]? with
  | some c => Json.mkObj [("index", n), ("line", c.line), ("text", c.render)]
  | none => Json.mkObj [("index", n)]

def issueJson (c : Rules.Compiled) (i : Solver.Issue) : Json :=
  Json.mkObj [("kind", i.kind), ("message", i.message c.problem.names c.label)
    , ("people", toJson (i.people.map fun k => c.problem.names[k]?.getD "?"))
    , ("rules", toJson (i.rules.toList.eraseDups.map (clauseJson c.program)))
    , ("receivers", match i with
        | .crowded _ rs _ => toJson (rs.map fun k => c.problem.names[k]?.getD "?")
        | _ => Json.null)
    , ("count", match i with | .gaveUp s | .outOfTime s => toJson s | _ => Json.null)]

def noteJson (names : Array String) (n : Solver.Note) : Json :=
  Json.mkObj [("kind", n.kind), ("message", n.message names),
    ("people", toJson (n.people.map fun k => names[k]?.getD "?"))]

def participantJson (p : Participant) : Json :=
  Json.mkObj [("id", p.id), ("key", p.key), ("name", p.name), ("email", p.email),
    ("zulip", p.zulip), ("household", p.household), ("groups", toJson (lines p.groups)),
    ("partner", p.partner), ("tags", toJson (lines p.tags)), ("linked", !p.tokenHash.isEmpty),
    ("seen", p.seenAt.isSome || p.seenEarlierAt.isSome), ("seenBefore", p.seenBefore.isSome),
    ("linksIssued", p.linksIssued), ("hasWishlist", !p.wishlist.trimAscii.isEmpty)]

def roundJson (r : Round) (ps : Array Participant) : Json :=
  Json.mkObj [("id", r.id), ("series", r.series), ("name", r.name), ("date", r.date),
    ("budget", r.budget), ("description", r.description), ("rules", r.rules),
    ("locale", r.locale), ("organiserMaySee", r.organiserMaySee),
    ("drawn", r.drawnAt.isSome), ("drawnAt", toJson r.drawnAt), ("revealed", r.revealed),
    ("participants", toJson (ps.map participantJson))]

def _root_.Wichtel.Round.info (r : Round) : RoundInfo :=
  { name := r.name, date := r.date, budget := r.budget, description := r.description
    locale := r.locale }

def _root_.Wichtel.Participant.contact (p : Participant) : Contact :=
  { name := p.name, email := if p.email.isEmpty then none else some p.email
    zulip := if p.zulip.isEmpty then none else some p.zulip }

/-! ## Rules -/

def defaultRules (locale : String) : String :=
  if locale == "de" then
    "% Niemand beschenkt jemanden aus dem eigenen Haushalt oder den eigenen Partner.\n\
     forbid(G, R) :- household(G, H), household(R, H).\n\
     forbid(G, R) :- partner(G, R).\n\
     % Nicht dieselbe Person wie in den letzten zwei Runden.\n\
     forbid(G, R) :- gave(G, R, Ago), Ago <= 2.\n"
  else
    "% Nobody gives to someone of their own household, or to their partner.\n\
     forbid(G, R) :- household(G, H), household(R, H).\n\
     forbid(G, R) :- partner(G, R).\n\
     % Not the same person as in the last two rounds.\n\
     forbid(G, R) :- gave(G, R, Ago), Ago <= 2.\n"

def rulesCheckJson (src : String) : Json :=
  match Rules.validate src with
  | .ok (_, ws) => Json.mkObj [("ok", true), ("errors", toJson (#[] : Array Json)),
      ("warnings", toJson (ws.map diagJson))]
  | .error ds => Json.mkObj [("ok", false), ("errors", toJson (ds.map diagJson)),
      ("warnings", toJson (#[] : Array Json))]

def referenceJson : Json :=
  let b (x : Rules.Builtin) := Json.mkObj [("name", x.name), ("args", toJson x.args),
    ("form", x.render), ("doc", x.doc)]
  Json.mkObj [("facts", toJson (Rules.builtins.map b)), ("meanings", toJson (Rules.outputs.map b))]

/-! ## Links -/

def newToken (pfx : String) : IO String := return pfx ++ (← Crypto.randomHex 24)

def Ctx.organiserLink (ctx : Ctx) (token : String) : String := s!"{ctx.config.publicOrigin}/o#{token}"
def Ctx.participantLink (ctx : Ctx) (token : String) : String := s!"{ctx.config.publicOrigin}/p#{token}"

/-- Make `p` a new link and send it; the link, when the letter did not reach them. The new link
shows their receiver only once it is revealed again, which it records: whoever holds a link
cannot read the receiver without a trace by having it replaced. That and when the old one had
shown it stay, and the participant's page shows them, and every link given. -/
def issueLink (ctx : Ctx) (r : Round) (p : Participant) : ApiM (Participant × Delivery × Option String) := do
  let token ← liftIO (newToken "p_")
  let some p ← ctx.dbM (Store.issueLink p.id (Crypto.sha256Hex token) (← liftIO nowSeconds))
    | fail (.notFound "no such participant")
  let link := ctx.participantLink token
  let d ← liftIO (ctx.notifier.send p.contact (Letter.invitation r.info p.name link))
  return (p, d, if d.reached then none else some link)

def linkJson (p : Participant) (link : String) : Json :=
  Json.mkObj [("id", p.id), ("name", p.name), ("link", link)]

/-! ## Organiser -/

def lockedIfDrawn (r : Round) : ApiM Unit :=
  if r.drawnAt.isSome then fail (.conflict "the round is drawn: undo the draw to change it")
  else pure ()

def roundResponse (ctx : Ctx) (r : Round) : ApiM ApiResponse := do
  ok (roundJson r (← ctx.dbM (Store.participants r.id)))

def readRoundFields (j : Json) (r : Round) : ApiM Round := do
  let locale ← lineField j "locale" 2 r.locale
  if locale != "de" && locale != "en" then fail (.badRequest "'locale' is \"de\" or \"en\"")
  let name ← lineField j "name" 100 r.name
  if name.isEmpty then fail (.badRequest "a round has a name")
  return { r with name, locale
                  date := ← lineField j "date" 40 r.date
                  budget := ← lineField j "budget" 40 r.budget
                  description := ← textField j "description" 4000 r.description
                  organiserMaySee := (← field j "organiserMaySee").getD r.organiserMaySee }

def createRound (ctx : Ctx) (req : Req) : ApiM ApiResponse := do
  let j ← parseJson req.body
  if let some h := ctx.config.creationTokenHash then
    let t : String := (← field j "creationToken").getD ""
    if Crypto.sha256Hex t != h then fail (.forbidden "creating a round needs the creation token")
  let token ← liftIO (newToken "o_")
  let id ← liftIO (Crypto.randomHex 12)
  let blank : Round :=
    { id, series := ← liftIO (Crypto.randomHex 12), name := "", date := "",
      budget := "", description := "", rules := "", locale := "de", organiserMaySee := false,
      organiserHash := Crypto.sha256Hex token, createdAt := ← liftIO nowSeconds, drawnAt := none,
      revealed := false, undoneDraws := 0, undoneAt := none, previous := "" }
  let r ← readRoundFields j blank
  let rules : String := (← field j "rules").getD (defaultRules r.locale)
  if rules.utf8ByteSize > maxRulesBytes then fail (.badRequest s!"rules are at most {maxRulesBytes} bytes")
  if let .error ds := Rules.validate rules then
    fail (.unprocessable "the rules have errors" [("errors", toJson (ds.map diagJson))])
  let r := { r with rules }
  ctx.dbM (Store.saveRound r)
  return { status := .created, body := Json.mkObj [("round", roundJson r #[]),
    ("organiserToken", token), ("organiserLink", ctx.organiserLink token)] }

def readParticipant (j : Json) (p : Participant) (taken : List String) : ApiM Participant := do
  let name ← lineField j "name" 100 p.name
  if name.isEmpty then fail (.badRequest "a participant has a name")
  let keyIn : Option String ← field j "key"
  let key ← match keyIn with
    | some k =>
      let k := k.trimAscii.toString
      if !validKey k then
        fail (.badRequest s!"a key is a lowercase letter, then lowercase letters, digits and _ \
          (up to 40), e.g. {slugOf name}")
      if taken.contains k then fail (.conflict s!"the key {k} is taken in this round")
      pure k
    | none => pure (if p.key.isEmpty then freshKey (slugOf name) taken else p.key)
  let email ← lineField j "email" 254 p.email
  if !email.isEmpty && !validAddress email then fail (.badRequest s!"{email} is not an email address")
  let zulip ← lineField j "zulip" 254 p.zulip
  if !zulip.isEmpty && !validAddress zulip then
    fail (.badRequest s!"a Zulip account is written as its email address")
  let partner ← lineField j "partner" 40 p.partner
  if !partner.isEmpty && !validKey partner then fail (.badRequest "'partner' is a participant's key")
  let groups ← match j.getObjVal? "groups" with
    | .ok _ => some <$> listField j "groups"
    | .error _ => pure none
  let tags ← match j.getObjVal? "tags" with
    | .ok _ => some <$> listField j "tags"
    | .error _ => pure none
  return { p with name, key, email, zulip, partner
                  household := ← lineField j "household" 60 p.household
                  groups := (groups.map unlines).getD p.groups
                  tags := (tags.map unlines).getD p.tags }

def addParticipant (ctx : Ctx) (r : Round) (req : Req) : ApiM ApiResponse := do
  lockedIfDrawn r
  let ps ← ctx.dbM (Store.participants r.id)
  if ps.size ≥ maxParticipants then fail (.conflict s!"a round has at most {maxParticipants} participants")
  let j ← parseJson req.body
  let blank : Participant :=
    { id := ← liftIO (Crypto.randomHex 12), roundId := r.id,
      position := (ps.foldl (fun m p => max m p.position) 0) + 1, key := "", name := "", email := "",
      zulip := "", household := "", groups := "", partner := "", tags := "", tokenHash := "",
      wishlist := "", seenAt := none, seenEarlierAt := none, linksIssued := 0, seenBefore := none }
  let p ← readParticipant j blank (ps.toList.map (·.key))
  ctx.dbM (Store.saveParticipant p)
  return { status := .created, body := participantJson p }

def ownParticipant (ctx : Ctx) (r : Round) (id : String) : ApiM Participant := do
  match ← ctx.dbM (Store.participant? id) with
  | some p => if p.roundId == r.id then pure p else fail (.notFound "no such participant")
  | none => fail (.notFound "no such participant")

def updateParticipant (ctx : Ctx) (r : Round) (id : String) (req : Req) : ApiM ApiResponse := do
  lockedIfDrawn r
  let p ← ownParticipant ctx r id
  let ps ← ctx.dbM (Store.participants r.id)
  let p' ← readParticipant (← parseJson req.body) p ((ps.filter (·.id != id)).toList.map (·.key))
  ctx.dbM (Store.saveParticipant p')
  ok (participantJson p')

def removeParticipant (ctx : Ctx) (r : Round) (id : String) : ApiM ApiResponse := do
  lockedIfDrawn r
  let _ ← ownParticipant ctx r id
  ctx.dbM (Store.deleteParticipant id)
  ok (Json.mkObj [("removed", id)])

def setRules (ctx : Ctx) (r : Round) (req : Req) : ApiM ApiResponse := do
  lockedIfDrawn r
  let j ← parseJson req.body
  let rules : String := (← field j "rules").getD ""
  if rules.utf8ByteSize > maxRulesBytes then fail (.badRequest s!"rules are at most {maxRulesBytes} bytes")
  if let .error ds := Rules.validate rules then
    fail (.unprocessable "the rules have errors" [("errors", toJson (ds.map diagJson))])
  ctx.dbM (Store.saveRound { r with rules })
  ok (rulesCheckJson rules)

/-- The rules applied to the round as it stands, or why they cannot be. -/
def compiled (ctx : Ctx) (r : Round) : ApiM (Array Participant × Rules.Compiled) := do
  let ps ← ctx.dbM (Store.participants r.id)
  let hist ← ctx.dbM (Store.history r)
  match Rules.compile r.rules (ps.map Participant.person) hist with
  | .ok c => return (ps, c)
  | .error ds => fail (.unprocessable "the rules cannot be applied to this round"
      [("errors", toJson (ds.map diagJson))])

def checkRound (ctx : Ctx) (r : Round) : ApiM ApiResponse := do
  let (ps, c) ← compiled ctx r
  let rng ← liftIO Rng.fromSystem
  let clock ← liftIO (Solver.Clock.after ctx.config.searchSeconds)
  let rep ← liftIO ((Solver.feasibilityWith c.problem (clock := clock)).run' rng)
  let names := c.problem.names
  ok <| Json.mkObj [("feasible", toJson rep.feasible), ("errors", toJson (#[] : Array Json)),
    ("warnings", toJson (c.warnings.map diagJson)),
    ("issues", toJson (rep.issues.map (issueJson c))),
    ("notes", toJson (rep.notes.map (noteJson names))),
    ("options", toJson ((ps.zip rep.options).map fun (p, n) =>
      Json.mkObj [("id", p.id), ("name", p.name), ("count", n)])),
    ("singleCycle", c.problem.singleCycle), ("noMutual", c.problem.noMutual),
    ("reveal", c.reveal), ("history", (← ctx.dbM (Store.history r)).size),
    ("secretRounds", (← ctx.dbM (Store.ancestors r)).filter (!·.revealed) |>.size)]

def drawRound (ctx : Ctx) (r : Round) : ApiM ApiResponse := do
  if r.drawnAt.isSome then fail (.conflict "the round is drawn already: undo the draw to draw again")
  let (ps, c) ← compiled ctx r
  let rng ← liftIO Rng.fromSystem
  let clock ← liftIO (Solver.Clock.after ctx.config.searchSeconds)
  match ← liftIO ((Solver.drawWith c.problem (clock := clock)).run' rng) with
  | .error is =>
    fail (.unprocessable "no draw is possible" [("issues", toJson (is.map (issueJson c)))])
  | .ok σ =>
    let pairs := (Array.range ps.size).map fun g => (ps[g]!.id, ps[σ[g]!]!.id)
    let r' ← match ← ctx.dbM (Store.storeDraw r.id (ps.map (·.id)) pairs (← liftIO nowSeconds)
        (r.organiserMaySee || c.reveal)) with
      | .ok r' => pure r'
      | .error m => fail (.conflict m)
    -- Everyone is told: with a new link if they have none yet, and else that it is drawn.
    let mut links := #[]
    let mut delivered := #[]
    for p in ps do
      if p.tokenHash.isEmpty then
        let (p, d, link) ← issueLink ctx r' p
        if let some l := link then links := links.push (linkJson p l)
        delivered := delivered.push (Json.mkObj [("id", p.id), ("via", d.name)])
      else if ctx.notifier.reaches p.contact then
        let d ← liftIO (ctx.notifier.send p.contact (Letter.drawn r'.info p.name))
        delivered := delivered.push (Json.mkObj [("id", p.id), ("via", d.name)])
    log "draw" s!"round {r.id}: drawn, {ps.size} participants"
    ok (Json.mkObj [("drawn", true), ("revealed", r'.revealed), ("links", toJson links),
      ("delivered", toJson delivered)])

def readDraw (ctx : Ctx) (r : Round) : ApiM ApiResponse := do
  if r.drawnAt.isNone then fail (.notFound "the round is not drawn yet")
  if !r.revealed then
    fail (.forbidden "the draw is secret, even from the organiser; a round drawn with the \
      setting \"organiser may see the draw\" or the rule `reveal.` can be read")
  let ps ← ctx.dbM (Store.participants r.id)
  let nameOf (id : String) := ((ps.find? (·.id == id)).map (·.name)).getD "?"
  let as ← ctx.dbM (Store.assignments r.id)
  ok (Json.mkObj [("pairs", toJson (as.map fun a => Json.mkObj [("giver", nameOf a.giver),
    ("receiver", nameOf a.receiver)]))])

def undoDraw (ctx : Ctx) (r : Round) : ApiM ApiResponse := do
  if r.drawnAt.isNone then fail (.notFound "the round is not drawn")
  let some (r', ps) ← ctx.dbM (Store.clearDraw r.id (← liftIO nowSeconds))
    | fail (.notFound "the round is not drawn")
  -- Everyone who can be reached is told, so that an undo cannot pass unnoticed.
  for p in ps do
    if !p.tokenHash.isEmpty && ctx.notifier.reaches p.contact then
      let _ ← liftIO (ctx.notifier.send p.contact (Letter.undone r'.info p.name))
  log "draw" s!"round {r.id}: draw undone"
  roundResponse ctx r'

def invite (ctx : Ctx) (r : Round) : ApiM ApiResponse := do
  let ps ← ctx.dbM (Store.participants r.id)
  let mut links := #[]
  let mut sent := 0
  for p in ps do
    if p.tokenHash.isEmpty then
      let (p, d, link) ← issueLink ctx r p
      if let some l := link then links := links.push (linkJson p l)
      if d.reached then sent := sent + 1
  ok (Json.mkObj [("links", toJson links), ("sent", sent)])

def reissue (ctx : Ctx) (r : Round) (id : String) : ApiM ApiResponse := do
  let p ← ownParticipant ctx r id
  let (p, d, link) ← issueLink ctx r p
  ok (Json.mkObj [("participant", participantJson p), ("via", d.name),
    ("link", toJson link)])

def nextRound (ctx : Ctx) (r : Round) (req : Req) : ApiM ApiResponse := do
  if r.drawnAt.isNone then fail (.conflict "draw this round first: the next one looks back at it")
  let j ← parseJson (if req.body.trimAscii.isEmpty then "{}" else req.body)
  let token ← liftIO (newToken "o_")
  let r' : Round :=
    { r with id := ← liftIO (Crypto.randomHex 12), organiserHash := Crypto.sha256Hex token,
             createdAt := ← liftIO nowSeconds, drawnAt := none, revealed := false
             undoneDraws := 0, undoneAt := none, previous := r.id }
  let r' ← readRoundFields j r'
  ctx.dbM (Store.saveRound r')
  for p in ← ctx.dbM (Store.participants r.id) do
    let id ← liftIO (Crypto.randomHex 12)
    ctx.dbM (Store.saveParticipant { p with id, roundId := r'.id, tokenHash := "", wishlist := ""
                                            seenAt := none, seenEarlierAt := none, linksIssued := 0
                                            seenBefore := none })
  return { status := .created, body := Json.mkObj [
    ("round", roundJson r' (← ctx.dbM (Store.participants r'.id))),
    ("organiserToken", token), ("organiserLink", ctx.organiserLink token)] }

def historyOf (ctx : Ctx) (r : Round) : ApiM ApiResponse := do
  let rounds ← ctx.dbM (Store.ancestors r)
  ok (Json.mkObj [("rounds", toJson (rounds.map fun x => Json.mkObj [("name", x.name),
    ("date", x.date), ("drawnAt", toJson x.drawnAt), ("revealed", x.revealed)]))])

def organiser (ctx : Ctx) (r : Round) (req : Req) : ApiM ApiResponse := do
  match req.method, req.segments with
  | .get, ["round"] => roundResponse ctx r
  | .patch, ["round"] =>
    let r' ← readRoundFields (← parseJson req.body) r
    -- Whether the organiser may read the draw is fixed when it is drawn.
    let r' := if r.drawnAt.isSome then { r' with organiserMaySee := r.organiserMaySee } else r'
    ctx.dbM (Store.saveRound r')
    roundResponse ctx r'
  | .put, ["round", "rules"] => setRules ctx r req
  | .post, ["round", "participants"] => addParticipant ctx r req
  | .put, ["round", "participants", id] => updateParticipant ctx r id req
  | .delete, ["round", "participants", id] => removeParticipant ctx r id
  | .post, ["round", "participants", id, "link"] => reissue ctx r id
  | .post, ["round", "invite"] => invite ctx r
  | .get, ["round", "check"] => checkRound ctx r
  | .post, ["round", "draw"] => drawRound ctx r
  | .get, ["round", "draw"] => readDraw ctx r
  | .delete, ["round", "draw"] => undoDraw ctx r
  | .post, ["round", "next"] => nextRound ctx r req
  | .get, ["round", "history"] => historyOf ctx r
  | _, _ => fail (.notFound "no such endpoint")

/-! ## Participant -/

def roundSummary (r : Round) : Json :=
  Json.mkObj [("name", r.name), ("date", r.date), ("budget", r.budget),
    ("description", r.description), ("locale", r.locale), ("drawn", r.drawnAt.isSome),
    ("undoneDraws", r.undoneDraws), ("undoneAt", toJson r.undoneAt)]

def receiverJson (q : Participant) : Json :=
  Json.mkObj [("name", q.name), ("wishlist", q.wishlist)]

def receiverOf (ctx : Ctx) (r : Round) (p : Participant) : ApiM Participant := do
  let some id ← ctx.dbM (Store.receiverOf? r.id p.id) | fail (.server "no receiver stored")
  let some q ← ctx.dbM (Store.participant? id) | fail (.server "the receiver is gone")
  return q

/-- The links given to `p` before the one they use: when each was given, and when it first
showed them a receiver. -/
def earlierLinksJson (ctx : Ctx) (p : Participant) : ApiM Json := do
  let ls ← ctx.dbM (Store.links p.id)
  return toJson ((ls.filter (·.tokenHash != p.tokenHash)).map fun l =>
    Json.mkObj [("number", l.number), ("issuedAt", l.issuedAt), ("shownAt", toJson l.shownAt)])

/-- What their link shows them. The receiver only once this very link was revealed: a new link
starts hidden. -/
def me (ctx : Ctx) (r : Round) (p : Participant) : ApiM ApiResponse := do
  let receiver ← if r.drawnAt.isSome && p.seenAt.isSome then
      some <$> receiverJson <$> receiverOf ctx r p
    else pure none
  ok (Json.mkObj [("round", roundSummary r),
    ("me", Json.mkObj [("name", p.name), ("wishlist", p.wishlist)]),
    ("receiver", toJson receiver), ("seenAt", toJson p.seenAt),
    ("seenEarlierAt", toJson p.seenEarlierAt), ("seenBefore", toJson p.seenBefore),
    ("reissued", toJson (max 0 (p.linksIssued - 1))), ("earlierLinks", ← earlierLinksJson ctx p)])

def reveal (ctx : Ctx) (r : Round) (p : Participant) : ApiM ApiResponse := do
  if r.drawnAt.isNone then fail (.conflict "the round is not drawn yet")
  let q ← receiverOf ctx r p
  let some p ← ctx.dbM (Store.markShown p.id p.tokenHash (← liftIO nowSeconds))
    | fail (.unauthorized "this link is not valid (any more)")
  ok (Json.mkObj [("receiver", receiverJson q), ("seenAt", toJson p.seenAt)])

def setWishlist (ctx : Ctx) (p : Participant) (req : Req) : ApiM ApiResponse := do
  let w ← textField (← parseJson req.body) "wishlist" maxWishlist
  ctx.dbM (Store.setWishlist p.id w)
  ok (Json.mkObj [("wishlist", w)])

def messageJson (fromMe : Bool) (m : Message) : Json :=
  Json.mkObj [("fromMe", fromMe), ("text", m.text), ("sentAt", m.sentAt)]

def messagesOf (ctx : Ctx) (r : Round) (p : Participant) : ApiM ApiResponse := do
  if r.drawnAt.isNone then fail (.conflict "the round is not drawn yet")
  let toReceiver ← ctx.dbM (Store.messages r.id p.id)
  let giver ← ctx.dbM (Store.giverOf? r.id p.id)
  let fromGiver ← match giver with
    | some g => ctx.dbM (Store.messages r.id g)
    | none => pure #[]
  ok (Json.mkObj [("withReceiver", toJson (toReceiver.map fun m => messageJson m.fromGiver m)),
    ("withGiver", toJson (fromGiver.map fun m => messageJson (!m.fromGiver) m))])

def postMessage (ctx : Ctx) (r : Round) (p : Participant) (req : Req) : ApiM ApiResponse := do
  if r.drawnAt.isNone then fail (.conflict "the round is not drawn yet")
  let j ← parseJson req.body
  let to : String := (← field j "to").getD ""
  let text ← textField j "text" maxMessage
  if text.trimAscii.isEmpty then fail (.badRequest "a message has text")
  let (pairGiver, fromGiver, other) ← match to with
    | "receiver" => pure (p.id, true, ← ctx.dbM (Store.receiverOf? r.id p.id))
    | "giver" =>
      let g ← ctx.dbM (Store.giverOf? r.id p.id)
      pure (g.getD "", false, g)
    | _ => fail (.badRequest "'to' is \"receiver\" or \"giver\"")
  let some otherId := other | fail (.server "the pair is not stored")
  if (← ctx.dbM (Store.countMessages r.id pairGiver)) ≥ maxMessagesPerPair then
    fail (.conflict s!"a pair exchanges at most {maxMessagesPerPair} messages")
  let m : Message := { id := 0, roundId := r.id, pairGiver, fromGiver, text
                       sentAt := ← liftIO nowSeconds }
  ctx.dbM (Store.addMessage m)
  -- A ping, without the text, where the other can be reached without anyone's help.
  if let some q ← ctx.dbM (Store.participant? otherId) then
    if ctx.notifier.reaches q.contact then
      let _ ← liftIO (ctx.notifier.send q.contact (Letter.message r.info q.name fromGiver))
  return { status := .created, body := messageJson true m }

def participant (ctx : Ctx) (r : Round) (p : Participant) (req : Req) : ApiM ApiResponse := do
  match req.method, req.segments with
  | .get, ["me"] => me ctx r p
  | .post, ["me", "reveal"] => reveal ctx r p
  | .put, ["me", "wishlist"] => setWishlist ctx p req
  | .get, ["me", "messages"] => messagesOf ctx r p
  | .post, ["me", "messages"] => postMessage ctx r p req
  | _, _ => fail (.notFound "no such endpoint")

/-! ## Dispatch -/

/-- The token of `Authorization: Bearer <token>`. -/
def bearerOf (header : String → Option String) : Option String := do
  let h ← header "authorization"
  if (h.take 7).toString.toLower == "bearer " then some (h.drop 7).toString.trimAscii.toString
  else none

def dispatch (ctx : Ctx) (req : Req) : ApiM ApiResponse := do
  match req.method, req.segments with
  | .get, ["health"] => ok (Json.mkObj [("ok", true)])
  | .post, ["rounds"] => createRound ctx req
  | .post, ["rules", "check"] =>
    let j ← parseJson req.body
    let src : String := (← field j "rules").getD ""
    if src.utf8ByteSize > maxRulesBytes then fail (.badRequest s!"rules are at most {maxRulesBytes} bytes")
    ok (rulesCheckJson src)
  | .get, ["rules", "reference"] => ok referenceJson
  | _, _ =>
    let some token := bearerOf req.header | fail (.unauthorized "this needs a link's token")
    let hash := Crypto.sha256Hex token
    if token.startsWith "o_" then
      let some r ← ctx.dbM (Store.roundByOrganiser? hash)
        | fail (.unauthorized "this organiser link is not valid")
      organiser ctx r req
    else if token.startsWith "p_" then
      let some p ← ctx.dbM (Store.participantByToken? hash)
        | fail (.unauthorized "this link is not valid (any more)")
      let some r ← ctx.dbM (Store.round? p.roundId) | fail (.unauthorized "the round is gone")
      participant ctx r p req
    else fail (.unauthorized "this needs a link's token")

def handle (ctx : Ctx) (req : Req) : IO ApiResponse := do
  try
    match ← (dispatch ctx req).run with
    | .ok resp => pure resp
    | .error e => pure e.toResponse
  catch e =>
    log "http" s!"/{"/".intercalate req.segments}: {e}"
    pure (ApiError.server "internal error").toResponse

end Wichtel.Api
