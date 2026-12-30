import Wichtel
import WichtelTests.Harness

/-!
# The API, against a fresh in-memory database

A recording notifier stands in for email: it "reaches" whoever has an email address, and keeps
the letters.
-/

namespace WichtelTests

open Lean Wichtel Wichtel.Api Std.Http

structure Env where
  ctx : Ctx
  letters : IO.Ref (Array (String × Letter))

def Env.new (config : Wichtel.Config := {}) : IO Env := do
  let conn ← SQLite.open ":memory:"
  Store.migrate.run conn
  let letters ← IO.mkRef #[]
  let notifier : Notifier :=
    { reaches := fun c => c.email.isSome
      send := fun c l => do
        letters.modify (·.push (c.name, l))
        return if c.email.isSome then .email else .none }
  return { ctx := { config, db := ← Std.Mutex.new conn, notifier }, letters }

def Env.call (e : Env) (method : Method) (path : String) (body : Json := Json.null)
    (token : Option String := none) : IO ApiResponse := do
  let segs := (path.splitOn "/").filter (!·.isEmpty)
  let hdr := fun (k : String) => if k == "authorization" then token.map ("Bearer " ++ ·) else none
  Api.handle e.ctx { method, segments := segs, body := if body.isNull then "" else body.compress
                     header := hdr }

def str (j : Json) (k : String) : String := (j.getObjValAs? String k).toOption.getD ""
def arr (j : Json) (k : String) : Array Json := (j.getObjValAs? (Array Json) k).toOption.getD #[]
def obj (j : Json) (k : String) : Json := (j.getObjVal? k).toOption.getD Json.null
def code (r : ApiResponse) : Nat := r.status.toCode.toNat

/-- Create a round; its organiser token. -/
def newRound (e : Env) (rules : String) (extra : List (String × Json) := []) : IO String := do
  let r ← e.call .post "rounds" (Json.mkObj ([("name", Json.str "Test"), ("locale", "en"), ("rules", Json.str rules)] ++ extra))
  return str r.body "organiserToken"

def addPeople (e : Env) (tok : String) (people : List (List (String × Json))) : IO (Array String) := do
  let mut ids := #[]
  for p in people do
    let r ← e.call .post "round/participants" (Json.mkObj p) tok
    ids := ids.push (str r.body "id")
  return ids

/-- The participant links handed out, by name. -/
def linksOf (j : Json) : Array (String × String) :=
  (arr j "links").map fun l => (str l "name", str l "link")

def tokenOf (link : String) : String := (link.splitOn "#").getLast!

def api (s : Suite) : IO Unit := do
  IO.println "api"
  let e ← Env.new
  s.eq "health" (code (← e.call .get "health")) 200
  -- Creating a round.
  let r ← e.call .post "rounds" (Json.mkObj [("name", "Familie"), ("date", "2026-12-24"), ("budget", "20 €")])
  s.eq "a round is created" (code r) 201
  let org := str r.body "organiserToken"
  s.check "with an organiser token and link" (org.startsWith "o_" && contains (str r.body "organiserLink") "/o#o_")
  s.check "and the default rules, in German" (contains (str (obj r.body "round") "rules") "Haushalt")
  let bad ← e.call .post "rounds" (Json.mkObj [("name", "x"), ("rules", "forbid(G R).")])
  s.eq "rules with errors are refused" (code bad) 422
  s.check "naming the line" ((arr bad.body "errors").any fun d => (d.getObjValAs? Nat "line").toOption == some 1)
  s.eq "a nameless round is refused" (code (← e.call .post "rounds" (Json.mkObj [("date", "x")]))) 400
  -- Authentication.
  s.eq "no token" (code (← e.call .get "round")) 401
  s.eq "a wrong token" (code (← e.call .get "round" Json.null (some "o_00"))) 401
  s.eq "the organiser reads the round" (code (← e.call .get "round" Json.null org)) 200
  -- Participants.
  let p1 ← e.call .post "round/participants" (Json.mkObj [("name", "Jörg Müller"), ("household", "nord"),
    ("email", "joerg@example.org")]) org
  s.eq "a participant is added" (code p1) 201
  s.eq "with a key made from the name" (str p1.body "key") "joerg_mueller"
  s.eq "a key that is taken" (code (← e.call .post "round/participants"
    (Json.mkObj [("name", "J"), ("key", "joerg_mueller")]) org)) 409
  s.eq "a bad email address" (code (← e.call .post "round/participants"
    (Json.mkObj [("name", "J"), ("email", "not an address")]) org)) 400
  s.eq "a bad key" (code (← e.call .post "round/participants"
    (Json.mkObj [("name", "J"), ("key", "Big Key")]) org)) 400
  let _ ← addPeople e org [[("name", "Anna"), ("household", "nord")], [("name", "Ben"), ("household", "süd")],
    [("name", "Clara"), ("household", "süd"), ("email", "clara@example.org")], [("name", "Dirk")]]
  -- Invitations: letters to those with an address, links for the rest.
  let inv ← e.call .post "round/invite" Json.null org
  s.eq "invitations: two sent" ((inv.body.getObjValAs? Nat "sent").toOption) (some 2)
  s.eq "and three links for the organiser" ((linksOf inv.body).map (·.1)) #["Anna", "Ben", "Dirk"]
  let letters ← e.letters.get
  s.check "the letters carry a link" (letters.size == 5 && letters.all fun (_, l) => contains l.body "/p#p_")
  let links := linksOf inv.body
  let anna := tokenOf (links.find? (·.1 == "Anna")).get!.2
  let joerg := tokenOf ((letters.find? (·.1 == "Jörg Müller")).get!.2.body.splitOn "\n" |>.find? (contains · "/p#")).get!
  -- Wish lists.
  s.eq "a participant writes their wish list"
    (code (← e.call .put "me/wishlist" (Json.mkObj [("wishlist", "Bücher\nSocken")]) anna)) 200
  let me ← e.call .get "me" Json.null anna
  s.eq "and reads it back" (str (obj me.body "me") "wishlist") "Bücher\nSocken"
  s.eq "before the draw there is no receiver" (code (← e.call .post "me/reveal" Json.null anna)) 409
  s.eq "a participant cannot organise" (code (← e.call .get "round" Json.null anna)) 404
  -- Checking and drawing.
  let chk ← e.call .get "round/check" Json.null org
  s.check "the check says feasible" ((chk.body.getObjValAs? Bool "feasible").toOption == some true)
  let d ← e.call .post "round/draw" Json.null org
  s.eq "the draw" (code d) 200
  s.eq "nobody is left without a link" (linksOf d.body).size 0
  s.eq "the organiser cannot read it" (code (← e.call .get "round/draw" Json.null org)) 403
  s.eq "nor change the rules now" (code (← e.call .put "round/rules" (Json.mkObj [("rules", "reveal.")]) org)) 409
  s.eq "nor add anyone" (code (← e.call .post "round/participants" (Json.mkObj [("name", "Zoe")]) org)) 409
  s.eq "nor draw again" (code (← e.call .post "round/draw" Json.null org)) 409
  let flipped ← e.call .patch "round" (Json.mkObj [("organiserMaySee", true)]) org
  s.check "turning on the setting afterwards does not reveal it"
    (code (← e.call .get "round/draw" Json.null org) == 403 && !(obj flipped.body "organiserMaySee" == true))
  -- Every participant sees their receiver, and the receivers are a valid draw.
  let tokens := links.map (tokenOf ·.2) ++ (letters.filterMap fun (n, l) =>
    if n == "Jörg Müller" || n == "Clara" then
      (l.body.splitOn "\n" |>.find? (contains · "/p#")).map tokenOf else none)
  let mut seen : Array (String × String) := #[]
  for t in tokens do
    let m ← e.call .get "me" Json.null t
    let rv ← e.call .post "me/reveal" Json.null t
    seen := seen.push (str (obj m.body "me") "name", str (obj rv.body "receiver") "name")
  let households := [("Jörg Müller", "nord"), ("Anna", "nord"), ("Ben", "süd"), ("Clara", "süd"), ("Dirk", "")]
  let hh (n : String) := (households.lookup n).getD "?"
  s.check s!"five givers, five different receivers, no one in their own household: {seen}"
    (seen.size == 5 && (seen.map (·.2)).toList.eraseDups.length == 5 &&
      seen.all fun (g, r) => g != r && (hh g != hh r || hh g == ""))
  let annasGiver := (seen.find? (·.2 == "Anna")).map (·.1) |>.getD ""
  let annasGiverToken := tokens[(seen.findIdx? (·.1 == annasGiver)).getD 0]!
  let rv ← e.call .post "me/reveal" Json.null annasGiverToken
  s.eq "the giver reads the receiver's wish list" (str (obj rv.body "receiver") "wishlist") "Bücher\nSocken"
  let rd ← e.call .get "round" Json.null org
  s.check "the organiser sees who has looked, not whom"
    ((arr rd.body "participants").all fun p => obj p "seen" == true && (p.getObjVal? "receiver").toOption.isNone)
  -- Messages.
  s.eq "the giver writes to the receiver"
    (code (← e.call .post "me/messages" (Json.mkObj [("to", "receiver"), ("text", "Magst du Krimis?")]) annasGiverToken)) 201
  s.eq "the receiver answers"
    (code (← e.call .post "me/messages" (Json.mkObj [("to", "giver"), ("text", "Ja, sehr!")]) anna)) 201
  let am ← e.call .get "me/messages" Json.null anna
  s.eq "the receiver reads the thread with their giver"
    ((arr am.body "withGiver").map fun m => (str m "text", obj m "fromMe" == true))
    #[("Magst du Krimis?", false), ("Ja, sehr!", true)]
  s.check "without learning who it is" (!contains am.body.compress annasGiver)
  let gm ← e.call .get "me/messages" Json.null annasGiverToken
  s.eq "the giver reads it too" ((arr gm.body "withReceiver").size) 2
  s.eq "an empty message is refused"
    (code (← e.call .post "me/messages" (Json.mkObj [("to", "giver"), ("text", " ")]) anna)) 400
  -- A new link replaces the old one.
  let annaId := str ((arr rd.body "participants").find? (fun p => str p "name" == "Anna")).get! "id"
  let re ← e.call .post s!"round/participants/{annaId}/link" Json.null org
  s.check "a new link" (code re == 200 && contains ((re.body.getObjValAs? String "link").toOption.getD "") "/p#")
  s.eq "the old one stops working" (code (← e.call .get "me" Json.null anna)) 401
  let anna := tokenOf ((re.body.getObjValAs? String "link").toOption.getD "")
  let am ← e.call .get "me" Json.null anna
  s.check "the new link does not show the receiver before it is revealed"
    ((obj am.body "seenAt").isNull && (obj am.body "receiver").isNull)
  s.check "but says that the old one did, and when, and that the link was replaced"
    (!(obj am.body "seenEarlierAt").isNull && (am.body.getObjValAs? Nat "reissued").toOption == some 1 &&
      (arr am.body "earlierLinks").any fun l => !(obj l "shownAt").isNull)
  s.check "and the organiser's list still says she looked"
    ((arr (← e.call .get "round" Json.null org).body "participants").all fun p => obj p "seen" == true)
  -- Undo.
  let before := (← e.letters.get).size
  s.eq "the draw is undone" (code (← e.call .delete "round/draw" Json.null org)) 200
  s.eq "and nobody has a receiver" (code (← e.call .post "me/reveal" Json.null joerg)) 409
  s.eq "everyone with an address is told of the undo"
    (((← e.letters.get).extract before).map (·.1)) #["Jörg Müller", "Clara"]
  let jm ← e.call .get "me" Json.null joerg
  s.check "a participant sees that the draw was undone, and that their link had shown someone"
    ((obj jm.body "round" |> (obj · "undoneDraws")) == (1 : Nat) && (obj jm.body "seenAt").isNull &&
      !(obj jm.body "seenBefore").isNull)
  let _ ← e.call .post "round/draw" Json.null org
  let jm ← e.call .get "me" Json.null joerg
  s.check "after drawing again, too" (!(obj jm.body "seenBefore").isNull && (obj jm.body "seenAt").isNull)
  s.check "the organiser sees who looked in the undone draw"
    ((arr (← e.call .get "round" Json.null org).body "participants").all fun p =>
      obj p "seenBefore" == true && obj p "seen" == false)

/-- An organiser who hands out a participant's link cannot read their receiver by having the
link replaced after the participant looked: the new link has to be revealed too, and that is
recorded where the participant sees it. -/
def apiReissue (s : Suite) : IO Unit := do
  IO.println "api: a new link has to be revealed again"
  let e ← Env.new
  let org ← newRound e ""
  let ids ← addPeople e org [[("name", "Ada")], [("name", "Berit")], [("name", "Cem")]]
  let d ← e.call .post "round/draw" Json.null org
  -- Nobody can be reached: the organiser hands out every link.
  let a := tokenOf ((linksOf d.body).find? (·.1 == "Ada")).get!.2
  let rv ← e.call .post "me/reveal" Json.null a
  let receiver := str (obj rv.body "receiver") "name"
  s.check "A looks" (code rv == 200 && !receiver.isEmpty)
  let seen ← e.call .get "round" Json.null org
  s.check "the organiser sees that A looked"
    ((arr seen.body "participants").any fun p => str p "name" == "Ada" && obj p "seen" == true)
  -- The organiser has a new link made, and opens it.
  let re ← e.call .post s!"round/participants/{ids[0]!}/link" Json.null org
  let a2 := tokenOf ((re.body.getObjValAs? String "link").toOption.getD "")
  let m ← e.call .get "me" Json.null a2
  s.check "the new link does not show the receiver"
    (code m == 200 && (obj m.body "receiver").isNull && !contains m.body.compress receiver)
  s.eq "the messages say nothing of who it is either"
    (contains (← e.call .get "me/messages" Json.null a2).body.compress receiver) false
  -- Revealing it is recorded on that link.
  let rv2 ← e.call .post "me/reveal" Json.null a2
  s.eq "revealing it shows the same receiver" (str (obj rv2.body "receiver") "name") receiver
  -- A is given yet another link; their page tells all of it.
  let re ← e.call .post s!"round/participants/{ids[0]!}/link" Json.null org
  let a3 := tokenOf ((re.body.getObjValAs? String "link").toOption.getD "")
  let m ← e.call .get "me" Json.null a3
  let earlier := arr m.body "earlierLinks"
  s.check s!"A's page says their link was replaced twice, and when each earlier one showed the receiver: {m.body.compress}"
    ((m.body.getObjValAs? Nat "reissued").toOption == some 2 && (obj m.body "receiver").isNull &&
      !(obj m.body "seenEarlierAt").isNull && earlier.size == 2 &&
      earlier.all fun l => !(obj l "issuedAt").isNull && !(obj l "shownAt").isNull)
  s.check "the organiser sees that the links were replaced"
    ((arr (← e.call .get "round" Json.null org).body "participants").any fun p =>
      str p "name" == "Ada" && (p.getObjValAs? Nat "linksIssued").toOption == some 3)
  -- Undoing the draw keeps that the receiver was shown.
  let _ ← e.call .delete "round/draw" Json.null org
  let m ← e.call .get "me" Json.null a3
  s.check "an undo keeps the look through an earlier link"
    (!(obj m.body "seenBefore").isNull && (obj m.body "seenEarlierAt").isNull)

def apiReveal (s : Suite) : IO Unit := do
  IO.println "api: reading the draw"
  let e ← Env.new
  -- The rule.
  let org ← newRound e "reveal."
  let _ ← addPeople e org [[("name", "A")], [("name", "B")], [("name", "C")]]
  let _ ← e.call .post "round/draw" Json.null org
  let pairs ← e.call .get "round/draw" Json.null org
  s.check "with `reveal.` the organiser reads the draw" (code pairs == 200 && (arr pairs.body "pairs").size == 3)
  -- The setting.
  let org ← newRound e "" [("organiserMaySee", true)]
  let _ ← addPeople e org [[("name", "A")], [("name", "B")]]
  let _ ← e.call .post "round/draw" Json.null org
  s.eq "with the setting, too" (code (← e.call .get "round/draw" Json.null org)) 200
  -- Neither.
  let org ← newRound e ""
  let _ ← addPeople e org [[("name", "A")], [("name", "B")]]
  let _ ← e.call .post "round/draw" Json.null org
  s.eq "with neither, not" (code (← e.call .get "round/draw" Json.null org)) 403

def apiImpossible (s : Suite) : IO Unit := do
  IO.println "api: impossible draws"
  let e ← Env.new
  let org ← newRound e "forbid(G, R) :- household(G, H), household(R, H)."
  let _ ← addPeople e org [[("name", "Alice"), ("household", "x")], [("name", "Bob"), ("household", "x")]]
  let chk ← e.call .get "round/check" Json.null org
  s.check "the check says no" ((chk.body.getObjValAs? Bool "feasible").toOption == some false)
  let issue := (arr chk.body "issues")[0]?.getD Json.null
  s.eq "and why" (str issue "message")
    "Alice can give to nobody: all receivers are excluded by rule 1 (line 1)."
  s.check "with the rule's text" ((arr issue "rules").any fun r => contains (str r "text") "household(G, H)")
  let d ← e.call .post "round/draw" Json.null org
  s.check "the draw is refused with the reasons" (code d == 422 && (arr d.body "issues").size ≥ 1)
  -- A rule naming somebody who is not there.
  let _ ← e.call .put "round/rules" (Json.mkObj [("rules", "require(alice, bobb).")]) org
  let chk ← e.call .get "round/check" Json.null org
  s.check "a typo in a name is pointed out"
    (code chk == 422 && (arr chk.body "errors").any fun x => contains (str x "message") "did you mean `bob`?")

def apiHistory (s : Suite) : IO Unit := do
  IO.println "api: history"
  let e ← Env.new
  let org ← newRound e "reveal."
  let _ ← addPeople e org [[("name", "A")], [("name", "B")], [("name", "C")]]
  let _ ← e.call .post "round/draw" Json.null org
  let first ← e.call .get "round/draw" Json.null org
  let pairsOf (j : Json) := ((arr j "pairs").map fun p => (str p "giver", str p "receiver")).qsort (·.1 < ·.1)
  let nx ← e.call .post "round/next" (Json.mkObj [("name", "Next year")]) org
  s.eq "the next round is made" (code nx) 201
  let org2 := str nx.body "organiserToken"
  s.eq "with the same participants" (arr (obj nx.body "round") "participants").size 3
  let _ ← e.call .put "round/rules" (Json.mkObj [("rules", "forbid(G, R) :- gave(G, R, 1).\nreveal.")]) org2
  let chk ← e.call .get "round/check" Json.null org2
  s.eq "the check sees last year's three pairs" ((chk.body.getObjValAs? Nat "history").toOption) (some 3)
  let _ ← e.call .post "round/draw" Json.null org2
  let second ← e.call .get "round/draw" Json.null org2
  -- Three people have two circles; last year's is forbidden, so this year's is the other.
  s.check s!"not the same receiver as last year: {pairsOf first.body} then {pairsOf second.body}"
    ((pairsOf first.body).size == 3 && (pairsOf second.body).size == 3 &&
      (pairsOf first.body).all fun pq => !(pairsOf second.body).contains pq)
  let h ← e.call .get "round/history" Json.null org2
  s.eq "the series lists the earlier round" ((arr h.body "rounds").map (str · "name")) #["Test"]
  -- The earlier round, undone, does not look at the later one.
  let _ ← e.call .delete "round/draw" Json.null org
  let _ ← e.call .put "round/rules" (Json.mkObj [("rules", "forbid(G, R) :- gave(G, R, 1).\nreveal.")]) org
  let chk ← e.call .get "round/check" Json.null org
  s.check "an undone earlier round has no history of the rounds made after it"
    ((chk.body.getObjValAs? Nat "history").toOption == some 0 &&
      (arr (← e.call .get "round/history" Json.null org).body "rounds").isEmpty)

/-- What a check says, without the counts of earlier rounds. -/
def checkAnswer (j : Json) : String :=
  (Json.mkObj [("feasible", obj j "feasible"), ("issues", obj j "issues"), ("notes", obj j "notes"),
    ("options", Json.arr ((arr j "options").map (obj · "count")))]).compress

def apiSecretHistory (s : Suite) : IO Unit := do
  IO.println "api: a secret draw stays secret in the next round"
  let e ← Env.new
  let org ← newRound e ""
  let _ ← addPeople e org [[("name", "A")], [("name", "B")], [("name", "C")], [("name", "D")]]
  let d ← e.call .post "round/draw" Json.null org
  s.eq "the first round is drawn in secret" (code (← e.call .get "round/draw" Json.null org)) 403
  let nx ← e.call .post "round/next" Json.null org
  let org2 := str nx.body "organiserToken"
  let h ← e.call .get "round/history" Json.null org2
  s.eq "the series lists the earlier round as secret"
    ((arr h.body "rounds").map (obj · "revealed" |>.compress)) #["false"]
  -- The same rules on the same people without any history: every answer has to be the same.
  let fresh ← newRound e ""
  let _ ← addPeople e fresh [[("name", "A")], [("name", "B")], [("name", "C")], [("name", "D")]]
  let attacks := [
    -- "X can only give to Y" notes, and the counts of receivers left.
    "forbid(G, R) :- gave(G, R, 1).",
    -- Feasibility as a yes/no question about one pair.
    "forbid(G, R) :- participant(G), participant(R), not gave(G, R, 1).",
    "forbid(a, c). forbid(a, d). forbid(G, R) :- gave(G, R, 1).",
    -- Requiring last year's pairs, and a draw the organiser may read.
    "require(G, R) :- gave(G, R, 1).\nreveal."]
  for rules in attacks do
    let _ ← e.call .put "round/rules" (Json.mkObj [("rules", Json.str rules)]) org2
    let _ ← e.call .put "round/rules" (Json.mkObj [("rules", Json.str rules)]) fresh
    let c2 ← e.call .get "round/check" Json.null org2
    let cf ← e.call .get "round/check" Json.null fresh
    s.eq s!"the check of `{rules}` does not depend on the secret draw" (checkAnswer c2.body) (checkAnswer cf.body)
    s.check "and says it left a secret round out"
      ((c2.body.getObjValAs? Nat "history").toOption == some 0 &&
        (c2.body.getObjValAs? Nat "secretRounds").toOption == some 1)
  -- `require` from history plus `reveal`: the draw is an ordinary random one.
  let secretPairs ← (linksOf d.body).mapM fun (n, l) => do
    let rv ← e.call .post "me/reveal" Json.null (tokenOf l)
    return (n, str (obj rv.body "receiver") "name")
  let mut same := 0
  for _ in [0:12] do
    let _ ← e.call .post "round/draw" Json.null org2
    let rd ← e.call .get "round/draw" Json.null org2
    let pairs := (arr rd.body "pairs").map fun p => (str p "giver", str p "receiver")
    if secretPairs.all pairs.contains then same := same + 1
    let _ ← e.call .delete "round/draw" Json.null org2
  -- 9 of the 24 permutations of four are derangements; twelve times the secret one has
  -- probability 9^-12.
  s.check s!"requiring last year's pairs does not reproduce the secret draw ({same} of 12)" (same < 12)
  -- A revealed round does feed `gave`.
  let _ ← e.call .patch "round" (Json.mkObj [("organiserMaySee", true)]) org2
  let _ ← e.call .put "round/rules" (Json.mkObj [("rules", "")]) org2
  let _ ← e.call .post "round/draw" Json.null org2
  let nx3 ← e.call .post "round/next" Json.null org2
  let org3 := str nx3.body "organiserToken"
  let _ ← e.call .put "round/rules" (Json.mkObj [("rules", "forbid(G, R) :- gave(G, R, Ago), Ago <= 2.")]) org3
  let c3 ← e.call .get "round/check" Json.null org3
  s.check "a revealed round's pairs are in `gave`, the secret one's are not"
    ((c3.body.getObjValAs? Nat "history").toOption == some 4 &&
      (c3.body.getObjValAs? Nat "secretRounds").toOption == some 1)

def apiCreation (s : Suite) : IO Unit := do
  IO.println "api: creation token"
  let e ← Env.new { creationTokenHash := some (Crypto.sha256Hex "letmein") }
  s.eq "without it" (code (← e.call .post "rounds" (Json.mkObj [("name", "x")]))) 403
  s.eq "with it" (code (← e.call .post "rounds" (Json.mkObj [("name", "x"), ("creationToken", "letmein")]))) 201
  let rc ← e.call .post "rules/check" (Json.mkObj [("rules", "forbid(G, R) :- housold(G, H), household(R, H).")])
  s.check "checking rules needs nothing"
    (code rc == 200 && (arr rc.body "errors").any fun d => contains (str d "message") "did you mean `household`?")

def configOf (text : String) : Except String Wichtel.Config := do
  let c : Wichtel.Config ← Json.parse text >>= fromJson?
  if let some e := c.problem? then throw e
  return c

def config (s : Suite) : IO Unit := do
  IO.println "configuration"
  let mail := "\"email\": {\"url\": \"smtps://m.example.org\", \"from\": \"w@example.org\"}"
  s.check "the defaults print links" (match configOf "{}" with | .ok c => c.printLinks | _ => false)
  s.check "email without a creation token is refused"
    (match configOf s!"\{{mail}}" with | .error e => contains e "creationTokenHash" | _ => false)
  match configOf s!"\{{mail}, \"creationTokenHash\": \"ab\"}" with
  | .ok c => s.check "with email, links are not printed by default" !c.printLinks
  | .error e => s.check "email with a creation token" false e
  s.check "unless asked to"
    (match configOf s!"\{{mail}, \"creationTokenHash\": \"ab\", \"printLinks\": true}" with
      | .ok c => c.printLinks | _ => false)
  s.check "open creation can be allowed explicitly"
    (match configOf s!"\{{mail}, \"openCreation\": true}" with | .ok c => c.creationTokenHash.isNone | _ => false)
  s.check "a search time of zero is refused"
    (match configOf "{\"searchSeconds\": 0}" with | .error _ => true | _ => false)

def letters (s : Suite) : IO Unit := do
  IO.println "letters"
  let info : RoundInfo := { name := "Familie", date := "24.12.", budget := "20 €", description := "", locale := "de" }
  let l := Letter.invitation info "Anna" "https://w.example/p#p_1"
  s.check "an invitation in German" (contains l.body "Hallo Anna" && contains l.body "https://w.example/p#p_1")
  let cfg : EmailConfig := { url := "smtps://mail.example.org", «from» := "w@example.org" }
  let m := mailText cfg { name := "Anna", email := some "a@example.org" } "a@example.org" l
  s.check "a mail with encoded headers"
    (contains m "Subject: =?UTF-8?B?" && contains m "To: =?UTF-8?B?QW5uYQ==?= <a@example.org>" &&
      contains m "\r\n\r\nHallo Anna")
  s.eq "the Zulip recipient is a JSON list, encoded" (zulipTo "a\"b\\c@example.org") "[\"a\\\"b\\\\c@example.org\"]"
  s.check "addresses that could break a header are refused"
    (!validAddress "a@b.org\r\nBcc: x@y" && !validAddress "a b@c" && validAddress "a.b@c.org")

end WichtelTests
