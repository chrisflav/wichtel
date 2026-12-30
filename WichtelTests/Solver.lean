import Wichtel
import WichtelTests.Harness
import WichtelTests.Rules

/-!
# The solver: known answers, impossible cases, uniformity, properties
-/

namespace WichtelTests

open Wichtel Wichtel.Rules Wichtel.Solver

def names (n : Nat) : Array String := (Array.range n).map fun i => s!"P{i}"

def people (n : Nat) : Array Person := (Array.range n).map fun i =>
  { key := s!"p{i}", name := s!"P{i}" }

/-- Every permutation of `0 … n-1`. -/
partial def permutations (n : Nat) : Array (Array Nat) :=
  if n == 0 then #[#[]]
  else (permutations (n - 1)).flatMap fun p =>
    (Array.range n).map fun i => (p.extract 0 i).push (n - 1) ++ p.extract i p.size

def bruteValid (p : Problem) : Array (Array Nat) := (permutations p.n).filter (valid p)

def drawOk (r : Except (Array Issue) (Array Nat)) : Option (Array Nat) :=
  match r with
  | .ok σ => some σ
  | .error _ => none

def runDraw (p : Problem) (seed : Nat) (opts : Options := {}) : Except (Array Issue) (Array Nat) :=
  (draw p opts).run' (Rng.ofSeed seed)

def problemOf (src : String) (ps : Array Person) : Problem :=
  match compile src ps with
  | .ok c => c.problem
  | .error _ => default

def messagesOf (src : String) (ps : Array Person) : Array String :=
  match compile src ps with
  | .error ds => ds.map Diagnostic.render
  | .ok c =>
    match prepare c.problem with
    | .error is => is.map (·.message c.problem.names c.label)
    | .ok q =>
      match (search (m := Id) q).run' (Rng.ofSeed 1) with
      | .none => #[(Issue.noAssignment c.problem.singleCycle c.problem.noMutual).message c.problem.names c.label]
      | .gaveUp _ => #["gave up"]
      | .outOfTime _ => #["out of time"]
      | .found _ => #[]

/-- Pearson's χ² of the counts against equal expectations. -/
def chiSquare (counts : Array Nat) (total : Nat) : Float :=
  let e := total.toFloat / counts.size.toFloat
  counts.foldl (fun acc c => acc + (c.toFloat - e) ^ 2 / e) 0

/-- Draw `samples` times and count how often each valid draw comes up. -/
def histogram (p : Problem) (samples : Nat) (opts : Options := {}) : Array Nat × Nat := Id.run do
  let all := bruteValid p
  let mut counts := Array.replicate all.size 0
  let mut bad := 0
  for i in [0:samples] do
    match runDraw p (1000 + i) opts with
    | .ok σ =>
      match all.idxOf? σ with
      | some k => counts := counts.modify k (· + 1)
      | none => bad := bad + 1
    | .error _ => bad := bad + 1
  return (counts, bad)

def knownAnswers (s : Suite) : IO Unit := do
  IO.println "known answers"
  s.eq "two people swap" (drawOk (runDraw (Problem.free (names 2)) 1)) (some #[1, 0])
  let tri := (Problem.free (names 3)).forbid 0 1 1
  s.eq "three people, P0 may not give to P1" (drawOk (runDraw tri 7)) (some #[2, 0, 1])
  let p := problemOf "require(p0, p3).\nrequire(p3, p1).\nsingle_cycle." (people 5)
  for seed in [1, 2, 3, 4, 5] do
    match runDraw p seed with
    | .ok σ => s.check s!"required pairs hold (seed {seed})" (σ[0]! == 3 && σ[3]! == 1 && valid p σ)
    | .error _ => s.check "required pairs are drawn" false
  let hh := problemOf "forbid(G, R) :- household(G, H), household(R, H)."
    #[{ key := "a", name := "A", household := some "x" }, { key := "b", name := "B", household := some "x" },
      { key := "c", name := "C", household := some "y" }, { key := "d", name := "D", household := some "y" }]
  s.eq "two households of two: four draws" (bruteValid hh).size 4
  s.check "every drawn assignment crosses households"
    ((List.range 50).all fun i => match runDraw hh i with | .ok σ => valid hh σ | _ => false)

def impossible (s : Suite) : IO Unit := do
  IO.println "impossible cases"
  let four := people 4
  s.eq "a giver with nobody to give to"
    (messagesOf "forbid(p0, p1).\nforbid(p0, p2).\nsingle_cycle.\nforbid(p0, p3)." four)
    #["P0 can give to nobody: all receivers are excluded by rule 1 (line 1), rule 2 (line 2) and rule 4 (line 4)."]
  s.eq "a receiver nobody may give to"
    (messagesOf "forbid(G, p2) :- participant(G)." four)
    #["Nobody can give to P2: all givers are excluded by rule 1 (line 1)."]
  let kids : Array Person := #[
    { key := "k1", name := "Kim", groups := #["kids"] }, { key := "k2", name := "Lea", groups := #["kids"] },
    { key := "k3", name := "Max", groups := #["kids"] }, { key := "a1", name := "Ute", groups := #["adults"] },
    { key := "a2", name := "Jan", groups := #["adults"] }]
  s.eq "Hall: three kids for two adults"
    (messagesOf "forbid(G, R) :- group(G, kids), group(R, kids)." kids)
    #["Kim, Lea and Max can only give to Ute and Jan: three givers for two receivers. Everyone else is excluded for them by rule 1 (line 1)."]
  s.eq "required twice"
    (messagesOf "require(p0, p1).\nrequire(p0, p2)." four)
    #["P0 is required to give to P1 (rule 1 (line 1)) and to P2 (rule 2 (line 2)), but everyone gives exactly one present."]
  s.eq "required receiver shared"
    (messagesOf "require(p0, p1).\nrequire(p2, p1)." four)
    #["P1 is required to receive from P0 (rule 1 (line 1)) and from P2 (rule 2 (line 2)), but everyone receives exactly one present."]
  s.eq "required and forbidden"
    (messagesOf "require(p0, p1).\nforbid(p0, p1)." four)
    #["rule 1 (line 1) requires P0 to give to P1, but rule 2 (line 2) forbids it."]
  s.eq "required to oneself" (messagesOf "require(p0, p0)." four)
    #["rule 1 (line 1) requires P0 to give to themselves."]
  s.eq "a small circle of required pairs"
    (messagesOf "single_cycle.\nrequire(p0, p1).\nrequire(p1, p0)." four)
    #["The draw is to be one circle through everyone (single_cycle), but the required pairs (rule 2 (line 2) and rule 3 (line 3)) close the smaller circle P0 → P1 → P0."]
  s.eq "required mutual pair" (messagesOf "no_mutual.\nrequire(p0, p1).\nrequire(p1, p0)." four)
    #["Pairs that give to each other are excluded (no_mutual), but rule 2 (line 2) and rule 3 (line 3) require P0 → P1 and P1 → P0."]
  s.eq "two people, no mutual pairs" (messagesOf "no_mutual." (people 2))
    #["With two participants, they can only give to each other, which no_mutual excludes."]
  s.eq "one person" (messagesOf "" (people 1)) #["A draw needs at least two participants; this round has one."]
  -- Matchings exist, but only as two pairs of two.
  let pairs := "forbid(G, R) :- participant(G), participant(R), not ok(G, R).\nok(p0, p1).\nok(p1, p0).\nok(p2, p3).\nok(p3, p2)."
  s.eq "no single circle exists" (messagesOf (pairs ++ "\nsingle_cycle.") four)
    #["No draw satisfies all rules: everyone has someone they may give to, but not in one circle (single_cycle). Every possibility was tried."]
  s.eq "no draw without mutual pairs" (messagesOf (pairs ++ "\nno_mutual.") four)
    #["No draw satisfies all rules: everyone has someone they may give to, but not without pairs giving to each other (no_mutual). Every possibility was tried."]
  s.check "the draw reports the same" (match runDraw (problemOf (pairs ++ "\nsingle_cycle.") four) 3 with
    | .error #[.noAssignment true false] => true | _ => false)
  -- A clock that has run out stops the search, with its own message.
  let noCircle := problemOf (pairs ++ "\nsingle_cycle.") four
  let expired : Clock Id := { expired := pure true, every := 1, seconds := 3 }
  s.check "a draw whose search is out of time says so"
    (match (drawWith noCircle {} expired).run' (Rng.ofSeed 3) with
      | .error #[.outOfTime 3] => true | _ => false)
  s.eq "and the check does not claim an answer"
    ((feasibilityWith noCircle 2000000 expired).run' (Rng.ofSeed 3)).feasible none
  s.eq "the message names the time limit"
    ((Issue.outOfTime 3).message #[] toString)
    "The search stopped after its time limit of 3 seconds without finding a draw or proving that there is none; the rules are very tight. Loosening one of them will help."
  let r ← (drawWith noCircle {} { ← Clock.after 0 with every := 1 }).run' (Rng.ofSeed 3)
  s.check "a clock of no seconds runs out at once" (match r with | .error #[.outOfTime 0] => true | _ => false)
  let r ← (drawWith noCircle {} (← Clock.after 60)).run' (Rng.ofSeed 3)
  s.check "a clock with time left lets the search finish"
    (match r with | .error #[.noAssignment true false] => true | _ => false)
  match (feasibility (problemOf "forbid(p0, R) :- participant(R), R != p1." four)).run' (Rng.ofSeed 1) with
  | r =>
    s.eq "feasible, with a predictable pair noted" (r.feasible, r.notes) (some true, #[.onlyReceiver 0 1])
    s.eq "options per participant" r.options #[1, 3, 3, 3]

def uniformity (s : Suite) : IO Unit := do
  IO.println "uniformity"
  -- χ² bounds at p ≈ 0.001, so that a correct sampler fails about once in a thousand seeds; the
  -- seeds are fixed, so a run is reproducible.
  let free4 := Problem.free (names 4)
  let (c, bad) := histogram free4 4500
  s.check s!"derangements of 4 by rejection: χ² {chiSquare c 4500} (df 8)"
    (bad == 0 && c.size == 9 && chiSquare c 4500 < 26.1)
  let (c, bad) := histogram free4 2700 { rejectionTries := 0, mixSteps := some 60 }
  s.check s!"derangements of 4 by search and mixing: χ² {chiSquare c 2700} (df 8)"
    (bad == 0 && c.size == 9 && chiSquare c 2700 < 26.1)
  let circle5 := { Problem.free (names 5) with singleCycle := true }
  let (c, bad) := histogram circle5 4800
  s.check s!"circles of 5 by rejection: χ² {chiSquare c 4800} (df 23)"
    (bad == 0 && c.size == 24 && chiSquare c 4800 < 49.7)
  let (c, bad) := histogram circle5 2400 { rejectionTries := 0, mixSteps := some 80 }
  s.check s!"circles of 5 by search and mixing: χ² {chiSquare c 2400} (df 23)"
    (bad == 0 && c.size == 24 && chiSquare c 2400 < 49.7)
  -- Each may give only to the next or the one after: two valid draws, which differ by moving
  -- all four receivers along at once. No swap of two and no rotation of three is valid on the way,
  -- so only the long rotation connects them.
  let ring := (List.range 4).foldl (fun p g => (List.range 4).foldl (fun p r =>
      if r == (g + 1) % 4 || r == (g + 2) % 4 then p else p.forbid g r 1) p) (Problem.free (names 4))
  match prepare ring with
  | .error _ => s.check "the ring is feasible" false
  | .ok q =>
    let ends := (List.range 1000).map fun i => (mix q #[1, 2, 3, 0] 400).run' (Rng.ofSeed (5000 + i))
    let c := #[(ends.filter (· == #[1, 2, 3, 0])).length, (ends.filter (· == #[2, 3, 0, 1])).length]
    s.check s!"two draws connected only by a rotation of four: the chain from one reaches both {c} (df 1)"
      (c[0]! + c[1]! == 1000 && chiSquare c 1000 < 10.9)
  -- Three chains of required pairs and one person: the circles are the orders of four blocks.
  let chains := problemOf "require(p0, p1).\nrequire(p2, p3).\nrequire(p4, p5).\nsingle_cycle." (people 7)
  let k := (bruteValid chains).size
  let (c, bad) := histogram chains (k * 300) { rejectionTries := 0, mixSteps := some 60 }
  s.check s!"circles through three required chains by search and mixing: {k} draws, χ² {chiSquare c (k * 300)} (df 5)"
    (k == 6 && bad == 0 && c.size == 6 && chiSquare c (k * 300) < 20.5)
  let couples := problemOf "forbid(G, R) :- household(G, H), household(R, H).\nno_mutual."
    ((Array.range 6).map fun i => { key := s!"p{i}", name := s!"P{i}", household := some s!"h{i / 2}" })
  let k := (bruteValid couples).size
  let (c, bad) := histogram couples (k * 60) { rejectionTries := 0, mixSteps := some 150 }
  s.check s!"three couples, no mutual pairs, by mixing: {k} draws, χ² {chiSquare c (k * 60)}"
    (bad == 0 && c.size == k && chiSquare c (k * 60) < k.toFloat + 4.0 * k.toFloat.sqrt + 10)
  -- Soft rules: a draw's probability is proportional to 2 ^ weight.
  let soft := problemOf "prefer(p0, p1, 2)." (people 3)
  let (c, _) := histogram soft 4000
  let p01 := (bruteValid soft).idxOf? #[1, 2, 0] |>.getD 0
  let share := c[p01]!.toFloat / 4000
  s.check s!"weight 2 makes a draw four times as likely: {share} (expected 0.8)"
    (share > 0.77 && share < 0.83)

/-- A random problem of up to seven participants. -/
def randomProblem (seed : Nat) : Problem := Id.run do
  let (n, rng) := (below 6).run (Rng.ofSeed seed)
  let n := n + 2
  let mut rng := rng
  let mut p := Problem.free (names n)
  let (density, r) := (below 5).run rng
  rng := r
  for g in [0:n] do
    for r in [0:n] do
      let (x, r') := (below 10).run rng
      rng := r'
      if g != r && x < density then p := p.forbid g r (g * n + r + 1)
  let (flags, r) := (below 4).run rng
  rng := r
  p := { p with singleCycle := flags % 2 == 1, noMutual := flags / 2 == 1 }
  let (reqs, r) := (below 3).run rng
  rng := r
  for k in [0:reqs] do
    let (g, r) := (below n).run rng
    let (t, r) := (below n).run r
    rng := r
    p := { p with required := p.required.push (g, t, 100 + k) }
  return p

def properties (s : Suite) : IO Unit := do
  IO.println "properties"
  let mut agree := 0
  let mut disagree : Array Nat := #[]
  let mut drawn := 0
  for seed in [0:400] do
    let p := randomProblem seed
    let exists_ := !(bruteValid p).isEmpty
    match runDraw p seed with
    | .ok σ => if valid p σ && exists_ then agree := agree + 1; drawn := drawn + 1 else disagree := disagree.push seed
    | .error _ => if exists_ then disagree := disagree.push seed else agree := agree + 1
    let r := (feasibility p).run' (Rng.ofSeed seed)
    if r.feasible != some exists_ then disagree := disagree.push seed
  s.check s!"400 random problems: every draw satisfies every rule, and a draw is found exactly when one exists ({drawn} drawn)"
    (disagree.isEmpty && agree == 400) s!"disagree on seeds {disagree}"
  -- Larger: forty people in eight households, one circle, no repeats from last year.
  let big : Array Person := (Array.range 40).map fun i =>
    { key := s!"p{i}", name := s!"P{i}", household := some s!"h{i % 8}", groups := #[s!"g{i % 3}"] }
  let last : Array Past := (Array.range 40).map fun i => ⟨s!"p{i}", s!"p{(i + 1) % 40}", 1⟩
  match compile "forbid(G, R) :- household(G, H), household(R, H).\nforbid(G, R) :- gave(G, R, Ago), Ago <= 1.\nprefer(G, R) :- group(G, X), group(R, Y), X != Y.\nsingle_cycle.\nno_mutual." big last with
  | .error ds => s.check "forty people compile" false (toString (ds.map Diagnostic.render))
  | .ok c =>
    let ok := (List.range 5).all fun seed => match runDraw c.problem seed with
      | .ok σ => valid c.problem σ
      | .error _ => false
    s.check "forty people, eight households, one circle, no repeats: valid draws" ok
  -- Tight: a circle where each may give only to the next two.
  let tight := (List.range 30).foldl (fun p g => (List.range 30).foldl (fun p r =>
      if r == (g + 1) % 30 || r == (g + 2) % 30 then p else p.forbid g r 1) p)
    { Problem.free (names 30) with singleCycle := true }
  s.check "a tight circle of thirty is found by search"
    (match runDraw tight 5 with | .ok σ => valid tight σ | .error _ => false)

end WichtelTests
