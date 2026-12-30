import Wichtel.Random

/-!
# The solver

A *problem* is what the rules come to for one round: for each pair giver → receiver, the
clauses that forbid it; the pairs some clause requires; the weight of each pair; and whether the
draw is one circle (`single_cycle`) and free of pairs giving to each other (`no_mutual`).

A *draw* is a permutation `σ` of the participants, `σ g` being whom `g` gives to.

How a draw is found:

1. **Checks that explain.** Before any search, the reasons a draw can fail that can be named:
   a giver with nobody left to give to, a receiver nobody may give to, a set of givers that
   share too few receivers between them (Hall's condition, from a maximum matching), required
   pairs that contradict each other or the rules, required pairs that close a small circle when
   one circle is asked for.
2. **Rejection sampling.** A uniformly random permutation (or circle) that keeps the required
   pairs, kept if it satisfies every rule. What this returns is exactly uniform among the valid
   draws, and with rules that leave most draws valid it succeeds within a few tries.
3. **Search.** Backtracking that always continues with the giver who has the fewest receivers
   left, tries receivers in random order, checks that every receiver still has a giver, and
   never closes a circle early when one circle is asked for; restarted with a growing step limit,
   so that one unlucky early choice does not cost the whole budget. A search that runs to the end
   without a limit proves that no draw exists.
4. **Mixing.** A draw found by the search is not uniform, so it is the start of a Markov chain
   over valid draws: swap the receivers of two givers, rotate them among three, or rotate them
   along a random sequence of any length (for a circle: exchange two people's places in it, or
   with required pairs, two chains' places). Each step is accepted if the result is valid, and
   — with soft rules — with the Metropolis probability for the target in which a draw's
   probability is proportional to `2 ^ (total weight)`. Without soft rules that target is the
   uniform distribution. Every move is as likely as the one undoing it, so the target is
   stationary; whether the chain can reach every valid draw is discussed at `mix`.
-/

namespace Wichtel.Solver

structure Problem where
  /-- Display names, for explanations. -/
  names : Array String
  /-- `forbidden[g][r]`: the clauses (by number) that forbid `g → r`. -/
  forbidden : Array (Array (Array Nat))
  /-- The required pairs: giver, receiver, and the clause that requires it. -/
  required : Array (Nat × Nat × Nat) := #[]
  /-- `weight[g][r]`: the soft rules' total weight for `g → r`; empty for none. -/
  weight : Array (Array Int) := #[]
  singleCycle : Bool := false
  noMutual : Bool := false
  deriving Inhabited, Repr

def Problem.n (p : Problem) : Nat := p.names.size

def Problem.w (p : Problem) (g r : Nat) : Int :=
  (p.weight[g]?.bind (·[r]?)).getD 0

def Problem.forbiddenBy (p : Problem) (g r : Nat) : Array Nat :=
  (p.forbidden[g]?.bind (·[r]?)).getD #[]

/-- A problem with no rules beyond "nobody gives to themselves". -/
def Problem.free (names : Array String) : Problem :=
  { names, forbidden := Array.replicate names.size (Array.replicate names.size #[]) }

/-- Forbid `g → r` by clause `rule`. -/
def Problem.forbid (p : Problem) (g r : Nat) (rule : Nat := 0) : Problem :=
  { p with forbidden := p.forbidden.modify g (·.modify r (·.push rule)) }

/-- What stands in the way of a draw. Indices are participants; `rules` are clause numbers. -/
inductive Issue where
  | tooFew (n : Nat)
  | requireTwice (giver r1 r2 rule1 rule2 : Nat)
  | requireShared (g1 g2 receiver rule1 rule2 : Nat)
  | requireSelf (giver rule : Nat)
  | requireForbidden (giver receiver rule : Nat) (by_ : Array Nat)
  /-- `giver` can give to nobody. `reserved`: receivers another giver is required to take. -/
  | noReceiver (giver : Nat) (rules : Array Nat) (reserved : Array Nat)
  | noGiver (receiver : Nat) (rules : Array Nat)
  /-- These givers can only give to these receivers, which are fewer. -/
  | crowded (givers receivers : Array Nat) (rules : Array Nat)
  /-- One circle is asked for, but the required pairs close a smaller one. -/
  | shortCircle (members : Array Nat) (rules : Array Nat)
  | mutualRequired (a b : Nat) (rules : Array Nat)
  | twoMutual
  /-- The search went through every possibility: no draw satisfies all rules at once. -/
  | noAssignment (singleCycle noMutual : Bool)
  | gaveUp (steps : Nat)
  /-- The search ran out of its time, `seconds`, without finding a draw or proving there is none. -/
  | outOfTime (seconds : Nat)
  deriving Inhabited, Repr, BEq

def Issue.kind : Issue → String
  | .tooFew .. => "too_few" | .requireTwice .. => "require_twice"
  | .requireShared .. => "require_shared" | .requireSelf .. => "require_self"
  | .requireForbidden .. => "require_forbidden" | .noReceiver .. => "no_receiver"
  | .noGiver .. => "no_giver" | .crowded .. => "crowded" | .shortCircle .. => "short_circle"
  | .mutualRequired .. => "mutual_required" | .twoMutual => "two_mutual"
  | .noAssignment .. => "no_assignment" | .gaveUp .. => "gave_up"
  | .outOfTime .. => "out_of_time"

/-- The participants an issue is about, in the order its message names them. -/
def Issue.people : Issue → Array Nat
  | .requireTwice g a b _ _ => #[g, a, b]
  | .requireShared a b r _ _ => #[a, b, r]
  | .requireSelf g _ => #[g]
  | .requireForbidden g r _ _ => #[g, r]
  | .noReceiver g _ res => #[g] ++ res
  | .noGiver r _ => #[r]
  | .crowded gs _ _ => gs
  | .shortCircle ms _ => ms
  | .mutualRequired a b _ => #[a, b]
  | _ => #[]

/-- The clauses an issue is about. -/
def Issue.rules : Issue → Array Nat
  | .requireTwice _ _ _ a b | .requireShared _ _ _ a b => #[a, b]
  | .requireSelf _ r => #[r]
  | .requireForbidden _ _ r by_ => #[r] ++ by_
  | .noReceiver _ rs _ | .noGiver _ rs | .crowded _ _ rs | .shortCircle _ rs
  | .mutualRequired _ _ rs => rs
  | _ => #[]

private def sortNats (a : Array Nat) : Array Nat := (a.toList.eraseDups.toArray.qsort (· < ·))

/-- `a`, `a and b`, `a, b and c`. -/
def andList (xs : List String) : String :=
  match xs.reverse with
  | [] => "" | [x] => x
  | last :: rest => ", ".intercalate rest.reverse ++ " and " ++ last

def numberWord (n : Nat) : String :=
  match n with
  | 0 => "no" | 1 => "one" | 2 => "two" | 3 => "three" | 4 => "four" | 5 => "five"
  | 6 => "six" | 7 => "seven" | 8 => "eight" | 9 => "nine" | 10 => "ten" | n => toString n

/-- The issue in English. `label n` names clause `n`, e.g. `rule 2 (line 5)`. -/
def Issue.message (i : Issue) (names : Array String) (label : Nat → String) : String :=
  let nm (k : Nat) := names[k]?.getD s!"#{k}"
  let rules (rs : Array Nat) := andList ((sortNats rs).toList.map label)
  match i with
  | .tooFew n => s!"A draw needs at least two participants; this round has {numberWord n}."
  | .requireTwice g a b ra rb =>
    s!"{nm g} is required to give to {nm a} ({label ra}) and to {nm b} ({label rb}), but \
      everyone gives exactly one present."
  | .requireShared a b r ra rb =>
    s!"{nm r} is required to receive from {nm a} ({label ra}) and from {nm b} ({label rb}), \
      but everyone receives exactly one present."
  | .requireSelf g r => s!"{label r} requires {nm g} to give to themselves."
  | .requireForbidden g r rq by_ =>
    s!"{label rq} requires {nm g} to give to {nm r}, but {rules by_} forbid{if by_.size == 1 then "s" else ""} it."
  | .noReceiver g rs res =>
    let excl := if rs.isEmpty then "" else s!"excluded by {rules rs}"
    let resv := if res.isEmpty then ""
      else s!"{andList (res.toList.map nm)} {if res.size == 1 then "is" else "are"} required to receive from someone else"
    let why := if excl.isEmpty then resv else if resv.isEmpty then excl else excl ++ ", and " ++ resv
    s!"{nm g} can give to nobody: all receivers are {why}."
  | .noGiver r rs => s!"Nobody can give to {nm r}: all givers are excluded by {rules rs}."
  | .crowded gs rs ws =>
    s!"{andList (gs.toList.map nm)} can only give to {andList (rs.toList.map nm)}: \
      {numberWord gs.size} givers for {numberWord rs.size} receiver{if rs.size == 1 then "" else "s"}. \
      Everyone else is excluded for them by {rules ws}."
  | .shortCircle ms rs =>
    s!"The draw is to be one circle through everyone (single_cycle), but the required pairs \
      ({rules rs}) close the smaller circle {" → ".intercalate ((ms.toList ++ ms.toList.take 1).map nm)}."
  | .mutualRequired a b rs =>
    s!"Pairs that give to each other are excluded (no_mutual), but {rules rs} require \
      {nm a} → {nm b} and {nm b} → {nm a}."
  | .twoMutual => "With two participants, they can only give to each other, which no_mutual excludes."
  | .noAssignment sc nm' =>
    let extra := match sc, nm' with
      | true, true => " in one circle and without pairs giving to each other"
      | true, false => " in one circle (single_cycle)"
      | false, true => " without pairs giving to each other (no_mutual)"
      | false, false => " at the same time"
    s!"No draw satisfies all rules: everyone has someone they may give to, but not{extra}. \
      Every possibility was tried."
  | .gaveUp steps =>
    s!"The search stopped after {steps} steps without finding a draw or proving that there is \
      none; the rules are very tight. Loosening one of them will help."
  | .outOfTime secs =>
    s!"The search stopped after its time limit of {secs} second{if secs == 1 then "" else "s"} \
      without finding a draw or proving that there is none; the rules are very tight. Loosening \
      one of them will help."

/-- A hint that does not stop the draw. -/
inductive Note where
  /-- `giver` can only give to `receiver`: anyone who knows the rules knows this pair. -/
  | onlyReceiver (giver receiver : Nat)
  | onlyGiver (receiver giver : Nat)
  deriving Inhabited, Repr, BEq

def Note.kind : Note → String
  | .onlyReceiver .. => "only_receiver" | .onlyGiver .. => "only_giver"

def Note.people : Note → Array Nat
  | .onlyReceiver g r => #[g, r] | .onlyGiver r g => #[r, g]

def Note.message (n : Note) (names : Array String) : String :=
  let nm (k : Nat) := names[k]?.getD s!"#{k}"
  match n with
  | .onlyReceiver g r => s!"{nm g} can only give to {nm r}: whoever knows the rules knows this pair."
  | .onlyGiver r g => s!"Only {nm g} can give to {nm r}: whoever knows the rules knows this pair."

/-! ## Preparation -/

/-- A problem ready to search: the matrix of allowed pairs with the required ones in force. -/
structure Prep where
  p : Problem
  /-- `ok[g][r]`: `g → r` is allowed by every rule and by every required pair. -/
  ok : Array (Array Bool)
  dom : Array (Array Nat)
  /-- The required receiver of each giver. -/
  forced : Array (Option Nat)
  weighted : Bool
  deriving Inhabited

def Prep.n (q : Prep) : Nat := q.p.n
def Prep.allowed (q : Prep) (g r : Nat) : Bool := (q.ok[g]?.bind (·[r]?)).getD false

/-- Kuhn's augmenting paths: a maximum matching of givers to receivers, or a set of givers
whose receivers are too few (Hall's condition), with those receivers. -/
def hallViolation (dom : Array (Array Nat)) (n : Nat) : Option (Array Nat × Array Nat) := Id.run do
  let mut matchR : Array (Option Nat) := Array.replicate n none
  for u in [0:n] do
    -- An iterative depth-first search for an augmenting path from `u`.
    let mut visitedR : Array Bool := Array.replicate n false
    let mut parentR : Array (Option Nat) := Array.replicate n none
    let mut stack : Array Nat := #[u]
    let mut found : Option Nat := none
    while !stack.isEmpty && found.isNone do
      let g := stack.back!
      stack := stack.pop
      for r in dom[g]! do
        if found.isNone && !visitedR[r]! then
          visitedR := visitedR.set! r true
          parentR := parentR.set! r (some g)
          match matchR[r]! with
          | none => found := some r
          | some g' => stack := stack.push g'
    match found with
    | some r0 =>
      -- Flip the path back to `u`.
      let mut r := r0
      let mut fuel := n + 1
      while fuel > 0 do
        fuel := fuel - 1
        let g := parentR[r]!.get!
        -- The receiver `g` held before, if any, is next along the path.
        let prev := (List.range n).find? fun r' => matchR[r']! == some g
        matchR := matchR.set! r (some g)
        match prev with
        | some r' => if g == u then fuel := 0 else r := r'
        | none => fuel := 0
    | none =>
      let rs := (List.range n).filter (visitedR[·]!) |>.toArray
      let gs := #[u] ++ rs.filterMap (matchR[·]!)
      return some (sortNats gs, rs)
  return none

/-- The checks that explain, and the matrix the search runs on. -/
def prepare (p : Problem) : Except (Array Issue) Prep := do
  let n := p.n
  if n < 2 then throw #[.tooFew n]
  -- Required pairs: consistent among themselves and with the rules.
  let mut issues : Array Issue := #[]
  let mut forced : Array (Option (Nat × Nat)) := Array.replicate n none
  let mut forcedIn : Array (Option (Nat × Nat)) := Array.replicate n none
  for (g, r, rule) in p.required do
    if g == r then issues := issues.push (.requireSelf g rule)
    else
      match forced[g]! with
      | some (r', rule') =>
        if r' != r then issues := issues.push (.requireTwice g r' r rule' rule)
      | none =>
        match forcedIn[r]! with
        | some (g', rule') => issues := issues.push (.requireShared g' g r rule' rule)
        | none =>
          forced := forced.set! g (some (r, rule))
          forcedIn := forcedIn.set! r (some (g, rule))
          let by_ := p.forbiddenBy g r
          if !by_.isEmpty then issues := issues.push (.requireForbidden g r rule by_)
  if !issues.isEmpty then throw issues
  let ok := (Array.range n).map fun g => (Array.range n).map fun r =>
    g != r && (p.forbiddenBy g r).isEmpty &&
    (match forced[g]! with | some (r', _) => r' == r | none => true) &&
    (match forcedIn[r]! with | some (g', _) => g' == g | none => true)
  let dom := (Array.range n).map fun g => (Array.range n).filter fun r => ok[g]![r]!
  -- Whoever has nobody, either way.
  for g in [0:n] do
    if dom[g]!.isEmpty then
      let others := (List.range n).filter (· != g)
      let rules := others.foldl (fun acc r => acc ++ p.forbiddenBy g r) #[]
      let reserved := others.filter (fun r => (p.forbiddenBy g r).isEmpty &&
        (match forcedIn[r]! with | some (g', _) => g' != g | none => false))
      let rules := rules ++ (reserved.filterMap fun r => forcedIn[r]!.map (·.2)).toArray
      issues := issues.push (.noReceiver g (sortNats rules) reserved.toArray)
  for r in [0:n] do
    if (List.range n).all (fun g => !ok[g]![r]!) then
      let rules := (List.range n).foldl (fun acc g => if g == r then acc else acc ++ p.forbiddenBy g r) #[]
      issues := issues.push (.noGiver r (sortNats rules))
  if !issues.isEmpty then throw issues
  -- Hall's condition.
  if let some (gs, rs) := hallViolation dom n then
    let rules := gs.foldl (fun acc g => (List.range n).foldl (fun acc r =>
      if rs.contains r then acc else acc ++ p.forbiddenBy g r) acc) #[]
    throw #[.crowded gs rs (sortNats rules)]
  -- Required pairs and the shape of the draw.
  if p.noMutual then
    if n == 2 then throw #[.twoMutual]
    for g in [0:n] do
      if let some (r, rule) := forced[g]! then
        if let some (g', rule') := forced[r]! then
          if g' == g && g < r then issues := issues.push (.mutualRequired g r #[rule, rule'])
  if p.singleCycle then
    let mut seen : Array Bool := Array.replicate n false
    for s in [0:n] do
      if !seen[s]! then
        let mut path : Array Nat := #[]
        let mut rules : Array Nat := #[]
        let mut x := s
        let mut fuel := n + 1
        let mut closed := false
        while fuel > 0 do
          fuel := fuel - 1
          match forced[x]! with
          | some (y, rule) =>
            path := path.push x
            rules := rules.push rule
            if y == s then closed := true; fuel := 0
            else if path.contains y then fuel := 0
            else x := y
          | none => fuel := 0
        for y in path do seen := seen.set! y true
        if closed && path.size < n then issues := issues.push (.shortCircle path (sortNats rules))
  if !issues.isEmpty then throw issues
  let weighted := (List.range n).any fun g => (List.range n).any fun r => ok[g]![r]! && p.w g r != 0
  return { p, ok, dom, forced := forced.map (·.map (·.1)), weighted }

/-! ## Validity -/

/-- Whether `σ` is a draw that satisfies every rule of the problem. -/
def valid (p : Problem) (σ : Array Nat) : Bool := Id.run do
  let n := p.n
  if σ.size != n then return false
  let mut seen := Array.replicate n false
  for g in [0:n] do
    let r := σ[g]!
    if r ≥ n || seen[r]! || r == g || !(p.forbiddenBy g r).isEmpty then return false
    seen := seen.set! r true
    if p.noMutual && σ[r]! == g then return false
  for (g, r, _) in p.required do
    if σ[g]! != r then return false
  if p.singleCycle then
    let mut x := 0
    let mut len := 0
    repeat
      x := σ[x]!
      len := len + 1
      if x == 0 || len > n then break
    if len != n then return false
  return true

def totalWeight (p : Problem) (σ : Array Nat) : Int :=
  (List.range σ.size).foldl (fun acc g => acc + p.w g σ[g]!) 0

/-! ## Rejection sampling -/

/-- A uniformly random permutation (or circle) that keeps the required pairs. -/
def randomCandidate (q : Prep) : RandM (Array Nat) := do
  let n := q.n
  if q.p.singleCycle then
    -- Contract the required pairs into chains; a random circle of the chains.
    let hasIn := (List.range n).foldl (fun a g => match q.forced[g]! with
      | some r => a.set! r true | none => a) (Array.replicate n false)
    let mut chains : Array (Array Nat) := #[]
    for h in [0:n] do
      if !hasIn[h]! then
        let mut c := #[h]
        let mut x := h
        while (q.forced[x]!).isSome && c.size ≤ n do
          x := q.forced[x]!.get!
          c := c.push x
        chains := chains.push c
    if chains.isEmpty then
      -- The required pairs are the circle.
      return (Array.range n).map fun g => q.forced[g]!.getD g
    let rest ← shuffle (chains.extract 1 chains.size)
    let order := #[chains[0]!] ++ rest
    let mut σ := Array.replicate n 0
    for i in [0:order.size] do
      let c := order[i]!
      for j in [0:c.size - 1] do
        σ := σ.set! c[j]! c[j+1]!
      σ := σ.set! c.back! order[(i + 1) % order.size]![0]!
    return σ
  else
    let free := (Array.range n).filter fun g => q.forced[g]!.isNone
    let taken := (List.range n).foldl (fun a g => match q.forced[g]! with
      | some r => a.set! r true | none => a) (Array.replicate n false)
    let open_ := (Array.range n).filter fun r => !taken[r]!
    let perm ← shuffle open_
    let mut σ := (Array.range n).map fun g => q.forced[g]!.getD g
    for i in [0:free.size] do
      σ := σ.set! free[i]! perm[i]!
    return σ

def rejection (q : Prep) (tries : Nat) : RandM (Option (Array Nat)) := do
  for _ in [0:tries] do
    let σ ← randomCandidate q
    if valid q.p σ then return some σ
  return none

/-! ## Search -/

inductive Found where
  | found (σ : Array Nat)
  | dead
  | limit
  | outOfTime
  deriving Inhabited

structure SState where
  succ : Array (Option Nat)
  pred : Array (Option Nat)
  count : Nat := 0
  nodes : Nat := 0
  rng : Rng

/-- The search runs in a monad `m` that can tell whether its time is up (`IO`, with a clock),
or never runs out of it (`Id`, in the tests, so that they do not depend on the machine). -/
abbrev SearchM (m : Type → Type) := StateT SState m

/-- How a search is bounded: by steps, and by a clock that says when time is up. -/
structure Clock (m : Type → Type) where
  /-- Whether the time is up. Asked every `every` steps. -/
  expired : m Bool
  every : Nat := 1024
  /-- The time allowed, for the message. -/
  seconds : Nat := 0

def Clock.never {m : Type → Type} [Monad m] : Clock m := { expired := pure false }

/-- A clock that runs out `seconds` from now. -/
def Clock.after (seconds : Nat) : IO (Clock IO) := do
  let start ← IO.monoMsNow
  return { expired := return (← IO.monoMsNow) - start ≥ seconds * 1000, seconds }

/-- A random step, in any monad. -/
def liftR {m : Type → Type} [Monad m] {α : Type} (x : RandM α) : StateT Rng m α :=
  fun rng => pure (x.run rng)

private def liftRand {m : Type → Type} [Monad m] {α : Type} (x : RandM α) : SearchM m α := do
  let s ← get
  let (a, rng) := x.run s.rng
  set { s with rng }
  return a

/-- Whether `g → r` can be added: allowed, `r` free, no mutual pair, no early circle. -/
def canAssign (q : Prep) (st : SState) (g r : Nat) : Bool := Id.run do
  if !q.allowed g r || st.pred[r]!.isSome then return false
  if q.p.noMutual && st.succ[r]! == some g then return false
  if q.p.singleCycle then
    let mut x := r
    let mut len := 1
    while (st.succ[x]!).isSome && len ≤ q.n do
      x := st.succ[x]!.get!
      len := len + 1
    if x == g && len < q.n then return false
  return true

private partial def dfs {m : Type → Type} [Monad m] (q : Prep) (clock : Clock m) (limit : Nat) :
    SearchM m Found := do
  let st ← get
  let n := q.n
  if st.count == n then return .found (st.succ.map (·.getD 0))
  if st.nodes ≥ limit then return .limit
  if st.nodes % clock.every == clock.every - 1 then
    if ← (clock.expired : m Bool) then return .outOfTime
  set { st with nodes := st.nodes + 1 }
  -- The giver with the fewest options; ties broken at random.
  let mut best : Option (Nat × Array Nat) := none
  let mut ties := 0
  for g in [0:n] do
    if st.succ[g]!.isNone then
      let cands := q.dom[g]!.filter (canAssign q st g ·)
      if cands.isEmpty then return .dead
      match best with
      | none => best := some (g, cands); ties := 1
      | some (_, b) =>
        if cands.size < b.size then best := some (g, cands); ties := 1
        else if cands.size == b.size then
          ties := ties + 1
          if (← liftRand (below ties)) == 0 then best := some (g, cands)
  -- Every receiver left still has a giver.
  for r in [0:n] do
    if st.pred[r]!.isNone then
      if !((List.range n).any fun g => st.succ[g]!.isNone && q.allowed g r) then return .dead
  let some (g, cands) := best | return .dead
  let cands ← liftRand (shuffle cands)
  for r in cands do
    modify fun s => { s with succ := s.succ.set! g (some r), pred := s.pred.set! r (some g)
                             count := s.count + 1 }
    match ← dfs q clock limit with
    | .found σ => return .found σ
    | .limit => return .limit
    | .outOfTime => return .outOfTime
    | .dead =>
      modify fun s => { s with succ := s.succ.set! g none, pred := s.pred.set! r none
                               count := s.count - 1 }
  return .dead

/-- What the search found: a draw, a proof that there is none, or neither within the budget. -/
inductive SearchResult where
  | found (σ : Array Nat)
  | none
  | gaveUp (steps : Nat)
  | outOfTime (seconds : Nat)
  deriving Inhabited

/-- Restarts with a doubling step limit, until `budget` steps are spent or the clock runs out. -/
def search {m : Type → Type} [Monad m] (q : Prep) (budget : Nat := 400000)
    (clock : Clock m := Clock.never) : StateT Rng m SearchResult := do
  let n := q.n
  let mut limit := 50 * n + 100
  let mut spent := 0
  while spent < budget do
    let lim := min limit (budget - spent)
    let rng ← get
    let (res, st) ← (dfs q clock lim).run { succ := Array.replicate n none
                                            pred := Array.replicate n none, rng }
    set st.rng
    spent := spent + st.nodes
    match res with
    | .found σ => return .found σ
    | .dead => return .none
    | .limit => limit := limit * 2
    | .outOfTime => return .outOfTime clock.seconds
  return .gaveUp spent

/-! ## Mixing -/

/-- How many steps of the chain follow a draw found by search. -/
def mixSteps (n : Nat) : Nat := min 200000 (max 5000 (30 * n * n))

/-- Metropolis acceptance of a change in weight `delta`: the target is `2 ^ weight`. -/
private def accept (delta : Int) : RandM Bool := do
  if delta ≥ 0 then return true
  let pr := Float.pow 2.0 (Float.ofInt delta)
  return (← unit) < pr

/-- Run the chain from the valid draw `σ`.

Without `single_cycle` and `no_mutual` the chain reaches every valid draw from every other, so it
converges to its target: two valid draws `σ`, `σ'` differ along the cycles of `σ⁻¹ ∘ σ'`, and
moving the receivers of one such cycle `g₁ → g₂ → … → gₖ` one step along it (`gᵢ` gets
`σ gᵢ₊₁ = σ' gᵢ`) gives a valid draw again — every pair in it is one of `σ'`, and forbidden and
required pairs are conditions on single pairs. The long rotation is that move, for any `k`.

With `single_cycle` or `no_mutual`, validity is not a condition on single pairs any more, and
there are rule sets whose valid draws the moves do not connect; the chain then samples among the
draws reachable from the one the search found. Rejection sampling, which is exact, is tried first
for that reason; the chain is the fallback for rules that leave few valid draws. -/
def mix (q : Prep) (σ : Array Nat) (steps : Nat) : RandM (Array Nat) := do
  let n := q.n
  if n < 3 then return σ
  let p := q.p
  let mut σ := σ
  let mut inv := Array.replicate n 0
  for g in [0:n] do inv := inv.set! σ[g]! g
  let hasIn := (List.range n).foldl (fun a g => match q.forced[g]! with
    | some r => a.set! r true | none => a) (Array.replicate n false)
  let hasForced := hasIn.any id
  let heads := (Array.range n).filter (!hasIn[·]!)
  -- The givers, in an order that partial shuffles keep changing: the first `k` of it after a
  -- partial shuffle are a uniformly random sequence of `k` different givers.
  let mut pool := Array.range n
  for _ in [0:steps] do
    if p.singleCycle && hasForced then
      -- Exchange the places of two blocks — maximal chains of required pairs — in the circle.
      -- Moving single people would never change the order of the chains among themselves.
      if heads.size < 3 then continue
      let i ← below heads.size
      let j ← below heads.size
      if i == j then continue
      -- The circle from the first block's head, cut into blocks.
      let mut blocks : Array (Array Nat) := #[]
      let mut x := heads[i]!
      for _ in [0:n] do
        if hasIn[x]! then blocks := blocks.modify (blocks.size - 1) (·.push x)
        else blocks := blocks.push #[x]
        x := σ[x]!
      let some k := blocks.findIdx? (·[0]? == some heads[j]!) | continue
      let b0 := blocks[0]!
      blocks := (blocks.set! 0 blocks[k]!).set! k b0
      let order := blocks.flatten
      let mut σ' := σ
      for t in [0:n] do σ' := σ'.set! order[t]! order[(t + 1) % n]!
      if (List.range n).all fun g => q.allowed g σ'[g]! then
        if ← accept (totalWeight p σ' - totalWeight p σ) then
          σ := σ'
          for g in [0:n] do inv := inv.set! σ[g]! g
    else if p.singleCycle then
      -- Exchange the places of `x` and `y` in the circle: σ' = τ σ τ with τ = (x y).
      let x ← below n
      let y ← below n
      if x == y then continue
      let τ (i : Nat) := if i == x then y else if i == y then x else i
      let changed := [x, y, inv[x]!, inv[y]!].eraseDups
      let new := changed.map fun g => (g, τ (σ[τ g]!))
      if new.all (fun (g, r) => q.allowed g r) then
        let delta := new.foldl (fun d (g, r) => d + p.w g r - p.w g σ[g]!) 0
        if ← accept delta then
          for (g, r) in new do σ := σ.set! g r
          for (g, r) in new do inv := inv.set! r g
    else if (← below 3) == 0 then
      -- Rotate the receivers along `a₁, …, aₖ`: `aᵢ` gets `σ aᵢ₊₁`, the last gets `σ a₁`. The
      -- sequence in reverse undoes it, and is as likely.
      let k := 2 + (← below (n - 1))
      for i in [0:k] do
        let j := i + (← below (n - i))
        pool := pool.swapIfInBounds i j
      let new := (List.range k).map fun i => (pool[i]!, σ[pool[(i + 1) % k]!]!)
      if new.all (fun (g, r) => q.allowed g r) then
        let σ' := new.foldl (fun s (g, r) => s.set! g r) σ
        let mutualOk := !p.noMutual || new.all fun (g, r) => σ'[r]! != g
        if mutualOk then
          let delta := new.foldl (fun d (g, r) => d + p.w g r - p.w g σ[g]!) 0
          if ← accept delta then
            σ := σ'
            for (g, r) in new do inv := inv.set! r g
    else
      let three := (← below 2) == 1
      let a ← below n
      let b ← below n
      let c ← below n
      if a == b || (three && (a == c || b == c)) then continue
      let new := if three then [(a, σ[b]!), (b, σ[c]!), (c, σ[a]!)] else [(a, σ[b]!), (b, σ[a]!)]
      if new.all (fun (g, r) => q.allowed g r) then
        let σ' := new.foldl (fun s (g, r) => s.set! g r) σ
        let mutualOk := !p.noMutual || new.all fun (g, r) => σ'[r]! != g
        if mutualOk then
          let delta := new.foldl (fun d (g, r) => d + p.w g r - p.w g σ[g]!) 0
          if ← accept delta then
            σ := σ'
            for (g, r) in new do inv := inv.set! r g
  return σ

/-! ## Draws and checks -/

structure Options where
  /-- Tries of rejection sampling before searching. -/
  rejectionTries : Nat := 3000
  searchBudget : Nat := 400000
  /-- Steps of mixing; by default `mixSteps n`. -/
  mixSteps : Option Nat := none
  deriving Inhabited

/-- A draw: uniform among the valid ones (with soft rules: weighted by `2 ^ weight`), or the
reasons there is none. The search stops when `clock` runs out. -/
def drawWith {m : Type → Type} [Monad m] (p : Problem) (opts : Options := {})
    (clock : Clock m := Clock.never) : StateT Rng m (Except (Array Issue) (Array Nat)) := do
  match prepare p with
  | .error is => return .error is
  | .ok q =>
    let steps := opts.mixSteps.getD (mixSteps q.n)
    if let some σ ← liftR (rejection q opts.rejectionTries) then
      if q.weighted then return .ok (← liftR (mix q σ steps)) else return .ok σ
    match ← search q opts.searchBudget clock with
    | .found σ => return .ok (← liftR (mix q σ steps))
    | .none => return .error #[.noAssignment p.singleCycle p.noMutual]
    | .gaveUp s => return .error #[.gaveUp s]
    | .outOfTime s => return .error #[.outOfTime s]

def draw (p : Problem) (opts : Options := {}) : RandM (Except (Array Issue) (Array Nat)) :=
  drawWith p opts

/-- What an organiser is told before the draw. -/
structure Report where
  /-- `none` when the search gave up. -/
  feasible : Option Bool
  issues : Array Issue := #[]
  notes : Array Note := #[]
  /-- For each participant: how many receivers the rules leave them. -/
  options : Array Nat := #[]
  deriving Inhabited

def feasibilityWith {m : Type → Type} [Monad m] (p : Problem) (budget : Nat := 2000000)
    (clock : Clock m := Clock.never) : StateT Rng m Report := do
  match prepare p with
  | .error is => return { feasible := some false, issues := is }
  | .ok q =>
    let n := q.n
    let options := q.dom.map (·.size)
    let mut notes := #[]
    for g in [0:n] do
      if q.forced[g]!.isNone && q.dom[g]!.size == 1 then
        notes := notes.push (.onlyReceiver g q.dom[g]![0]!)
    for r in [0:n] do
      let gs := (List.range n).filter (q.allowed · r)
      if let [g] := gs then
        if q.forced[g]! != some r && q.dom[g]!.size != 1 then notes := notes.push (.onlyGiver r g)
    if let some _ ← liftR (rejection q 200) then return { feasible := some true, notes, options }
    match ← search q budget clock with
    | .found _ => return { feasible := some true, notes, options }
    | .none => return { feasible := some false, issues := #[.noAssignment p.singleCycle p.noMutual]
                        notes, options }
    | .gaveUp s => return { feasible := none, issues := #[.gaveUp s], notes, options }
    | .outOfTime s => return { feasible := none, issues := #[.outOfTime s], notes, options }

def feasibility (p : Problem) (budget : Nat := 2000000) : RandM Report :=
  feasibilityWith p budget

end Wichtel.Solver
