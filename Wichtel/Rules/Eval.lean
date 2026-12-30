import Wichtel.Rules.Check

/-!
# The rule language: evaluation

Bottom-up, stratum by stratum: within a stratum the clauses are applied until nothing new is
derived, so a stratum's negations only ever look at predicates already complete. Every fact of
a predicate with a meaning (`forbid`, `require`, `prefer`, …) remembers which clauses derived it,
which is what an explanation names.

The work is bounded: a rule set whose joins would take more than `maxSteps` steps, or derive
more than `maxFacts` facts, is refused with a message rather than left to run.
-/

namespace Wichtel.Rules

abbrev Tuple := Array Val

structure Facts where
  rels : Std.HashMap String (Array Tuple) := {}
  sets : Std.HashMap String (Std.HashSet Tuple) := {}
  /-- For each fact `(sig, tuple)` of a predicate with a meaning: the clauses that derived it,
      by number. -/
  origin : Std.HashMap (String × Tuple) (Array Nat) := {}
  size : Nat := 0
  deriving Inhabited

def Facts.get (f : Facts) (sig : String) : Array Tuple := f.rels.getD sig #[]

def Facts.contains (f : Facts) (sig : String) (t : Tuple) : Bool :=
  (f.sets.get? sig).any (·.contains t)

/-- Add a fact; whether it is new. -/
def Facts.add (f : Facts) (sig : String) (t : Tuple) : Facts × Bool :=
  if f.contains sig t then (f, false)
  else
    ({ f with rels := f.rels.insert sig ((f.get sig).push t)
              sets := f.sets.insert sig ((f.sets.getD sig {}).insert t)
              size := f.size + 1 }, true)

def Facts.noteOrigin (f : Facts) (sig : String) (t : Tuple) (clause : Nat) : Facts :=
  let cur := f.origin.getD (sig, t) #[]
  if cur.contains clause then f else { f with origin := f.origin.insert (sig, t) (cur.push clause) }

def Facts.originOf (f : Facts) (sig : String) (t : Tuple) : Array Nat :=
  f.origin.getD (sig, t) #[]

def Facts.ofList (l : List (String × Tuple)) : Facts :=
  l.foldl (fun f (s, t) => (f.add s t).1) {}

/-! ## Compiled clauses: variables by number -/

inductive CTerm where
  | var (i : Nat)
  | val (v : Val)
  deriving Inhabited

inductive CLit where
  | pos (sig : String) (args : Array CTerm)
  /-- A negated condition; `true` in `anon` marks an argument that is an anonymous `_`. -/
  | neg (sig : String) (args : Array CTerm) (anon : Array Bool)
  | cmp (op : CmpOp) (l r : CTerm)
  deriving Inhabited

structure CClause where
  index : Nat
  sig : String
  head : Array CTerm
  /-- The body in the order it is evaluated: each test as soon as its variables are bound. -/
  body : Array CLit
  nvars : Nat
  deriving Inhabited

private def varIndex (vars : Array String) (v : String) : Nat := (vars.idxOf? v).getD 0

private def compileTerm (vars : Array String) : Term → CTerm
  | .var v => .var (varIndex vars v)
  | .val x => .val x

/-- Number the variables and order the body: positive conditions as written, every comparison
and negation placed right after the condition that binds its last variable. -/
def compileClause (c : Clause) : CClause := Id.run do
  let vars := (c.head.vars ++ c.body.toList.flatMap (fun
    | .pos a | .neg a => a.vars
    | .cmp _ l r _ => [l, r].flatMap fun t => match t with | .var v => [v] | _ => [])).eraseDups.toArray
  let ct := compileTerm vars
  let lit : Literal → CLit
    | .pos a => .pos a.sig (a.args.map ct)
    | .neg a => .neg a.sig (a.args.map ct) (a.args.map Term.isAnonymous)
    | .cmp op l r _ => .cmp op (ct l) (ct r)
  let mut pending := c.body.toList
  let mut bound : List String := []
  let mut order : Array CLit := #[]
  let isBound (bound : List String) (t : Term) := match t with
    | .var v => bound.contains v
    | .val _ => true
  -- Repeatedly: every test whose variables are bound, else the next positive condition.
  while !pending.isEmpty do
    let ready := pending.find? fun
      | .neg a => a.args.all fun t => t.isAnonymous || isBound bound t
      | .cmp .eq l r _ => isBound bound l || isBound bound r
      | .cmp _ l r _ => isBound bound l && isBound bound r
      | .pos _ => false
    match ready with
    | some l =>
      order := order.push (lit l)
      pending := pending.filter (fun x => x.render != l.render || x.position != l.position)
      if let .cmp .eq lt rt _ := l then
        for t in [lt, rt] do
          if let .var v := t then bound := v :: bound
    | none =>
      match pending.find? (fun | .pos _ => true | _ => false) with
      | some l@(.pos a) =>
        order := order.push (lit l)
        pending := pending.filter (fun x => x.render != l.render || x.position != l.position)
        bound := a.vars ++ bound
      | _ =>
        -- Unsafe leftovers; `check` refuses such a program, so this is not reached.
        order := order ++ (pending.map lit).toArray
        pending := []
  return { index := c.index, sig := c.head.sig, head := c.head.args.map ct, body := order
           nvars := vars.size }

/-! ## Evaluation -/

/-- The most join steps a rule set may take. -/
def maxSteps : Nat := 20000000
/-- The most facts a rule set may derive. -/
def maxFacts : Nat := 1000000

abbrev EvalM := StateT Nat (Except String)

private def tick : EvalM Unit := do
  let n ← get
  if n ≥ maxSteps then
    throw s!"the rules take more than {maxSteps} steps to evaluate; a rule probably joins \
      `participant` with itself more often than it needs to"
  set (n + 1)

private def termVal (env : Array (Option Val)) : CTerm → Option Val
  | .var i => env[i]!
  | .val v => some v

private def cmpVals (op : CmpOp) (a b : Val) : Bool :=
  match op with
  | .eq => a == b
  | .ne => a != b
  | .lt => a.lt b
  | .le => a.lt b || a == b
  | .gt => b.lt a
  | .ge => b.lt a || a == b

/-- Match `args` against `t` under `env`, binding unbound variables. -/
private def unify (env : Array (Option Val)) (args : Array CTerm) (t : Tuple) :
    Option (Array (Option Val)) := Id.run do
  if args.size != t.size then return none
  let mut env := env
  for i in [0:args.size] do
    match args[i]! with
    | .val v => if v != t[i]! then return none
    | .var j =>
      match env[j]! with
      | some v => if v != t[i]! then return none
      | none => env := env.set! j (some t[i]!)
  return some env

private partial def solveBody (facts : Facts) (lits : Array CLit) (i : Nat)
    (env : Array (Option Val)) (out : Array (Array (Option Val))) :
    EvalM (Array (Array (Option Val))) := do
  if h : i < lits.size then
    match lits[i] with
    | .pos sig args =>
      let mut out := out
      for t in facts.get sig do
        tick
        if let some env' := unify env args t then
          out ← solveBody facts lits (i + 1) env' out
      return out
    | .neg sig args anon =>
      tick
      let any := (facts.get sig).any fun t =>
        t.size == args.size && (List.range args.size).all fun k =>
          anon[k]! || termVal env args[k]! == some t[k]!
      if any then return out else solveBody facts lits (i + 1) env out
    | .cmp op l r =>
      tick
      match termVal env l, termVal env r, op with
      | some a, some b, _ => if cmpVals op a b then solveBody facts lits (i + 1) env out else return out
      | none, some b, .eq => match l with
        | .var j => solveBody facts lits (i + 1) (env.set! j (some b)) out
        | _ => return out
      | some a, none, .eq => match r with
        | .var j => solveBody facts lits (i + 1) (env.set! j (some a)) out
        | _ => return out
      | _, _, _ => return out
  else
    return out.push env

/-- The predicates whose facts remember the clauses that derived them. -/
def tracked (sig : String) : Bool :=
  ["forbid/2", "require/2", "prefer/2", "prefer/3", "avoid/2", "avoid/3"].contains sig

/-- Apply a clause once; whether anything new was derived. -/
private def applyClause (facts : Facts) (c : CClause) : EvalM (Facts × Bool) := do
  let envs ← solveBody facts c.body 0 (Array.replicate c.nvars none) #[]
  let mut facts := facts
  let mut changed := false
  for env in envs do
    let t := c.head.map fun x => (termVal env x).getD (.str "")
    let (f, new) := facts.add c.sig t
    facts := if tracked c.sig then f.noteOrigin c.sig t c.index else f
    if new then
      changed := true
      if facts.size > maxFacts then
        throw s!"the rules derive more than {maxFacts} facts"
  return (facts, changed)

/-- Evaluate a checked program over the given facts. -/
def evaluate (p : Program) (base : Facts) : Except String Facts := do
  let strata ← match stratify p with
    | .ok s => pure s
    | .error c => throw s!"{c.label} makes a predicate depend on its own negation"
  let compiled := p.clauses.map compileClause
  let top := strata.fold (fun m _ v => max m v) 0
  let run : EvalM Facts := do
    let mut facts := base
    for s in [0:top + 1] do
      let cs := compiled.filter fun c => strata.getD c.sig 0 == s
      let mut changed := true
      while changed do
        changed := false
        for c in cs do
          let (f, ch) ← applyClause facts c
          facts := f
          changed := changed || ch
    return facts
  let (facts, _) ← run.run 0
  return facts

end Wichtel.Rules
