import Wichtel.Rules.Syntax
import Std.Data.HashMap
import Std.Data.HashSet

/-!
# The rule language: validation

What is checked before a rule set is used, each with the line it is about:

- every predicate is one the service provides, one with a meaning (`forbid`, …), or one the
  rules define themselves, used with the right number of arguments; a near miss is pointed out
  (`housold` → `household`);
- every rule is *safe*: each variable of its head, of a negated condition and of a comparison
  is bound by a positive condition, so that a rule never ranges over "anything";
- facts are ground;
- negation is stratified: no predicate depends on its own negation;
- the weight of `prefer`/`avoid` is a number.

Warnings, which do not stop the rules from being used: a variable that occurs only once (often a
typo, as in `household(R, h)` for `household(R, H)`), a predicate defined but never used.
-/

namespace Wichtel.Rules

/-- A predicate the service fills from the round: its arguments, for messages. -/
structure Builtin where
  name : String
  args : List String
  doc : String

/-- The facts every round provides. -/
def builtins : List Builtin := [
  ⟨"participant", ["P"], "P takes part in the round"⟩,
  ⟨"name", ["P", "Name"], "P's display name"⟩,
  ⟨"household", ["P", "H"], "P lives in household H"⟩,
  ⟨"group", ["P", "G"], "P belongs to group or team G (one fact per group)"⟩,
  ⟨"partner", ["P", "Q"], "P and Q are partners (both ways)"⟩,
  ⟨"tag", ["P", "T"], "P carries the tag T"⟩,
  ⟨"gave", ["G", "R", "Ago"], "G gave to R in the round Ago rounds back in the same series \
    (1 is the last one); only rounds whose draw the organiser could read are listed"⟩]

/-- The predicates with a meaning: what the rules are for. -/
def outputs : List Builtin := [
  ⟨"forbid", ["G", "R"], "G must not give to R"⟩,
  ⟨"require", ["G", "R"], "G must give to R"⟩,
  ⟨"prefer", ["G", "R"], "a draw with G giving to R is preferred, with weight 1"⟩,
  ⟨"prefer", ["G", "R", "W"], "a draw with G giving to R is preferred, with weight W"⟩,
  ⟨"avoid", ["G", "R"], "a draw with G giving to R is avoided, with weight 1"⟩,
  ⟨"avoid", ["G", "R", "W"], "a draw with G giving to R is avoided, with weight W"⟩,
  ⟨"single_cycle", [], "the draw is one big circle through everyone"⟩,
  ⟨"no_mutual", [], "nobody gives to the one who gives to them"⟩,
  ⟨"reveal", [], "the organiser may read the draw"⟩]

def Builtin.sig (b : Builtin) : String := s!"{b.name}/{b.args.length}"

def Builtin.render (b : Builtin) : String :=
  if b.args.isEmpty then b.name else s!"{b.name}({", ".intercalate b.args})"

def builtinSigs : List String := (builtins ++ outputs).map Builtin.sig

/-- The edit distance, a swap of two neighbouring letters counting as one edit (optimal string
alignment), for "did you mean". -/
def editDistance (a b : String) : Nat := Id.run do
  let a := a.toList.toArray
  let b := b.toList.toArray
  let mut d : Array (Array Nat) := (Array.range (a.size + 1)).map fun i =>
    (Array.range (b.size + 1)).map fun j => if i == 0 then j else if j == 0 then i else 0
  for i in [1:a.size + 1] do
    for j in [1:b.size + 1] do
      let cost := if a[i-1]! == b[j-1]! then 0 else 1
      let mut v := min (min (d[i-1]![j]! + 1) (d[i]![j-1]! + 1)) (d[i-1]![j-1]! + cost)
      if i > 1 && j > 1 && a[i-1]! == b[j-2]! && a[i-2]! == b[j-1]! then
        v := min v (d[i-2]![j-2]! + 1)
      d := d.modify i (·.set! j v)
  return d[a.size]![b.size]!

/-- The closest of `names` to `s`, if it is close enough to be a likely typo. -/
def closest? (s : String) (names : List String) : Option String :=
  let scored := names.filter (· != s) |>.map fun n => (editDistance s n, n)
  match scored.foldl (fun best x => match best with
      | none => some x
      | some b => if x.1 < b.1 then some x else best) none with
  | some (d, n) => if d ≤ max 1 (s.length / 3) then some n else none
  | none => none

private def termVars (t : Term) : List String :=
  match t with
  | .var v => [v]
  | .val _ => []

def Atom.vars (a : Atom) : List String := a.args.toList.flatMap termVars

/-- The variables a body binds: those of its positive conditions, and those `X = t` sets to a
bound `t`. -/
def boundVars (body : Array Literal) : List String := Id.run do
  let mut bound : List String := body.toList.flatMap fun
    | .pos a => a.vars
    | _ => []
  let mut changed := true
  while changed do
    changed := false
    for l in body do
      if let .cmp .eq l r _ := l then
        let isBound (t : Term) := match t with
          | .var v => bound.contains v
          | .val _ => true
        match l, r with
        | .var v, t | t, .var v =>
          if !bound.contains v && isBound t then
            bound := v :: bound
            changed := true
        | _, _ => pure ()
  return bound

/-- The variables a clause mentions, with how often. -/
private def varCounts (c : Clause) : List (String × Nat) :=
  let all := c.head.vars ++ c.body.toList.flatMap fun
    | .pos a | .neg a => a.vars
    | .cmp _ l r _ => termVars l ++ termVars r
  all.eraseDups.map fun v => (v, all.count v)

/-- Where each predicate (`name/arity`) is defined by a clause of the program. -/
def definedSigs (p : Program) : List String := (p.clauses.toList.map (·.head.sig)).eraseDups

private def arityHint (name : String) (known : List String) : Option String :=
  let forms := (builtins ++ outputs).filter (·.name == name) |>.map Builtin.render
  if !forms.isEmpty then
    some s!"`{name}` is written {" or ".intercalate (forms.map (s!"`{·}`"))}"
  else
    let arities := known.filter (·.startsWith (name ++ "/"))
    if arities.isEmpty then none
    else some s!"`{name}` is defined with {", ".intercalate (arities.map (s!"`{·}`"))}"

/-- The strata of the program's predicates: a predicate's stratum is above that of every
predicate it depends on negatively, and not below that of one it depends on positively. `none`
when negation goes through a cycle, with the clause that closes it. -/
def stratify (p : Program) : Except Clause (Std.HashMap String Nat) := Id.run do
  let sigs := definedSigs p
  let mut st : Std.HashMap String Nat := {}
  for s in sigs do st := st.insert s 0
  let bound := sigs.length + 1
  let mut changed := true
  while changed do
    changed := false
    for c in p.clauses do
      let h := c.head.sig
      for l in c.body do
        let (sig, strict) := match l with
          | .pos a => (a.sig, false)
          | .neg a => (a.sig, true)
          | .cmp .. => ("", false)
        if let some s := st.get? sig then
          let need := if strict then s + 1 else s
          if (st.getD h 0) < need then
            if need > bound then return .error c
            st := st.insert h need
            changed := true
  return .ok st

/-- Check a parsed program. Errors and warnings both, errors first. -/
def check (p : Program) : Array Diagnostic := Id.run do
  let mut errs : Array Diagnostic := #[]
  let mut warns : Array Diagnostic := #[]
  let defined := definedSigs p
  let known := (builtinSigs ++ defined).eraseDups
  let outputSigs := outputs.map Builtin.sig
  let outputNames := outputs.map (·.name)
  let builtinNames := (builtins ++ outputs).map (·.name)
  -- Arity: a name the service knows, with a number of arguments it does not.
  let checkAtom (a : Atom) (asHead : Bool) : Option Diagnostic :=
    if builtinNames.contains a.pred && !builtinSigs.contains a.sig then
      some { pos := a.pos, message := s!"`{a.render}` has {a.args.size} argument(s), but " ++
        ((arityHint a.pred known).getD "") }
    else if !asHead && !known.contains a.sig then
      let others := known.filter (·.startsWith (a.pred ++ "/"))
      if !others.isEmpty then
        some { pos := a.pos, message := s!"`{a.render}` has {a.args.size} argument(s), but " ++
          ((arityHint a.pred known).getD "") }
      else
        let names := known.map fun s => ((s.splitOn "/").head?.getD s)
        let hint := match closest? a.pred names with
          | some n => s!"; did you mean `{n}`?"
          | none => s!". The service provides {", ".intercalate
              (builtins.map fun (b : Builtin) => s!"`{b.render}`")}; any other predicate is defined by \
              a rule of its own"
        some { pos := a.pos, message := s!"unknown predicate `{a.sig}`: no rule defines it{hint}" }
    else none
  -- A user predicate with two arities is almost always a typo.
  for c in p.clauses do
    let name := c.head.pred
    if !builtinNames.contains name then
      let arities := (defined.filter (·.startsWith (name ++ "/")))
      if arities.length > 1 && arities.head? != some c.head.sig then
        errs := errs.push { pos := c.head.pos, message := s!"`{name}` is defined with \
          {" and ".intercalate (arities.map (s!"`{·}`"))}; a predicate has one number of \
          arguments" }
  for c in p.clauses do
    if let some d := checkAtom c.head true then errs := errs.push d
    for l in c.body do
      match l with
      | .pos a | .neg a => if let some d := checkAtom a false then errs := errs.push d
      | .cmp .. => pure ()
    -- Facts are ground.
    if c.body.isEmpty then
      if let some v := c.head.vars.head? then
        let shown := varShown v
        errs := errs.push { pos := c.head.pos, message := s!"the fact `{c.render}` contains the \
          variable `{shown}`, which would stand for anything. Say what it ranges over in a \
          body, e.g. `{c.head.render} :- participant({shown}).`" }
    else
      -- Safety.
      let bound := boundVars c.body
      for v in c.head.vars do
        if !bound.contains v then
          let shown := varShown v
          errs := errs.push { pos := c.head.pos, message := s!"`{shown}` in the head \
            `{c.head.render}` is not bound by a positive condition of the body, so it would \
            stand for anything; add a condition such as `participant({shown})`" }
      for l in c.body do
        match l with
        | .neg a =>
          for v in a.vars do
            if !bound.contains v && !isAnonName v then
              errs := errs.push { pos := a.pos, message := s!"`{v}` in `not {a.render}` is not \
                bound by a positive condition; a negated condition can only test values found \
                elsewhere (write `_` for \"any\")" }
        | .cmp _ l r pos =>
          for v in termVars l ++ termVars r do
            if !bound.contains v then
              let shown := varShown v
              errs := errs.push { pos, message := s!"`{shown}` in the comparison \
                `{Literal.render (.cmp .eq l r pos) |>.replace " = " " … "}` is not bound by a \
                positive condition" }
        | .pos _ => pure ()
      -- A variable that occurs once.
      for (v, n) in varCounts c do
        -- `_X` is a named variable, but by custom one that is meant to occur once.
        if n == 1 && !isAnonName v && !v.startsWith "_" then
          warns := warns.push { pos := c.head.pos, warning := true, message := s!"the variable \
            `{v}` occurs only once in {c.label}; if it means \"anything\", write `_`, and if \
            it should be the same as another, check the spelling" }
    -- Weights.
    if (c.head.pred == "prefer" || c.head.pred == "avoid") && c.head.args.size == 3 then
      match c.head.args[2]! with
      | .val (.str s) =>
        errs := errs.push { pos := c.head.pos, message := s!"the weight of `{c.head.render}` \
          is `{s}`, not a number" }
      | _ => pure ()
  -- Stratification.
  if errs.isEmpty then
    if let .error c := stratify p then
      errs := errs.push { pos := c.head.pos, message := s!"`{c.head.sig}` depends on its own \
        negation (through {c.label}): a rule cannot say \"this holds unless it holds\"" }
  -- Defined but unused.
  let used := p.clauses.toList.flatMap fun c => c.body.toList.filterMap fun
    | .pos a | .neg a => some a.sig
    | _ => none
  for c in p.clauses do
    let s := c.head.sig
    if !outputSigs.contains s && !builtinSigs.contains s && !used.contains s &&
        !outputNames.contains c.head.pred then
      if !(warns.any (·.message.startsWith s!"`{s}` is defined")) then
        warns := warns.push { pos := c.head.pos, warning := true, message := s!"`{s}` is \
          defined but no rule uses it, so it has no effect" }
  return errs ++ warns

end Wichtel.Rules
