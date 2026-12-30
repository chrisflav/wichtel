import Wichtel.Rules.Parser
import Wichtel.Rules.Eval
import Wichtel.Solver

/-!
# From rules to a problem

The facts of a round — its participants and the past draws of its series — and the rule text
together give the solver's `Problem`: what each clause forbids or requires, the weight of each
pair, and the shape of the draw.
-/

namespace Wichtel.Rules

/-- A participant, as the rules see them. -/
structure Person where
  /-- How the rules name them: `anna`, `ben_k`. -/
  key : String
  name : String
  household : Option String := none
  groups : Array String := #[]
  /-- The key of their partner. -/
  partner : Option String := none
  tags : Array String := #[]
  deriving Inhabited, Repr

/-- A pair of a past round of the same series. -/
structure Past where
  giver : String
  receiver : String
  /-- How many rounds back: 1 is the last one. -/
  ago : Nat
  deriving Inhabited, Repr, BEq

/-- The facts a round provides. -/
def baseFacts (people : Array Person) (history : Array Past) : Facts := Id.run do
  let keys := people.map (·.key)
  let mut l : Array (String × Tuple) := #[]
  for p in people do
    let k := Val.str p.key
    l := l.push ("participant/1", #[k])
    l := l.push ("name/2", #[k, .str p.name])
    if let some h := p.household then l := l.push ("household/2", #[k, .str h])
    for g in p.groups do l := l.push ("group/2", #[k, .str g])
    for t in p.tags do l := l.push ("tag/2", #[k, .str t])
    if let some q := p.partner then
      if keys.contains q && q != p.key then
        l := l.push ("partner/2", #[k, .str q])
        l := l.push ("partner/2", #[.str q, k])
  for h in history do
    if keys.contains h.giver && keys.contains h.receiver then
      l := l.push ("gave/3", #[.str h.giver, .str h.receiver, .int h.ago])
  return Facts.ofList l.toList

structure Compiled where
  program : Program
  problem : Solver.Problem
  /-- `reveal`: the organiser may read the draw. -/
  reveal : Bool
  warnings : Array Diagnostic
  deriving Inhabited

/-- How clause `n` is named in messages. -/
def Compiled.label (c : Compiled) (n : Nat) : String :=
  match c.program.clauses[n - 1]? with
  | some cl => cl.label
  | none => s!"rule {n}"

/-- Parse and check a rule text alone, without a round: what the editor shows as you type. -/
def validate (src : String) : Except (Array Diagnostic) (Program × Array Diagnostic) := do
  let p ← (parse src).mapError (#[·])
  let ds := check p
  if ds.any (!·.warning) then throw (ds.filter (!·.warning))
  return (p, ds)

/-- The rules applied to a round. -/
def compile (src : String) (people : Array Person) (history : Array Past := #[]) :
    Except (Array Diagnostic) Compiled := do
  let (prog, warnings) ← validate src
  let facts ← (evaluate prog (baseFacts people history)).mapError
    fun e => #[{ pos := ⟨1, 1⟩, message := e }]
  let n := people.size
  let index : Std.HashMap String Nat :=
    (people.toList.zipIdx).foldl (fun m (p, i) => m.insert p.key i) {}
  let keys := people.toList.map (·.key)
  let clausePos (k : Nat) : Pos := (prog.clauses[k - 1]?.map (·.head.pos)).getD ⟨1, 1⟩
  let mut errs : Array Diagnostic := #[]
  -- The participants a fact with a meaning names.
  let mut resolved : Array (String × Nat × Nat × Tuple × Array Nat) := #[]
  for sig in ["forbid/2", "require/2", "prefer/2", "prefer/3", "avoid/2", "avoid/3"] do
    for t in facts.get sig do
      let origin := facts.originOf sig t
      let who (v : Val) : Option Nat := match v with
        | .str s => index.get? s
        | .int _ => none
      match who t[0]!, who t[1]! with
      | some g, some r => resolved := resolved.push (sig, g, r, t, origin)
      | g, _ =>
        let bad := if g.isNone then t[0]! else t[1]!
        let hint := match bad with
          | .str s => (closest? s keys).map (s!"; did you mean `{·}`?") |>.getD ""
          | .int _ => ""
        for k in origin do
          if !(errs.any (·.pos == clausePos k)) then
            errs := errs.push { pos := clausePos k, message := s!"`{bad}` in \
              `{sig.splitOn "/" |>.head!}({", ".intercalate (t.toList.map Val.render)})` is not a \
              participant of this round{hint}" }
  let mut problem : Solver.Problem := Solver.Problem.free (people.map (·.name))
  problem := { problem with weight := Array.replicate n (Array.replicate n 0) }
  for (sig, g, r, t, origin) in resolved do
    match sig with
    | "forbid/2" => for k in origin do problem := problem.forbid g r k
    | "require/2" =>
      problem := { problem with required := problem.required.push (g, r, origin[0]!) }
    | _ =>
      let base : Option Int := if t.size == 2 then some 1 else match t[2]! with
        | .int w => some w
        | .str _ => none
      match base with
      | none =>
        for k in origin do
          errs := errs.push { pos := clausePos k, message := s!"the weight in \
            `{sig.splitOn "/" |>.head!}({", ".intercalate (t.toList.map Val.render)})` is not \
            a number" }
      | some w =>
        let w := if sig.startsWith "avoid" then -w else w
        problem := { problem with weight := problem.weight.modify g (·.modify r
          (· + w * origin.size)) }
  if !errs.isEmpty then throw errs
  problem := { problem with
    singleCycle := !(facts.get "single_cycle/0").isEmpty
    noMutual := !(facts.get "no_mutual/0").isEmpty }
  return { program := prog, problem, reveal := !(facts.get "reveal/0").isEmpty, warnings }

end Wichtel.Rules
