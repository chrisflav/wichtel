/-!
# The rule language: syntax

A rule set is a small datalog program. Values are strings (written as bare lowercase words, the
*atoms*, or in double quotes) and integers; variables start with an uppercase letter or `_`.

```
% Nobody gives within their household.
forbid(G, R) :- household(G, H), household(R, H).
% Not the same receiver as in the last two rounds.
forbid(G, R) :- gave(G, R, Ago), Ago <= 2.
prefer(G, R, 2) :- group(G, X), group(R, Y), X != Y.
single_cycle.
```

Every statement is a *clause*: a fact (`require(anna, ben).`) or a rule with a body. Clauses are
numbered from 1 in the order they are written, and every explanation names them by that number
and their line.
-/

namespace Wichtel.Rules

/-- A value: a string or an integer. An atom `alice` is the string `"alice"`. -/
inductive Val where
  | str (s : String)
  | int (i : Int)
  deriving BEq, Hashable, Repr, Inhabited

def Val.lt : Val → Val → Bool
  | .int a, .int b => a < b
  | .str a, .str b => a < b
  | .int _, .str _ => true
  | .str _, .int _ => false

/-- Whether `s` can be written without quotes: a lowercase letter, then letters, digits and `_`. -/
def isAtomName (s : String) : Bool :=
  match s.toList with
  | c :: cs => c.isLower && cs.all (fun c => c.isAlphanum || c == '_') && s != "not"
  | [] => false

/-- A string in double quotes, with `\"`, `\\` and `\n` escaped. -/
def quote (s : String) : String :=
  "\"" ++ String.join (s.toList.map fun c => match c with
    | '"' => "\\\"" | '\\' => "\\\\" | '\n' => "\\n" | c => c.toString) ++ "\""

def Val.render : Val → String
  | .str s => if isAtomName s then s else quote s
  | .int i => toString i

instance : ToString Val := ⟨Val.render⟩

/-- A position in the rule text: line and column, both from 1. -/
structure Pos where
  line : Nat
  col : Nat
  deriving BEq, Repr, Inhabited

instance : ToString Pos := ⟨fun p => s!"line {p.line}, column {p.col}"⟩

inductive Term where
  /-- A variable. Each anonymous `_` is given a name of its own, `?1`, `?2`, …: a name no
      variable written in a rule can have, so `_X` stays an ordinary variable. -/
  | var (name : String)
  | val (v : Val)
  deriving BEq, Repr, Inhabited

/-- Whether a variable's name is one given to an anonymous `_`. -/
def isAnonName (n : String) : Bool := n.startsWith "?"

/-- The name given to the `n`-th anonymous `_` of a rule text. -/
def anonName (n : Nat) : String := s!"?{n}"

def Term.isAnonymous : Term → Bool
  | .var n => isAnonName n
  | .val _ => false

/-- A variable as it was written: `_` for an anonymous one. -/
def varShown (n : String) : String := if isAnonName n then "_" else n

def Term.render : Term → String
  | .var n => varShown n
  | .val v => v.render

inductive CmpOp where
  | eq | ne | lt | le | gt | ge
  deriving BEq, Repr, Inhabited

def CmpOp.render : CmpOp → String
  | .eq => "=" | .ne => "!=" | .lt => "<" | .le => "<=" | .gt => ">" | .ge => ">="

structure Atom where
  pred : String
  args : Array Term
  pos : Pos
  deriving Repr, Inhabited

/-- `pred/arity`, the name a predicate goes by in messages and in the fact store. -/
def Atom.sig (a : Atom) : String := s!"{a.pred}/{a.args.size}"

def Atom.render (a : Atom) : String :=
  if a.args.isEmpty then a.pred
  else s!"{a.pred}({", ".intercalate (a.args.toList.map Term.render)})"

inductive Literal where
  | pos (a : Atom)
  | neg (a : Atom)
  | cmp (op : CmpOp) (l r : Term) (pos : Pos)
  deriving Repr, Inhabited

def Literal.render : Literal → String
  | .pos a => a.render
  | .neg a => "not " ++ a.render
  | .cmp op l r _ => s!"{l.render} {op.render} {r.render}"

def Literal.position : Literal → Pos
  | .pos a | .neg a => a.pos
  | .cmp _ _ _ p => p

structure Clause where
  head : Atom
  body : Array Literal
  /-- Its number, from 1, in the order the clauses are written. -/
  index : Nat
  deriving Repr, Inhabited

def Clause.render (c : Clause) : String :=
  if c.body.isEmpty then c.head.render ++ "."
  else c.head.render ++ " :- " ++ ", ".intercalate (c.body.toList.map Literal.render) ++ "."

def Clause.line (c : Clause) : Nat := c.head.pos.line

/-- How a clause is named in messages: `rule 2 (line 5)`. -/
def Clause.label (c : Clause) : String := s!"rule {c.index} (line {c.line})"

structure Program where
  clauses : Array Clause := #[]
  deriving Repr, Inhabited

/-- A message about the rule text, with where it is. -/
structure Diagnostic where
  pos : Pos
  message : String
  /-- A warning does not stop the rules from being used. -/
  warning : Bool := false
  deriving Repr, Inhabited, BEq

def Diagnostic.render (d : Diagnostic) : String :=
  s!"{if d.warning then "warning" else "error"} at {d.pos}: {d.message}"

instance : ToString Diagnostic := ⟨Diagnostic.render⟩

end Wichtel.Rules
