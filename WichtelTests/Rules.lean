import Wichtel
import WichtelTests.Harness

/-!
# The rule language: parsing, validation, evaluation
-/

namespace WichtelTests

open Wichtel Wichtel.Rules

def family : Array Person := #[
  { key := "anna", name := "Anna", household := some "north", groups := #["kids"], partner := some "ben" },
  { key := "ben", name := "Ben", household := some "north", groups := #["adults"] },
  { key := "carl", name := "Carl", household := some "south", groups := #["adults"],
    tags := #["vegan"] },
  { key := "dora", name := "Dora", household := some "south", groups := #["kids"] },
  { key := "emil", name := "Emil", groups := #["adults"] }]

def parseError (src : String) : String :=
  match parse src with
  | .error d => d.render
  | .ok _ => "(parsed)"

def checkMessages (src : String) : Array String :=
  match parse src with
  | .error d => #[d.render]
  | .ok p => (check p).map Diagnostic.render

def compileErrors (src : String) (people : Array Person := family) : Array String :=
  match compile src people with
  | .error ds => ds.map Diagnostic.render
  | .ok _ => #[]

def forbids (src : String) (people : Array Person := family) (history : Array Past := #[]) :
    List (String × String) :=
  match compile src people history with
  | .error _ => [("error", "")]
  | .ok c => Id.run do
    let mut out := []
    for g in [0:people.size] do
      for r in [0:people.size] do
        if g != r && !(c.problem.forbiddenBy g r).isEmpty then out := out ++ [(people[g]!.key, people[r]!.key)]
    return out

def parsing (s : Suite) : IO Unit := do
  IO.println "parsing"
  match parse "forbid(G, R) :- household(G, H), household(R, H).\n% a comment\nsingle_cycle.\n# another\nrequire(anna, \"ben\")." with
  | .ok p =>
    s.eq "three clauses" p.clauses.size 3
    s.eq "round trip" (p.clauses.map Clause.render)
      #["forbid(G, R) :- household(G, H), household(R, H).", "single_cycle.", "require(anna, ben)."]
    s.eq "clause numbers and lines" (p.clauses.map fun c => (c.index, c.line)) #[(1, 1), (2, 3), (3, 5)]
  | .error d => s.check "parses" false d.render
  match parse "x(G) :- not tag(G, _), !group(G, _), G != \"a b\", 3 <= -2, G = anna." with
  | .ok p =>
    s.eq "negation and comparisons" (p.clauses.map Clause.render)
      #["x(G) :- not tag(G, _), not group(G, _), G != \"a b\", 3 <= -2, G = anna."]
  | .error d => s.check "negation parses" false d.render
  s.check "missing final dot"
    (contains (parseError "forbid(G, R) :- household(G, H)") "line 1, column 32: the last rule does not end")
  s.check "missing comma"
    (contains (parseError "forbid(G R).") "line 1, column 10: expected `,` or `)` after an argument, found the variable `R`")
  s.check "= instead of :-"
    (contains (parseError "forbid(G, R) = household(G, H).") "separated by `:-`, not `=`")
  s.check "unterminated string" (contains (parseError "require(anna, \"ben).") "closing `\"` is missing")
  s.check "a variable as predicate" (contains (parseError "Forbid(G, R).") "is a variable")
  s.check "semicolon" (contains (parseError "forbid(G, R) :- a(G); b(R).") "`;` is not part of the language")
  s.check "empty parentheses" (contains (parseError "x() :- participant(X).") "without parentheses")
  s.check "line numbers count" (contains (parseError "single_cycle.\n\nforbid(G R).") "line 3, column 10")
  s.check "number glued to letters" (contains (parseError "require(1st, ben).") "a number is followed by `s`")

def validation (s : Suite) : IO Unit := do
  IO.println "validation"
  s.check "clean rules have no messages"
    (checkMessages "forbid(G, R) :- household(G, H), household(R, H).\nno_mutual." == #[])
  s.check "unknown predicate, with a suggestion"
    ((checkMessages "forbid(G, R) :- housold(G, H), household(R, H).").any
      (contains · "unknown predicate `housold/2`: no rule defines it; did you mean `household`?"))
  s.check "wrong arity of a provided predicate"
    ((checkMessages "forbid(G, R) :- household(G), participant(R).").any
      (contains · "`household` is written `household(P, H)`"))
  s.check "wrong arity of forbid"
    ((checkMessages "forbid(G) :- participant(G).").any (contains · "`forbid` is written `forbid(G, R)`"))
  s.check "unsafe head variable"
    ((checkMessages "forbid(G, R) :- participant(G).").any
      (contains · "`R` in the head `forbid(G, R)` is not bound"))
  s.check "unsafe negation"
    ((checkMessages "forbid(G, R) :- participant(G), participant(R), not tag(X, vegan).").any
      (contains · "`X` in `not tag(X, vegan)` is not bound"))
  s.check "anonymous in negation is fine"
    ((checkMessages "lonely(G) :- participant(G), not group(G, _).\nforbid(G, R) :- lonely(G), participant(R).").all
      (contains · "warning"))
  s.check "`_X` in a negation is a named variable, so it has to be bound"
    ((checkMessages "lonely(G) :- participant(G), not group(G, _X).\nforbid(G, R) :- lonely(G), participant(R).").any
      (contains · "`_X` in `not group(G, _X)` is not bound"))
  s.check "`_X` in a head is a named variable, so it has to be bound"
    ((checkMessages "forbid(G, _R) :- participant(G).").any
      (contains · "`_R` in the head `forbid(G, _R)` is not bound"))
  s.check "a `_X` that occurs once is not warned about"
    (checkMessages "forbid(G, R) :- household(G, _H), household(R, north)." == #[])
  s.check "unsafe comparison"
    ((checkMessages "forbid(G, R) :- participant(G), participant(R), A < 3.").any
      (contains · "`A` in the comparison"))
  s.check "a fact with a variable"
    ((checkMessages "forbid(G, bob).").any (contains · "contains the variable `G`"))
  s.check "singleton variable warning"
    ((checkMessages "forbid(G, R) :- household(G, H), household(R, h).").any
      (contains · "warning at line 1, column 1: the variable `H` occurs only once"))
  s.check "unused predicate warning"
    ((checkMessages "kid(P) :- group(P, kids).").any (contains · "`kid/1` is defined but no rule uses it"))
  s.check "negation through recursion"
    ((checkMessages "a(P) :- participant(P), not b(P).\nb(P) :- participant(P), not a(P).\nforbid(G, R) :- a(G), b(R).").any
      (contains · "depends on its own negation"))
  s.check "a weight that is not a number"
    ((checkMessages "prefer(G, R, high) :- participant(G), participant(R).").any
      (contains · "is `high`, not a number"))
  s.check "two arities of one user predicate"
    ((checkMessages "k(P) :- participant(P).\nk(P, Q) :- partner(P, Q).\nforbid(G, R) :- k(G), k(G, R).").any
      (contains · "a predicate has one number of arguments"))
  s.check "an unknown participant, with a suggestion"
    ((compileErrors "forbid(anna, bne).").any (contains · "`bne` in `forbid(anna, bne)` is not a participant of this round; did you mean `ben`?"))
  s.check "errors carry the line"
    ((compileErrors "single_cycle.\nrequire(zoe, anna).").any (contains · "line 2, column 1"))

def evaluation (s : Suite) : IO Unit := do
  IO.println "evaluation"
  s.eq "households"
    (forbids "forbid(G, R) :- household(G, H), household(R, H).")
    [("anna", "ben"), ("ben", "anna"), ("carl", "dora"), ("dora", "carl")]
  s.eq "partners both ways"
    (forbids "forbid(G, R) :- partner(G, R).") [("anna", "ben"), ("ben", "anna")]
  s.eq "only within groups: forbid across"
    (forbids "forbid(G, R) :- group(G, X), group(R, Y), X != Y.").length 12
  s.eq "negation with _: givers without a household give to nobody in a group of kids"
    (forbids "nohome(P) :- participant(P), not household(P, _).\nforbid(G, R) :- nohome(G), group(R, kids).")
    [("emil", "anna"), ("emil", "dora")]
  s.eq "`_X` twice is the same value: only within a household"
    (forbids "forbid(G, R) :- household(G, _H), household(R, _H).")
    [("anna", "ben"), ("ben", "anna"), ("carl", "dora"), ("dora", "carl")]
  s.eq "two `_` are two values: anyone with a household to anyone with one"
    (forbids "forbid(G, R) :- household(G, _), household(R, _), participant(G), participant(R).").length 12
  s.eq "a `_` does not collide with a variable named like its generated name"
    (forbids "forbid(G, R) :- household(G, _1), household(R, _1), group(G, _), group(R, _).")
    [("anna", "ben"), ("ben", "anna"), ("carl", "dora"), ("dora", "carl")]
  s.eq "`_X` in a negation joins with the rest of the rule"
    (forbids "forbid(G, R) :- household(G, _H), participant(R), not household(R, _H).")
    [("anna", "carl"), ("anna", "dora"), ("anna", "emil"), ("ben", "carl"), ("ben", "dora"),
     ("ben", "emil"), ("carl", "anna"), ("carl", "ben"), ("carl", "emil"), ("dora", "anna"),
     ("dora", "ben"), ("dora", "emil")]
  s.eq "history: not the same receiver as in the last two rounds"
    (forbids "forbid(G, R) :- gave(G, R, Ago), Ago <= 2." family
      #[⟨"anna", "carl", 1⟩, ⟨"anna", "dora", 2⟩, ⟨"ben", "emil", 3⟩, ⟨"zoe", "anna", 1⟩])
    [("anna", "carl"), ("anna", "dora")]
  s.eq "history given as facts"
    (forbids "gave(ben, emil, 1).\nforbid(G, R) :- gave(G, R, 1).") [("ben", "emil")]
  s.eq "recursion: a chain of households"
    (forbids "near(A, B) :- partner(A, B).\nnear(A, C) :- near(A, B), near(B, C), A != C.\nforbid(G, R) :- near(G, R).")
    [("anna", "ben"), ("ben", "anna")]
  s.eq "binding with =" (forbids "forbid(G, R) :- tag(G, vegan), R = dora.") [("carl", "dora")]
  match compile "forbid(G, R) :- household(G, H), household(R, H).\nforbid(anna, ben).\nprefer(G, R, 3) :- group(G, X), group(R, Y), X != Y.\nprefer(G, R) :- tag(R, vegan), participant(G).\navoid(emil, anna, 2).\nsingle_cycle.\nno_mutual.\nreveal." family with
  | .error ds => s.check "a full rule set compiles" false (toString (ds.map Diagnostic.render))
  | .ok c =>
    s.eq "provenance: both rules forbid anna → ben" (c.problem.forbiddenBy 0 1) #[1, 2]
    s.eq "weight: one rule's weight" (c.problem.w 0 1) 3
    s.eq "weight: two rules add up" (c.problem.w 0 2) 4
    s.eq "avoid is negative" (c.problem.w 4 0) (-2 + 3)
    s.check "flags" (c.problem.singleCycle && c.problem.noMutual && c.reveal)
    s.eq "labels" (c.label 3) "rule 3 (line 3)"
  match compile "require(anna, carl)." family with
  | .ok c => s.eq "required pairs" c.problem.required #[(0, 2, 1)]
  | .error _ => s.check "require compiles" false
  s.check "a runaway join is refused"
    ((compileErrors "forbid(G, R) :- participant(G), participant(R), participant(A), participant(B), participant(C), participant(D), participant(E), participant(F), participant(H), participant(I), participant(J), A != B, C != D, E != F, H != I, J != A."
      ((Array.range 12).map fun i => { key := s!"p{i}", name := s!"P{i}" })).any (contains · "steps to evaluate"))

end WichtelTests

namespace WichtelTests

open Wichtel.Rules

/-- The ```prolog blocks of a Markdown file. -/
def prologBlocks (md : String) : Array String := Id.run do
  let mut out := #[]
  let mut cur : Option String := none
  for l in md.splitOn "\n" do
    match cur with
    | none => if l.trimAscii.toString == "```prolog" then cur := some ""
    | some c => if l.trimAscii.toString == "```" then out := out.push c; cur := none
                else cur := some (c ++ l ++ "\n")
  return out

/-- The rules the page offers as buttons: the `text: "…"` of `static/i18n.js`. -/
def pageExamples (js : String) : Array String :=
  ((js.splitOn "text: \"").drop 1).toArray.map fun s => ((s.splitOn "\" }").head!)

def documentedExamples (s : Suite) : IO Unit := do
  IO.println "documented examples"
  let md ← IO.FS.readFile "docs/rules.md"
  let blocks := prologBlocks md
  s.check s!"docs/rules.md has examples ({blocks.size})" (blocks.size ≥ 10)
  let people : Array Person := family ++ #[{ key := "oma", name := "Oma" }, { key := "chef", name := "Chef" }]
  for b in blocks do
    match compile b people with
    | .ok _ => s.check s!"documented: {(b.splitOn "\n").filter (fun l => !l.startsWith "%") |>.head!}" true
    | .error ds => s.check s!"documented: {b}" false (toString (ds.map Diagnostic.render))
  let js ← IO.FS.readFile "static/i18n.js"
  let ex := pageExamples js
  s.check s!"the page offers examples ({ex.size})" (ex.size ≥ 8)
  for e in ex do
    match compile e people with
    | .ok _ => s.check s!"page example: {e}" true
    | .error ds => s.check s!"page example: {e}" false (toString (ds.map Diagnostic.render))

end WichtelTests
