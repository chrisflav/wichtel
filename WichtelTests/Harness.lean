/-!
# A small test harness

Each check prints a line; the failures are collected and the run exits non-zero if there are any.
-/

namespace WichtelTests

structure Suite where
  failures : IO.Ref (Array String)

def Suite.new : IO Suite := return { failures := ← IO.mkRef #[] }

def Suite.check (s : Suite) (name : String) (cond : Bool) (detail : String := "") : IO Unit := do
  if cond then IO.println s!"  ok  {name}"
  else
    IO.println s!"  FAIL {name} {detail}"
    s.failures.modify (·.push name)

def Suite.eq {α : Type} [BEq α] [Repr α] (s : Suite) (name : String) (actual expected : α) :
    IO Unit :=
  s.check name (actual == expected) s!"\n    expected {repr expected}\n    actual   {repr actual}"

/-- `needle` occurs in `s`. -/
def contains (s needle : String) : Bool := (s.splitOn needle).length > 1

end WichtelTests
