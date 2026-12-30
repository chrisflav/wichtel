import WichtelTests.Rules
import WichtelTests.Solver
import WichtelTests.Api

/-!
# Tests

`lake test` runs them all; the exit code is the number of failures, capped at one.
-/

open WichtelTests

def main : IO UInt32 := do
  let s ← Suite.new
  parsing s
  validation s
  evaluation s
  documentedExamples s
  knownAnswers s
  impossible s
  uniformity s
  properties s
  api s
  apiReissue s
  apiReveal s
  apiImpossible s
  apiHistory s
  apiSecretHistory s
  apiCreation s
  config s
  letters s
  let failures ← s.failures.get
  if failures.isEmpty then
    IO.println "all passed"
    return 0
  IO.println s!"{failures.size} failed"
  return 1
