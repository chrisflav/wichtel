/-!
# Randomness

SplitMix64: small, fast, and good enough to drive a search and a Markov chain. A draw is seeded
from the operating system (`Rng.fromSystem`); the tests seed it with fixed numbers, so that their
statistics are the same on every run.
-/

namespace Wichtel

structure Rng where
  s : UInt64
  deriving Inhabited, Repr

abbrev RandM := StateM Rng

def Rng.ofSeed (seed : Nat) : Rng := { s := UInt64.ofNat seed }

def Rng.fromSystem : IO Rng := do
  let b ← IO.getRandomBytes 8
  return { s := b.foldl (fun acc x => (acc <<< 8) ||| x.toUInt64) 0 }

def Rng.next (r : Rng) : UInt64 × Rng :=
  let s := r.s + 0x9E3779B97F4A7C15
  let z := (s ^^^ (s >>> 30)) * 0xBF58476D1CE4E5B9
  let z := (z ^^^ (z >>> 27)) * 0x94D049BB133111EB
  (z ^^^ (z >>> 31), { s })

def nextU64 : RandM UInt64 := modifyGet Rng.next

/-- Uniform in `[0, n)`, without the bias of a plain `%`; `0` for `n = 0`. -/
partial def below (n : Nat) : RandM Nat := do
  if n ≤ 1 then return 0
  let m : Nat := 2 ^ 64
  let limit := m - m % n
  let x := (← nextU64).toNat
  if x < limit then return x % n else below n

/-- Uniform in `[0, 1)`. -/
def unit : RandM Float := do
  return ((← nextU64) >>> 11).toNat.toFloat / (2.0 ^ 53)

/-- A uniformly random permutation of the array (Fisher–Yates). -/
def shuffle {α : Type} [Inhabited α] (a : Array α) : RandM (Array α) := do
  let mut a := a
  let mut i := a.size
  while i > 1 do
    let j ← below i
    i := i - 1
    a := a.swapIfInBounds i j
  return a

end Wichtel
