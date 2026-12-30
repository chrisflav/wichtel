import Std.Time
import Lean.Data.Json

/-!
# Small helpers
-/

open Lean

namespace Wichtel

def nowSeconds : IO Int := do
  return (← Std.Time.Timestamp.now).toSecondsSinceUnixEpoch.val

def log (component msg : String) : IO Unit :=
  IO.eprintln s!"[wichtel:{component}] {msg}"

/-- An optional field: absent and `null` are both `none`. -/
def optField {α : Type} [FromJson α] (j : Json) (k : String) : Except String (Option α) :=
  match j.getObjVal? k with
  | .ok .null | .error _ => pure none
  | .ok v => (fromJson? v : Except String α).map some |>.mapError (s!"'{k}': " ++ ·)

/-- Whether a line of text a person typed is fit to store and show: no control characters, no
    direction overrides or zero-width characters that make it read as something else. -/
def plainLine (s : String) : Bool :=
  s.all fun c => c.toNat ≥ 0x20 && c.toNat != 0x7f && !(0x200b ≤ c.toNat && c.toNat ≤ 0x200f) &&
    !(0x202a ≤ c.toNat && c.toNat ≤ 0x202e) && !(0x2066 ≤ c.toNat && c.toNat ≤ 0x2069)

/-- Text over several lines: as `plainLine`, but line breaks and tabs are fine. -/
def plainText (s : String) : Bool :=
  (s.splitOn "\n").all fun l => plainLine (l.replace "\t" " " |>.replace "\r" "")

/-- Base64 (RFC 4648, with padding), for a MIME header. -/
def base64 (b : ByteArray) : String := Id.run do
  let tbl := "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/".toList.toArray
  let mut out := ""
  let mut i := 0
  while i < b.size do
    let b0 := b[i]!.toNat
    let b1 := if i + 1 < b.size then b[i+1]!.toNat else 0
    let b2 := if i + 2 < b.size then b[i+2]!.toNat else 0
    let n := (b0 <<< 16) ||| (b1 <<< 8) ||| b2
    out := out.push tbl[(n >>> 18) &&& 63]! |>.push tbl[(n >>> 12) &&& 63]!
    out := out.push (if i + 1 < b.size then tbl[(n >>> 6) &&& 63]! else '=')
    out := out.push (if i + 2 < b.size then tbl[n &&& 63]! else '=')
    i := i + 3
  return out

end Wichtel
