import Wichtel.Rules.Syntax

/-!
# The rule language: parser

A lexer and a recursive-descent parser. Every error names the line and column and what was
expected there; parsing stops at the first error, since what follows a broken clause is rarely
read as intended.
-/

namespace Wichtel.Rules

inductive Tok where
  | lower (s : String)
  | upper (s : String)
  | str (s : String)
  | int (i : Int)
  | lparen | rparen | comma | dot | neck | bang
  | op (o : CmpOp)
  | eof
  deriving BEq, Repr, Inhabited

def Tok.describe : Tok → String
  | .lower s => s!"`{s}`"
  | .upper s => s!"the variable `{s}`"
  | .str s => s!"the string {quote s}"
  | .int i => s!"the number {i}"
  | .lparen => "`(`" | .rparen => "`)`" | .comma => "`,`" | .dot => "`.`"
  | .neck => "`:-`" | .bang => "`!`"
  | .op o => s!"`{o.render}`"
  | .eof => "the end of the rules"

structure Token where
  tok : Tok
  pos : Pos
  deriving Inhabited

abbrev ParseResult (α : Type) := Except Diagnostic α

private def err {α : Type} (pos : Pos) (msg : String) : ParseResult α :=
  .error { pos, message := msg }

private def isIdentChar (c : Char) : Bool := c.isAlphanum || c == '_'

/-- Split the text into tokens. `%` and `#` start a comment to the end of the line. -/
def tokenize (src : String) : ParseResult (Array Token) := do
  let cs := src.toList.toArray
  let mut i := 0
  let mut line := 1
  let mut col := 1
  let mut out : Array Token := #[]
  while i < cs.size do
    let c := cs[i]!
    let pos : Pos := { line, col }
    if c == '\n' then
      i := i + 1; line := line + 1; col := 1
    else if c.isWhitespace then
      i := i + 1; col := col + 1
    else if c == '%' || c == '#' then
      while i < cs.size && cs[i]! != '\n' do
        i := i + 1
    else if c.isAlpha || c == '_' then
      let start := i
      while i < cs.size && isIdentChar cs[i]! do
        i := i + 1
      let word := String.ofList (cs.extract start i).toList
      col := col + (i - start)
      out := out.push { pos, tok := if c.isUpper || c == '_' then .upper word else .lower word }
    else if c.isDigit || (c == '-' && i + 1 < cs.size && cs[i+1]!.isDigit) then
      let start := i
      i := i + 1
      while i < cs.size && cs[i]!.isDigit do
        i := i + 1
      let text := String.ofList (cs.extract start i).toList
      col := col + (i - start)
      if i < cs.size && isIdentChar cs[i]! then
        err { line, col } s!"a number is followed by `{cs[i]!}`: an atom starts with a \
          lowercase letter, and anything else is written in double quotes, e.g. \"{text}{cs[i]!}\""
      let some n := text.toInt? | err pos s!"`{text}` is not a number"
      out := out.push { pos, tok := .int n }
    else if c == '"' then
      i := i + 1; col := col + 1
      let mut s := ""
      let mut closed := false
      while i < cs.size && !closed do
        let d := cs[i]!
        if d == '"' then
          closed := true; i := i + 1; col := col + 1
        else if d == '\n' then
          err pos "a string does not end on its line: a closing `\"` is missing"
        else if d == '\\' then
          if i + 1 ≥ cs.size then err pos "a string ends in `\\`"
          let e := cs[i+1]!
          match e with
          | '"' => s := s.push '"'
          | '\\' => s := s.push '\\'
          | 'n' => s := s.push '\n'
          | _ => err { line, col } s!"`\\{e}` is not an escape: write `\\\"`, `\\\\` or `\\n`"
          i := i + 2; col := col + 2
        else
          s := s.push d; i := i + 1; col := col + 1
      if !closed then err pos "a string does not end: a closing `\"` is missing"
      out := out.push { pos, tok := .str s }
    else
      let next := if i + 1 < cs.size then some cs[i+1]! else none
      let (tok, len) ← match c, next with
        | '(', _ => pure (Tok.lparen, 1)
        | ')', _ => pure (.rparen, 1)
        | ',', _ => pure (.comma, 1)
        | '.', _ => pure (.dot, 1)
        | ':', some '-' => pure (.neck, 2)
        | '!', some '=' => pure (.op .ne, 2)
        | '!', _ => pure (.bang, 1)
        | '<', some '=' => pure (.op .le, 2)
        | '<', _ => pure (.op .lt, 1)
        | '>', some '=' => pure (.op .ge, 2)
        | '>', _ => pure (.op .gt, 1)
        | '=', some '=' => pure (.op .eq, 2)
        | '=', _ => pure (.op .eq, 1)
        | ':', _ => err pos "`:` on its own: a rule's head and body are separated by `:-`"
        | ';', _ => err pos "`;` is not part of the language: write the alternatives as \
            separate rules with the same head"
        | _, _ => err pos s!"unexpected character `{c}`"
      out := out.push { pos, tok }
      i := i + len; col := col + len
  out := out.push { pos := { line, col }, tok := .eof }
  return out

structure PState where
  toks : Array Token
  i : Nat := 0
  /-- Counts anonymous variables, to give each its own name. -/
  anon : Nat := 0

abbrev P := StateT PState (Except Diagnostic)

private def peek : P Token := do
  let s ← get
  return s.toks[s.i]?.getD (s.toks.back?.getD default)

private def peek2 : P Tok := do
  let s ← get
  return (s.toks[s.i + 1]?.map (·.tok)).getD .eof

private def advance : P Unit := modify fun s => { s with i := s.i + 1 }

private def fail {α : Type} (pos : Pos) (msg : String) : P α := throw { pos, message := msg }

private def expect (t : Tok) (what : String) : P Unit := do
  let tk ← peek
  if tk.tok == t then advance else fail tk.pos s!"expected {what}, found {tk.tok.describe}"

private def term : P Term := do
  let tk ← peek
  match tk.tok with
  | .upper "_" =>
    advance
    let s ← get
    set { s with anon := s.anon + 1 }
    return .var (anonName (s.anon + 1))
  | .upper v => advance; return .var v
  | .lower a => advance; return .val (.str a)
  | .str s => advance; return .val (.str s)
  | .int n => advance; return .val (.int n)
  | t => fail tk.pos s!"expected an argument (a variable, an atom, a string or a number), \
      found {t.describe}"

private partial def args : P (Array Term) := do
  let mut out := #[← term]
  repeat
    let tk ← peek
    match tk.tok with
    | .comma => advance; out := out.push (← term)
    | .rparen => advance; break
    | t => fail tk.pos s!"expected `,` or `)` after an argument, found {t.describe}"
  return out

private def atom : P Atom := do
  let tk ← peek
  match tk.tok with
  | .lower name =>
    advance
    if (← peek).tok == .lparen then
      advance
      if (← peek).tok == .rparen then
        fail (← peek).pos s!"`{name}()` has no arguments: a predicate without arguments \
          is written without parentheses, `{name}`"
      return { pred := name, args := ← args, pos := tk.pos }
    return { pred := name, args := #[], pos := tk.pos }
  | .upper v => fail tk.pos s!"`{v}` starts with an uppercase letter, so it is a variable; \
      a predicate's name starts with a lowercase letter"
  | t => fail tk.pos s!"expected a predicate, found {t.describe}"

private def cmpOp : P CmpOp := do
  let tk ← peek
  match tk.tok with
  | .op o => advance; return o
  | t => fail tk.pos s!"expected a comparison (`=`, `!=`, `<`, `<=`, `>`, `>=`), \
      found {t.describe}"

private def literal : P Literal := do
  let tk ← peek
  match tk.tok, ← peek2 with
  | .lower "not", .lower _ => advance; return .neg (← atom)
  | .bang, _ => advance; return .neg (← atom)
  | .lower _, .op _ => let l ← term; let o ← cmpOp; return .cmp o l (← term) tk.pos
  | .lower _, _ => return .pos (← atom)
  | _, _ => let l ← term; let o ← cmpOp; return .cmp o l (← term) tk.pos

private partial def body : P (Array Literal) := do
  let mut out := #[← literal]
  repeat
    let tk ← peek
    match tk.tok with
    | .comma => advance; out := out.push (← literal)
    | .dot => advance; break
    | .eof => fail tk.pos "the last rule does not end: a rule ends with `.`"
    | t => fail tk.pos s!"expected `,` or `.` after a condition, found {t.describe}"
  return out

private def clause (index : Nat) : P Clause := do
  let head ← atom
  let tk ← peek
  match tk.tok with
  | .dot => advance; return { head, body := #[], index }
  | .neck => advance; return { head, body := ← body, index }
  | .eof => fail tk.pos "the last rule does not end: a rule ends with `.`"
  | .op .eq => fail tk.pos "a rule's head and body are separated by `:-`, not `=`"
  | t => fail tk.pos s!"expected `.` or `:-` after {head.render}, found {t.describe}"

private partial def clauses : P (Array Clause) := do
  let mut out := #[]
  while (← peek).tok != .eof do
    out := out.push (← clause (out.size + 1))
  return out

/-- Parse a rule text into its clauses. -/
def parse (src : String) : Except Diagnostic Program := do
  let toks ← tokenize src
  let (cs, _) ← clauses.run { toks }
  return { clauses := cs }

end Wichtel.Rules
