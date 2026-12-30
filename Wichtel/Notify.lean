import Wichtel.Config

/-!
# Telling participants

A `Notifier` takes a letter to a participant and says how it went out: by email, by Zulip, by
printing it to the server's log, or not at all. The server needs nothing else of it, so another
channel is another `Notifier`, and the tests use one that only records.

`Notifier.ofConfig` sends by email where the participant has an address and mail is configured,
else by Zulip where they have an account and Zulip is configured, and else prints (with
`printLinks`) or gives up. A letter that did not go out by email or Zulip is reported to the
organiser, who then hands the link on.

Email and Zulip go through the `curl` binary, since Lean has no TLS client. Secrets reach curl
on its standard input as a config file, never as arguments, so they do not show up in `ps`.
-/

namespace Wichtel

structure Contact where
  name : String
  email : Option String := none
  zulip : Option String := none
  deriving Inhabited, Repr

structure Letter where
  subject : String
  body : String
  deriving Inhabited, Repr

inductive Delivery where
  | email
  | zulip
  | printed
  | none
  deriving Inhabited, Repr, BEq

/-- Whether the letter reached the participant without the organiser's help. -/
def Delivery.reached : Delivery → Bool
  | .email | .zulip => true
  | _ => false

def Delivery.name : Delivery → String
  | .email => "email" | .zulip => "zulip" | .printed => "printed" | .none => "none"

structure Notifier where
  /-- Whether the participant can be reached without the organiser (so no link is shown). -/
  reaches : Contact → Bool
  send : Contact → Letter → IO Delivery
  deriving Inhabited

/-- Prints, or does nothing: what is left without email and Zulip. -/
def Notifier.fallback (print : Bool) : Notifier where
  reaches _ := false
  send c l := do
    if print then
      let out ← IO.getStdout
      out.putStrLn s!"--- to {c.name}: {l.subject}\n{l.body}\n---"
      out.flush
      return .printed
    return .none

/-! ## Letters -/

structure RoundInfo where
  name : String
  date : String
  budget : String
  description : String
  locale : String

private def details (r : RoundInfo) (de : Bool) : String :=
  let line (label v : String) := if v.isEmpty then "" else s!"{label}: {v}\n"
  if de then line "Datum" r.date ++ line "Budget" r.budget ++
    (if r.description.isEmpty then "" else s!"\n{r.description}\n")
  else line "Date" r.date ++ line "Budget" r.budget ++
    (if r.description.isEmpty then "" else s!"\n{r.description}\n")

def Letter.invitation (r : RoundInfo) (name link : String) : Letter :=
  if r.locale == "de" then
    { subject := s!"Wichteln: {r.name}"
      body := s!"Hallo {name},\n\ndu bist beim Wichteln „{r.name}“ dabei.\n\n{details r true}\n\
        Dein persönlicher Link — hier schreibst du deinen Wunschzettel und siehst nach der \
        Auslosung, wen du beschenkst:\n\n{link}\n\nDer Link ist nur für dich: wer ihn hat, sieht, \
        wen du beschenkst. Bitte nicht weitergeben.\n" }
  else
    { subject := s!"Secret Santa: {r.name}"
      body := s!"Hello {name},\n\nyou are taking part in the Secret Santa “{r.name}”.\n\n\
        {details r false}\nYour private link — write your wish list there, and after the draw \
        see whom you give to:\n\n{link}\n\nThe link is yours alone: whoever has it sees whom you \
        give to. Please do not pass it on.\n" }

def Letter.drawn (r : RoundInfo) (name : String) : Letter :=
  if r.locale == "de" then
    { subject := s!"Wichteln: {r.name} ist ausgelost"
      body := s!"Hallo {name},\n\ndie Auslosung für „{r.name}“ ist erfolgt. Öffne den Link aus \
        deiner Einladung, um zu sehen, wen du beschenkst.\n\n{details r true}" }
  else
    { subject := s!"Secret Santa: {r.name} is drawn"
      body := s!"Hello {name},\n\nthe draw for “{r.name}” is done. Open the link from your \
        invitation to see whom you give to.\n\n{details r false}" }

def Letter.undone (r : RoundInfo) (name : String) : Letter :=
  if r.locale == "de" then
    { subject := s!"Wichteln: {r.name}: die Auslosung wurde zurückgenommen"
      body := s!"Hallo {name},\n\ndie Auslosung für „{r.name}“ wurde vom Organisator \
        zurückgenommen; wen du beschenkst, wird neu gelost. Dein Link bleibt gültig. Er zeigt \
        an, ob er dir schon einmal jemanden gezeigt hat.\n" }
  else
    { subject := s!"Secret Santa: {r.name}: the draw was undone"
      body := s!"Hello {name},\n\nthe organiser has undone the draw for “{r.name}”; whom you \
        give to will be drawn again. Your link stays valid. It shows whether it has shown you \
        someone before.\n" }

def Letter.message (r : RoundInfo) (name : String) (fromGiver : Bool) : Letter :=
  if r.locale == "de" then
    { subject := s!"Wichteln: {r.name}: eine neue Nachricht"
      body := s!"Hallo {name},\n\n{if fromGiver then "dein Wichtel" else "die Person, die du beschenkst,"} \
        hat dir eine Nachricht geschrieben. Du findest sie über den Link aus deiner Einladung.\n" }
  else
    { subject := s!"Secret Santa: {r.name}: a new message"
      body := s!"Hello {name},\n\n{if fromGiver then "your Secret Santa" else "the person you give to"} \
        has written you a message. You find it through the link from your invitation.\n" }

/-! ## Email and Zulip -/

/-- A string in curl's config syntax: double-quoted, with backslash escapes. -/
def configQuote (s : String) : String :=
  let esc (c : Char) : String := match c with
    | '\\' => "\\\\" | '"' => "\\\"" | '\n' => "\\n" | '\r' => "\\r" | '\t' => "\\t"
    | c => c.toString
  "\"" ++ String.join (s.toList.map esc) ++ "\""

/-- Run curl with `config` on its standard input; its exit code and standard output. -/
def runCurl (args : Array String) (config : String) : IO (UInt32 × String) := do
  -- `-q` first: no `.curlrc` may add options.
  let all := #["-q", "-sS", "--max-time", "30"] ++ args ++ #["--config", "-"]
  let child ← IO.Process.spawn
    { cmd := "curl", args := all, stdin := .piped, stdout := .piped, stderr := .piped }
  let child ← do
    let (stdin, child) ← child.takeStdin
    stdin.putStr config
    stdin.flush
    pure child
  let errTask ← IO.asTask child.stderr.readToEnd .dedicated
  let out ← child.stdout.readToEnd
  let err ← IO.ofExcept errTask.get
  let code ← child.wait
  if code != 0 then log "notify" s!"curl: exit {code}: {err.trimAscii}"
  return (code, out)

/-- An address fit for a header: no line breaks, no angle brackets, one `@`. -/
def validAddress (s : String) : Bool :=
  s.length ≤ 254 && plainLine s && !s.any (fun c => c == '<' || c == '>' || c == ' ' || c == ',') &&
    (s.splitOn "@").length == 2 && !(s.startsWith "@") && !(s.endsWith "@")

/-- A header value as RFC 2047 encoded UTF-8. -/
def encodedWord (s : String) : String := s!"=?UTF-8?B?{base64 s.toUTF8}?="

/-- The message curl uploads. -/
def mailText (cfg : EmailConfig) (to : Contact) (addr : String) (l : Letter) : String :=
  s!"From: {encodedWord cfg.fromName} <{cfg.«from»}>\r\nTo: {encodedWord to.name} <{addr}>\r\n\
    Subject: {encodedWord l.subject}\r\nMIME-Version: 1.0\r\n\
    Content-Type: text/plain; charset=utf-8\r\nContent-Transfer-Encoding: 8bit\r\n\r\n" ++
    (l.body.replace "\n" "\r\n")

def sendEmail (cfg : EmailConfig) (to : Contact) (addr : String) (l : Letter) : IO Bool := do
  if !validAddress addr || !validAddress cfg.«from» then return false
  let pass ← match cfg.passwordFile with
    | some f => some <$> (String.trimAscii <$> IO.FS.readFile f)
    | none => pure none
  let (h, path) ← IO.FS.createTempFile
  try
    h.putStr (mailText cfg to addr l)
    h.flush
    let user := match cfg.user, pass with
      | some u, some p => s!"user = {configQuote s!"{u}:{p}"}\n"
      | _, _ => ""
    let config := s!"url = {configQuote cfg.url}\nmail-from = {configQuote cfg.«from»}\n\
      mail-rcpt = {configQuote addr}\nupload-file = {configQuote path.toString}\n" ++ user ++
      (if cfg.url.startsWith "smtp://" then "ssl-reqd\n" else "")
    let (code, _) ← runCurl #[] config
    return code == 0
  finally
    try IO.FS.removeFile path catch _ => pure ()

/-- The `to` of a Zulip direct message: a JSON list holding the one address, encoded as JSON
rather than pasted between quotes. -/
def zulipTo (to : String) : String := (Lean.toJson #[to]).compress

def sendZulip (cfg : ZulipConfig) (to : String) (l : Letter) : IO Bool := do
  if !validAddress to then return false
  let key := (← IO.FS.readFile cfg.apiKeyFile).trimAscii
  let config := s!"url = {configQuote s!"{cfg.site}/api/v1/messages"}\n\
    user = {configQuote s!"{cfg.botEmail}:{key}"}\n\
    data-urlencode = {configQuote "type=direct"}\n\
    data-urlencode = {configQuote s!"to={zulipTo to}"}\n\
    data-urlencode = {configQuote s!"content=**{l.subject}**\n\n{l.body}"}\n\
    write-out = \"%\{http_code}\"\noutput = \"/dev/null\"\n"
  let (code, out) ← runCurl #["--proto", "=https"] config
  return code == 0 && out.trimAscii.toString == "200"

def Notifier.ofConfig (c : Config) : Notifier where
  reaches ct := (c.email.isSome && ct.email.isSome) || (c.zulip.isSome && ct.zulip.isSome)
  send ct l := do
    if let (some cfg, some addr) := (c.email, ct.email) then
      if ← (try sendEmail cfg ct addr l catch e => do log "notify" s!"email: {e}"; pure false) then
        return .email
    if let (some cfg, some acct) := (c.zulip, ct.zulip) then
      if ← (try sendZulip cfg acct l catch e => do log "notify" s!"zulip: {e}"; pure false) then
        return .zulip
    (Notifier.fallback c.printLinks).send ct l

end Wichtel
