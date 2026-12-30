import Wichtel.Util

/-!
# Configuration

A JSON file (`--config PATH`, by default `config.json`). Every field has a default, so `{}` is a
configuration that serves on `127.0.0.1:8080` with the database `wichtel.db` and prints the
links it would send.

Secrets are never in the file itself: the SMTP password and the Zulip API key are read from the
files the configuration names, so the configuration can be checked in and the secrets mounted.
-/

open Lean

namespace Wichtel

/-- Mail through an SMTP server, sent with `curl`. -/
structure EmailConfig where
  /-- `smtps://host:465`, or `smtp://host:587` (then STARTTLS is required). -/
  url : String
  /-- The sender's address. -/
  «from» : String
  fromName : String := "Wichtel"
  user : Option String := none
  /-- A file holding the password. -/
  passwordFile : Option String := none
  deriving Inhabited, Repr

instance : FromJson EmailConfig where
  fromJson? j := do
    return { url := ← j.getObjValAs? String "url", «from» := ← j.getObjValAs? String "from"
             fromName := (← optField j "fromName").getD "Wichtel"
             user := ← optField j "user", passwordFile := ← optField j "passwordFile" }

/-- Direct messages from a Zulip bot. -/
structure ZulipConfig where
  /-- `https://zulip.example.org` -/
  site : String
  botEmail : String
  /-- A file holding the bot's API key. -/
  apiKeyFile : String
  deriving Inhabited, Repr, FromJson

structure Config where
  host : String := "127.0.0.1"
  port : UInt16 := 8080
  dbPath : String := "wichtel.db"
  staticDir : System.FilePath := "static"
  /-- Where the service is reached, for the links it hands out. -/
  publicOrigin : String := "http://localhost:8080"
  /-- If set, creating a round needs the token whose SHA-256 this is (`wichtel new-token`). -/
  creationTokenHash : Option String := none
  /-- Print the letters nobody could be sent to the server's log. In a file, it defaults to
      `false` when email or Zulip is configured: the log then holds no links. -/
  printLinks : Bool := true
  email : Option EmailConfig := none
  zulip : Option ZulipConfig := none
  /-- Allow creating rounds without a creation token although email or Zulip is configured, i.e.
      let anyone who reaches the server send letters through it. -/
  openCreation : Bool := false
  /-- How long the search of a check or a draw may run, in seconds. -/
  searchSeconds : Nat := 10
  deriving Inhabited, Repr

/-- What a configuration must not be: a server that sends email or Zulip messages for anyone. -/
def Config.problem? (c : Config) : Option String :=
  if (c.email.isSome || c.zulip.isSome) && c.creationTokenHash.isNone && !c.openCreation then
    some "with email or Zulip configured, set 'creationTokenHash' (see `wichtel new-token`), \
      or anyone who reaches the server can have it send letters to any address; set \
      'openCreation' to true to allow that anyway"
  else if c.searchSeconds == 0 then some "'searchSeconds' is at least 1"
  else none

private def stripSlash (s : String) : String :=
  String.ofList (s.toList.reverse.dropWhile (· == '/')).reverse

instance : FromJson Config where
  fromJson? j := do
    let d : Config := {}
    let port : Option Nat ← optField j "port"
    let port ← match port with
      | some p => if p > 0 && p < 65536 then pure p.toUInt16 else throw "'port' is 1 to 65535"
      | none => pure d.port
    let staticDir : Option String ← optField j "staticDir"
    let email : Option EmailConfig ← optField j "email"
    let zulip : Option ZulipConfig ← optField j "zulip"
    return { host := (← optField j "host").getD d.host, port
             dbPath := (← optField j "dbPath").getD d.dbPath
             staticDir := (staticDir.map System.FilePath.mk).getD d.staticDir
             publicOrigin := stripSlash ((← optField j "publicOrigin").getD d.publicOrigin)
             creationTokenHash := ← optField j "creationTokenHash"
             printLinks := (← optField j "printLinks").getD (email.isNone && zulip.isNone)
             email, zulip
             openCreation := (← optField j "openCreation").getD false
             searchSeconds := (← optField j "searchSeconds").getD d.searchSeconds }

def Config.load (path : System.FilePath) : IO Config := do
  if !(← path.pathExists) then
    log "config" s!"{path} does not exist; using the defaults"
    return {}
  let text ← IO.FS.readFile path
  match Json.parse text >>= fromJson? with
  | .ok c =>
    if let some e := Config.problem? c then throw (IO.userError s!"{path}: {e}")
    return c
  | .error e => throw (IO.userError s!"{path}: {e}")

end Wichtel
