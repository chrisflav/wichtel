import Wichtel

open Wichtel Std.Async

def usage : String := "usage: wichtel [serve | new-token | check RULES-FILE] [--config PATH]

  serve        run the server (default)
  new-token    print a creation token, and the hash that goes in creationTokenHash
  check FILE   check a rule file and print what is wrong with it"

def flag (args : List String) (name : String) : Option String :=
  match args.dropWhile (· != name) with
  | _ :: v :: _ => some v
  | _ => none

def serve (config : Config) : IO Unit := do
  let conn ← Store.open_ config.dbPath
  let ctx : Api.Ctx := { config, db := ← Std.Mutex.new conn, notifier := Notifier.ofConfig config }
  let channels := (if config.email.isSome then ["email"] else []) ++
    (if config.zulip.isSome then ["Zulip"] else [])
  log "main" s!"listening on {config.host}:{config.port}, links under {config.publicOrigin}, \
    {if channels.isEmpty then "no email or Zulip: links are handed out by the organiser" else
      "sending by " ++ " and ".intercalate channels}"
  Async.block do
    let server ← Server.serve ctx
    server.waitShutdown

def main (args : List String) : IO UInt32 := do
  let positional := args.filter (!·.startsWith "-") |>.filter (fun a => flag args "--config" != some a)
  match positional with
  | [] | ["serve"] =>
    let path := (flag args "--config").getD "config.json"
    let config ← try Config.load path catch e =>
      IO.eprintln s!"configuration error: {e}"
      return 1
    serve config
    return 0
  | ["new-token"] =>
    let token ← Crypto.randomHex 24
    IO.println s!"token              {token}"
    IO.println s!"creationTokenHash  {Crypto.sha256Hex token}"
    return 0
  | ["check", file] =>
    match Rules.validate (← IO.FS.readFile file) with
    | .ok (p, ws) =>
      for w in ws do IO.println s!"{file}: {w}"
      IO.println s!"{file}: {p.clauses.size} rule(s), no errors"
      return 0
    | .error ds =>
      for d in ds do IO.println s!"{file}: {d}"
      return 1
  | _ => IO.eprintln usage; return 2
