import Wichtel.Api

/-!
# HTTP server

`/api/…` is the JSON API (`Wichtel.Api`); every other path is the page, from a fixed list of
files, so that no decoded path segment can name another file. The page loads nothing from
anywhere else: no fonts, no scripts, no trackers.
-/

open Std.Http Std.Http.Server Std.Async Std.Net Lean

namespace Wichtel.Server

def headerValue (r : Request Body.Stream) (name : String) : Option String :=
  (Header.Name.ofString? name).bind (r.line.headers.get? ·) |>.map toString

def buildResponse (r : Api.ApiResponse) : Async (Response Body.Full) :=
  (Response.withStatus r.status
    |>.header! "Cache-Control" "no-store"
    |>.header! "X-Content-Type-Options" "nosniff"
    |>.header! "Referrer-Policy" "no-referrer").json r.body.compress

/-- The page's files. -/
def staticFile : List String → String
  | ["app.js"] => "app.js"
  | ["i18n.js"] => "i18n.js"
  | ["style.css"] => "style.css"
  | ["favicon.svg"] => "favicon.svg"
  | _ => "index.html"

def contentTypeOf (name : String) : String :=
  if name.endsWith ".html" then "text/html; charset=utf-8"
  else if name.endsWith ".js" then "text/javascript; charset=utf-8"
  else if name.endsWith ".css" then "text/css; charset=utf-8"
  else if name.endsWith ".svg" then "image/svg+xml"
  else "application/octet-stream"

/-- The page runs no inline script, loads nothing from elsewhere and cannot be framed. -/
def withPageHeaders (b : Response.Builder) : Response.Builder :=
  b |>.header! "Content-Security-Policy"
      "default-src 'self'; img-src 'self' data:; style-src 'self'; base-uri 'none'; \
       form-action 'self'; frame-ancestors 'none'"
    |>.header! "X-Content-Type-Options" "nosniff"
    |>.header! "X-Frame-Options" "DENY"
    |>.header! "Referrer-Policy" "no-referrer"

def serveStatic (ctx : Api.Ctx) (method : Method) (segs : List String) :
    Async (Response Body.Full) := do
  if method != .get && method != .head then
    return ← (Response.withStatus .methodNotAllowed).text "the page is only read"
  let name := staticFile segs
  let file := ctx.config.staticDir / name
  if !(← (file.pathExists : IO Bool)) then
    return ← Response.notFound.text "no frontend"
  let bytes ← (IO.FS.readBinFile file : IO ByteArray)
  (withPageHeaders Response.ok
    |>.header! "Content-Type" (contentTypeOf name)
    |>.header! "Cache-Control" "no-cache").fromBytes bytes

structure AppHandler where
  ctx : Api.Ctx

instance : Handler AppHandler where
  ResponseBody := Body.Any
  onRequest h req := do
    let segs := (req.line.uri.path.toDecodedSegments.filter (· ≠ "")).toList
    match segs with
    | "api" :: rest =>
      let bytes ← try
          some <$> req.body.readAll (maximumSize := some Api.maxBodyBytes.toUInt64)
        catch _ => pure none
      let some (bytes : ByteArray) := bytes
        | return ((← buildResponse Api.ApiError.tooLarge.toResponse : Response Body.Full) :
            Response Body.Any)
      let r : Api.Req := { method := req.line.method, segments := rest
                           body := (String.fromUTF8? bytes).getD "", header := headerValue req }
      return ((← buildResponse (← (Api.handle h.ctx r : IO Api.ApiResponse)) : Response Body.Full) :
        Response Body.Any)
    | _ => return ((← serveStatic h.ctx req.line.method segs : Response Body.Full) :
        Response Body.Any)
  onFailure _ err := do
    log "http" s!"connection error: {err}"

def serve (ctx : Api.Ctx) : Async Server := do
  let some ip := IPv4Addr.ofString ctx.config.host
    | throw (IO.userError s!"'host' is an IPv4 address, not {ctx.config.host}")
  let addr : SocketAddress := .v4 { addr := ip, port := ctx.config.port }
  Std.Http.Server.serve addr (AppHandler.mk ctx) { maxHeaders := 128 }

end Wichtel.Server
