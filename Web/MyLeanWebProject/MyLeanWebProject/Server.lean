import MyLeanWebProject.App
import MyLeanWebProject.Html
import Std.Http

namespace MyLeanWebProject.Server

open MyLeanWebProject.App
open Std Async Http

/-- Outcome of matching a request method and path. -/
inductive Route where
  | index
  | add
  | toggle (id : Nat)
  | delete (id : Nat)
  | methodNotAllowed (allow : String)
  | notFound
  deriving Repr, BEq, DecidableEq

/-- Match a request method and decoded path segments (pure router). -/
def route (method : Method) (path : List String) : Route :=
  let post (target : Route) : Route := if method == .post then target else .methodNotAllowed "POST"
  match path.filter (!·.isEmpty) with
  | [] => if method == .get then .index else .methodNotAllowed "GET"
  | ["tasks"] => post .add
  | ["tasks", id, action] =>
    match id.toNat?, action with
    | some id, "toggle" => post (.toggle id)
    | some id, "delete" => post (.delete id)
    | _, _ => .notFound
  | _ => .notFound

/-- Look up a field in an `application/x-www-form-urlencoded` body. -/
def formField? (body name : String) : Option String :=
  (body.splitOn "&").findSome? fun pair => do
    let key :: rest := pair.splitOn "=" | none
    let decode (s : String) : Option String := do
      (← URI.EncodedQueryParam.fromString? s).decode
    guard ((← decode key) == name)
    decode ("=".intercalate rest)

/-- Server limits: submitted forms are tiny, so reject large bodies early. -/
def config : Config :=
  { maxBodySize := 4096 }

/-- Request handler holding the shared in-memory state. -/
structure WebHandler where
  state : Std.Mutex AppState

private def errorPage (status : Status) (message : String) : Async (Response Body.Full) :=
  Response.withStatus status |>.text message

private def redirectHome : Async (Response Body.Full) :=
  Response.withStatus .seeOther |>.header! "Location" "/" |>.text ""

/-- Apply `msg` if the task exists, atomically with the existence check. -/
private def modifyTask (self : WebHandler) (id : Nat) (msg : Msg) : Async (Response Body.Full) := do
  let found ←
    self.state.atomically do
        let s ← get
        if s.contains id then
          set (update s msg)
          return true
        return false
  if found then
    redirectHome
  else
    errorPage .notFound "Task not found"

/-- Handle one HTTP request. -/
def WebHandler.handle (self : WebHandler) (req : Request Body.Stream) :
    ContextAsync (Response Body.Full) := do
  match route req.line.method req.line.uri.path.toDecodedSegments.toList with
  | .index =>
    let s ← self.state.atomically get
    Response.ok |>.html (Html.renderPage s)
  | .add =>
    let bytes : ByteArray ← req.body.readAll
    match (String.fromUTF8? bytes).bind (formField? · "title") |>.bind normalizeTitle? with
    | some title =>
      self.state.atomically (modify (update · (.add title)))
      redirectHome
    | none =>
      errorPage .badRequest s!"Title must be 1 to {maxTitleLength} characters"
  | .toggle id =>
    modifyTask self id (.toggle id)
  | .delete id =>
    modifyTask self id (.delete id)
  | .methodNotAllowed allow =>
    Response.withStatus .methodNotAllowed |>.header! "Allow" allow |>.text "Method not allowed"
  | .notFound =>
    errorPage .notFound "Not found"

instance : Http.Server.Handler WebHandler where
  ResponseBody := Body.Full
  onRequest := WebHandler.handle
  onFailure _ err := IO.eprintln s!"[MyLeanWebProject] {err}"

/-- Create a handler with the starter tasks. -/
def WebHandler.new : BaseIO WebHandler :=
  return { state := ← Std.Mutex.new AppState.initial }

/-- Start the Web service and block until it shuts down. -/
def run (host : Net.IPv4Addr) (port : UInt16) : IO Unit :=
  Async.block do
    let server ← Http.Server.serve (.v4 ⟨host, port⟩) (← WebHandler.new) config
    let boundPort := (server.localAddr.map (·.port)).getD port
    IO.println s!"MyLeanWebProject listening on http://{host}:{boundPort} (Ctrl+C to stop)"
    (← IO.getStdout).flush
    server.waitShutdown

end MyLeanWebProject.Server
