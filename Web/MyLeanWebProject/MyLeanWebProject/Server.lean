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

/-- Only `POST` requests can reach a state-changing route. -/
theorem route_mutating_post {method : Method} {path : List String} {id : Nat}
    (h :
      route method path = .add ∨ route method path = .toggle id ∨ route method path = .delete id) :
    (method == .post) = true := by
  unfold route at h
  cases hm : (method == Method.post)
  · exfalso
    simp only [hm] at h
    split at h
    · split at h <;> simp at h
    · simp at h
    · split at h <;> simp at h
    · simp at h
  · rfl

private theorem repr_isEmpty (id : Nat) : id.repr.isEmpty = false := by
  cases h : id.repr.isEmpty
  · rfl
  · have hParse := Nat.toNat?_repr id
    rw [String.isEmpty_iff.mp h, show "".toNat? = none by cbv] at hParse
    cases hParse

/-- The toggle URL rendered for a task routes back to that same task. -/
theorem route_toggle (id : Nat) : route .post ["tasks", toString id, "toggle"] = .toggle id := by
  have hTasks : "tasks".isEmpty = false := by decide
  have hToggle : "toggle".isEmpty = false := by decide
  have hPost : (Method.post == Method.post) = true := by decide
  simp [route, List.filter, repr_isEmpty, hTasks, hToggle, hPost, Nat.toNat?_repr]

/-- The delete URL rendered for a task routes back to that same task. -/
theorem route_delete (id : Nat) : route .post ["tasks", toString id, "delete"] = .delete id := by
  have hTasks : "tasks".isEmpty = false := by decide
  have hDelete : "delete".isEmpty = false := by decide
  have hPost : (Method.post == Method.post) = true := by decide
  simp [route, List.filter, repr_isEmpty, hTasks, hDelete, hPost, Nat.toNat?_repr]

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

/-- Request handler holding the shared in-memory state, which is valid by construction. -/
structure WebHandler where
  state : Std.Mutex ValidState

private def errorPage (status : Status) (message : String) : Async (Response Body.Full) :=
  Response.withStatus status |>.text message

private def redirectHome : Async (Response Body.Full) :=
  Response.withStatus .seeOther |>.header! "Location" "/" |>.text ""

/-- Apply `msg` if the task exists, atomically with the existence check. -/
private def modifyTask (self : WebHandler) (id : Nat) (msg : Msg) : Async (Response Body.Full) := do
  let found ←
    self.state.atomically do
        let s ← get
        if s.val.contains id then
          set (s.update msg)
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
    Response.ok |>.html (Html.renderPage s.val)
  | .add =>
    let bytes : ByteArray ← req.body.readAll
    match (String.fromUTF8? bytes).bind (formField? · "title") |>.bind normalizeTitle? with
    | some title =>
      self.state.atomically (modify (·.update (.add title)))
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
  return { state := ← Std.Mutex.new ValidState.initial }

/-- Start the Web service and block until it shuts down. -/
def run (host : Net.IPv4Addr) (port : UInt16) : IO Unit :=
  Async.block do
    let server ← Http.Server.serve (.v4 ⟨host, port⟩) (← WebHandler.new) config
    let boundPort := (server.localAddr.map (·.port)).getD port
    IO.println s!"MyLeanWebProject listening on http://{host}:{boundPort} (Ctrl+C to stop)"
    (← IO.getStdout).flush
    server.waitShutdown

end MyLeanWebProject.Server
