import MyLeanWebProject

open MyLeanWebProject.App
open MyLeanWebProject.Html
open MyLeanWebProject.Server
open Std.Http.Internal.Test

/-- Compile-time proof: the initial state satisfies the id invariant. -/
example : AppState.initial.Valid :=
  AppState.initial_valid

/-- Compile-time proof: any message preserves the id invariant. -/
example (s : AppState) (h : s.Valid) (msg : Msg) : (update s msg).Valid :=
  update_valid h msg

/-- Compile-time proof: a deleted task is gone, so requests for it get a 404. -/
example (s : AppState) (id : Nat) : (update s (.delete id)).contains id = false := by
  simp [← Bool.not_eq_true, AppState.contains_iff, mem_update_delete]

private def assertEq [BEq α] [ToString α] (name : String) (actual expected : α) : IO Bool := do
  if actual == expected then
    IO.println s!"[PASS] {name}"
    return true
  else
    IO.eprintln s!"[FAIL] {name}: expected '{expected}', got '{actual}'"
    return false

private def assertTrue (name : String) (cond : Bool) : IO Bool :=
  assertEq name cond true

private def assertRoute (name : String) (actual expected : Route) : IO Bool :=
  assertEq name (reprStr actual) (reprStr expected)

/-- Send one raw request through the real HTTP protocol layer over a mock connection. -/
private def assertHttp (web : WebHandler) (name method path body status : String)
    (needle : String := "") : IO Bool := do
  let raw :=
    s!"{method} {path} HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n" ++
      s!"Content-Length: {body.utf8ByteSize}\r\n\r\n{body}"
  let handler : TestHandler := fun req => do
    let res ← web.handle req
    return { line := res.line, body := res.body, extensions := res.extensions }
  try
    checkTimed name (raw := raw) (handler := handler) (config := config) (expect := fun response =>
        do
        assertStatus response s!"HTTP/1.1 {status}"
        assertContains response needle)
    IO.println s!"[PASS] {name}"
    return true
  catch e =>
    IO.eprintln s!"[FAIL] {name}: {e}"
    return false

def main : IO UInt32 := do
  let s0 := AppState.initial
  let sAdded := update s0 (.add ⟨"Hi", by decide, by decide⟩)
  let sReused := update (update sAdded (.delete 5)) (.add ⟨"Again", by decide, by decide⟩)
  let hostile := update {} (.add ⟨"<script>\"'&", by decide, by decide⟩)
  let web ← WebHandler.new
  let results ←
    [assertEq "initial task count" s0.items.length 4, assertEq "initial done count" s0.doneCount 1,
            assertEq "toggle first item off" (update s0 (.toggle 1)).doneCount 0,
            assertEq "add appends a task" (sAdded.items.map (·.title.val)).getLast! "Hi",
            assertEq "delete removes the task" (update s0 (.delete 2)).items.length 3,
            assertEq "deleted ids are not reused" (sReused.items.map (·.id)) [1, 2, 3, 4, 6],
            assertEq "title is trimmed" ((normalizeTitle? "  Hi ").map (·.val)) (some "Hi"),
            assertEq "blank title is rejected" ((normalizeTitle? "   ").map (·.val)) none,
            assertEq "overlong title is rejected" ((normalizeTitle? ("".pushn 'a' 61)).map (·.val))
              none,
            assertTrue "page escapes task titles"
              ((renderPage hostile).contains "<span>&lt;script&gt;&quot;&#39;&amp;</span>"),
            assertRoute "route GET /" (route .get [""]) .index,
            assertRoute "route POST /tasks/3/toggle" (route .post ["tasks", "3", "toggle"])
              (.toggle 3),
            assertRoute "route GET /tasks/3/delete" (route .get ["tasks", "3", "delete"])
              (.methodNotAllowed "POST"),
            assertRoute "route non-numeric id" (route .post ["tasks", "x", "toggle"]) .notFound,
            assertEq "form decodes plus and percent" (formField? "a=1&title=A+%ED%95%9C%26" "title")
              (some "A 한&"),
            assertEq "form rejects missing field" (formField? "a=1" "title") none,
            assertHttp web "HTTP GET / serves HTML" "GET" "/" "" "200" "text/html",
            assertHttp web "HTTP POST /tasks redirects" "POST" "/tasks" "title=New+task" "303",
            assertHttp web "HTTP added task is shown" "GET" "/" "" "200" "<span>New task</span>",
            assertHttp web "HTTP toggle redirects" "POST" "/tasks/5/toggle" "" "303",
            assertHttp web "HTTP toggle is reflected" "GET" "/" "" "200" "2/5 done",
            assertHttp web "HTTP delete redirects" "POST" "/tasks/5/delete" "" "303",
            assertHttp web "HTTP delete is reflected" "GET" "/" "" "200" "1/4 done",
            assertHttp web "HTTP unknown task" "POST" "/tasks/99/toggle" "" "404",
            assertHttp web "HTTP blank title" "POST" "/tasks" "title=+" "400",
            assertHttp web "HTTP oversized body" "POST" "/tasks" ("title=".pushn 'a' 5000) "413",
            assertHttp web "HTTP wrong method" "GET" "/tasks" "" "405" "Allow: POST",
            assertHttp web "HTTP unknown path" "GET" "/nope" "" "404"].mapM
        id
  if results.all id then
    IO.println s!"All {results.length} tests passed."
    return 0
  else
    IO.eprintln "Some tests failed."
    return 1
