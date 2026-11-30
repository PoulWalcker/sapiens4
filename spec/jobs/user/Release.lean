import io.Host
import io.CryptoWindow

open Lean System
namespace Spec.User

def retainModelSettingsAcrossRestart : IO Unit := IO.FS.withTempDir fun directory => do
  let defaults := json% {provider: "codex", model: "gpt-6-astra", effort: "medium"}
  let (owner, saved) ← withHost directory fun host => do
    let owner ← host.agent "Reviewer"
    let overrides := Json.mkObj [(owner, json% {provider: "codex", model: "gpt-6-luna", effort: "low"})]
    let saved ← host.api "PUT" "/api/model-settings" (json% {revision: 0, defaults: $(defaults), overrides: $(overrides)})
    for (body, status) in [
      (json% {revision: 0, defaults: $(defaults), overrides: {}}, 409),
      (json% {revision: 1, defaults: {provider: "unknown", model: "unsupported", effort: "medium"}, overrides: {}}, 400),
      (json% {revision: 1, defaults: $(defaults), overrides: {"missing-sapi": $(defaults)}}, 404)] do
      discard <| host.api "PUT" "/api/model-settings" body status
      IO.ofExcept <| requireThat "invalid save changed model settings" ((← host.api "GET" "/api/model-settings") == saved)
    return (owner, saved)
  withHost directory fun host => do
    IO.ofExcept <| requireThat "restart changed model settings" ((← host.api "GET" "/api/model-settings") == saved)
    discard <| host.completedMessage owner "Use my saved model override"
    let inherited ← host.api "PUT" "/api/model-settings" (json% {revision: 1, defaults: $(defaults), overrides: {}})
    IO.ofExcept <| fieldsMatch inherited (json% {defaults: $(defaults), overrides: {}})
    discard <| host.completedMessage owner "Use the corpora default again"

private def replyAt (replies : Array Json) (index : Nat) : Except String Json :=
  match replies[index]? with
  | some reply => .ok reply
  | none => .error s!"missing reply {index}"

private def environmentOf (host : Host) : IO String :=
  untilSome "environment from the host key" do
    let place ← IO.ofExcept <| (← host.api "GET" "/api/corpora").getObjVal? "environment"
    match ← IO.ofExcept <| place.getObjVal? "id" with
    | .str named => return some named
    | .null => return none
    | other => throw <| IO.userError s!"unexpected environment id {other.compress}"

def keepOneEnvironmentAcrossRestart : IO Unit := IO.FS.withTempDir fun directory => IO.FS.withTempDir fun other => do
  let waiting ← withHost directory fun host => do
    let place ← IO.ofExcept <| (← host.api "GET" "/api/corpora").getObjVal? "environment"
    IO.ofExcept <| place.getObjVal? "id"
  IO.ofExcept <| requireThat "environment existed before the host key" (waiting == Json.null)
  let first ← withCryptoHost directory environmentOf
  let again ← withCryptoHost directory environmentOf
  let elsewhere ← withCryptoHost other environmentOf
  IO.ofExcept <| requireThat "restart changed the environment" (!first.isEmpty && again == first)
  IO.ofExcept <| requireThat "two data folders shared one environment" (elsewhere != first)

def shareHistoryWithoutDeviceKeys : IO Unit := IO.FS.withTempDir fun directory => do
  withCryptoHost directory fun host => do
    let environment ← environmentOf host
    let whole ← host.api "GET" "/api/yoke/history?after=0"
    let later ← host.api "GET" "/api/yoke/history?after=1"
    let rejected ← host.api "GET" "/api/yoke/history?after=first" none 400
    IO.ofExcept do
      let reason ← stringField rejected "error"
      requireThat "bad cursor was not explained" (!reason.isEmpty)
      requireThat "history named another environment" ((← stringField whole "environment") == environment)
      let first ← (← whole.getObjValAs? (Array Json) "appends").mapM (·.getObjValAs? Nat "appendId")
      let rest ← (← later.getObjValAs? (Array Json) "appends").mapM (·.getObjValAs? Nat "appendId")
      requireThat "history missed the first write" (first.contains 1)
      requireThat "history repeated writes before the cursor" (rest.all (· > 1))
      requireThat "history shared a device-only key" ((whole.compress.splitOn "local/").length == 1)

private def catchUp (url : String) (directory : FilePath) : IO Json := do
  let root ← repoRoot
  let command := #["yoke", "catch-up", "--from", url, "--data-dir", directory.toString]
  let output ← IO.Process.output {cmd := (binary root "sapiens4").toString, args := command, cwd := root}
  unless output.exitCode == 0 do throw <| IO.userError s!"catch-up failed: {output.stdout}{output.stderr}"
  IO.ofExcept <| Json.parse output.stdout.trimAscii.toString

def catchUpWithoutRepeating : IO Unit := IO.FS.withTempDir fun directory => IO.FS.withTempDir fun standby => do
  let (sapi, writer, first, second) ← withCryptoHost directory fun host => do
    let sapi ← host.agent "Reviewer"
    let writer ← environmentOf host
    let first ← catchUp host.url standby
    let second ← catchUp host.url standby
    return (sapi, writer, first, second)
  IO.ofExcept do
    requireThat "catch-up followed another writer" ((← stringField first "source") == writer)
    requireThat "catch-up copied nothing" ((← first.getObjValAs? Nat "applied") > 0)
    requireThat "second catch-up repeated writes" ((← second.getObjValAs? Nat "applied") == 0)
  withHost standby fun host => do
    let state ← host.state
    let copied ← IO.ofExcept <| state.getObjVal? "agents" >>= (uniqueRecord · "id" (toJson sapi))
    IO.ofExcept <| fieldsMatch copied (json% {name: "Reviewer"})

private def mcpSession (url : String) (requests : Array Json) : IO (Array Json) := do
  let root ← repoRoot
  let handshake := json% {jsonrpc: "2.0", id: 0, method: "initialize", params: {
    protocolVersion: "2025-11-25", capabilities: {}, clientInfo: {name: "spec", version: "1"}}}
  let input := String.intercalate "\n" ((#[handshake] ++ requests).toList.map Json.compress) ++ "\n"
  let output ← IO.Process.output {cmd := (binary root "sapiens4").toString, args := #["mcp", "--url", url], cwd := root} (some input)
  unless output.exitCode == 0 do throw <| IO.userError s!"MCP failed: {output.stderr}"
  let replies ← IO.ofExcept <| (output.stdout.trimAscii.toString.splitOn "\n").toArray.mapM Json.parse
  IO.ofExcept do
    requireThat "missing MCP replies" (replies.size == requests.size + 1)
    fieldsMatch ((← replyAt replies 0).getObjValD "result") (json% {protocolVersion: "2025-11-25"})
    for index in [:replies.size] do
      fieldsMatch (← replyAt replies index) (json% {id: $(index)})
  return replies.extract 1 replies.size

private def tool (id : Nat) (name : String) (arguments : Json := json% {}) : Json :=
  json% {jsonrpc: "2.0", id: $(id), method: "tools/call", params: {name: $(name), arguments: $(arguments)}}

private def toolBody (reply : Json) : Except String Json := do
  let result ← reply.getObjVal? "result"
  fieldsMatch result (json% {isError: false})
  let content ← result.getObjValAs? (Array Json) "content"
  Json.parse (← stringField (← replyAt content 0) "text")

def completeWorkThroughMcp : IO Unit := IO.FS.withTempDir fun directory => do
  withHost directory fun host => do
    let owner ← host.chief
    let corpora ← IO.ofExcept <| stringField ((← host.state).getObjValD "corpora") "id"
    let replies ← mcpSession host.url #[
      json% {jsonrpc: "2.0", id: 1, method: "tools/list", params: {}},
      tool 2 "corpora",
      tool 3 "sapis" (json% {corpora: $(corpora)}),
      tool 4 "send" (json% {corpora: $(corpora), sapi: $(owner), text: "Review release readiness"}),
      tool 5 "chat" (json% {corpora: $(corpora), sapi: $(owner), limit: 1, wait: 30})]
    IO.ofExcept do
      let tools ← ((← replyAt replies 0).getObjValD "result").getObjValAs? (Array Json) "tools"
      requireThat "MCP tool catalog changed" ((← tools.mapM (fun item => stringField item "name")) == #["corpora", "sapis", "chat", "send", "lifecycle"])
      discard <| uniqueRecord (← toolBody (← replyAt replies 1)) "id" (toJson corpora)
      discard <| uniqueRecord (← toolBody (← replyAt replies 2)) "id" (toJson owner)
      let sent ← toolBody (← replyAt replies 3)
      let turn ← uniqueRecord (← toolBody (← replyAt replies 4)) "id" (← sent.getObjVal? "id")
      fieldsMatch turn (json% {status: "done"})
    let lifecycle ← mcpSession host.url #[
      tool 1 "lifecycle" (json% {corpora: $(corpora), action: "pause"}),
      tool 2 "send" (json% {corpora: $(corpora), sapi: $(owner), text: "Refuse while paused"}),
      tool 3 "lifecycle" (json% {corpora: $(corpora), action: "activate"})]
    IO.ofExcept do
      fieldsMatch (← toolBody (← replyAt lifecycle 0)) (json% {status: "paused"})
      fieldsMatch ((← replyAt lifecycle 1).getObjValD "result") (json% {isError: true})
      fieldsMatch (← toolBody (← replyAt lifecycle 2)) (json% {status: "active"})

end Spec.User
