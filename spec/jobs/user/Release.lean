import io.Host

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
