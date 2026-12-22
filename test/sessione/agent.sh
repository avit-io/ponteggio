#!/bin/sh
# A stand-in for an agent that speaks ACP, as far as a session goes: a message of JSON-RPC a
# line.  It begins a session, s-1, or takes it up again; another it does not know.  For every
# prompt it tells one turn: it says what it will do, calls a tool, asks leave of its host and
# waits for the answer; with leave the tool changes a.txt, without it it fails; and the turn
# ends.  If the turn is stopped while it waits, it ends as stopped.  With "fail" among its arguments it ends at once, as an agent that cannot start.
#   sh test/sessione/agent.sh ...
case " $* " in
  *" fail "*) echo "cannot start" >&2; exit 1 ;;
esac
say () { printf '%s\n' "$1"; }
update () {
  say '{"jsonrpc":"2.0","method":"session/update","params":{"sessionId":"s-1","update":'"$1"'}}'
}
while read -r line; do
  id=$(printf '%s' "$line" | sed -n 's/.*"id":\([0-9]*\).*/\1/p')
  case "$line" in
    *'"method":"initialize"'*)
      say '{"jsonrpc":"2.0","id":'"$id"',"result":{"protocolVersion":1,"agentCapabilities":{"loadSession":true}}}' ;;
    *'"method":"session/new"'*)
      say '{"jsonrpc":"2.0","id":'"$id"',"result":{"sessionId":"s-1","modes":{"currentModeId":"auto","availableModes":[{"id":"auto","name":"Auto"},{"id":"default","name":"Default"}]}}}' ;;
    *'"method":"session/set_mode"'*'"modeId":"default"'*)
      say '{"jsonrpc":"2.0","id":'"$id"',"result":{}}' ;;
    # As Claude's adapter does for auto on a model without it: another mode, said before the answer.
    *'"method":"session/set_mode"'*'"modeId":"edits"'*)
      update '{"sessionUpdate":"current_mode_update","currentModeId":"default"}'
      say '{"jsonrpc":"2.0","id":'"$id"',"result":{}}' ;;
    *'"method":"session/set_mode"'*)
      say '{"jsonrpc":"2.0","id":'"$id"',"error":{"code":-32602,"message":"No such mode"}}' ;;
    *'"method":"session/load"'*'"sessionId":"s-1"'*)
      # What was said before is told again: the host has already read it.
      update '{"sessionUpdate":"user_message_chunk","content":{"type":"text","text":"before"}}'
      say '{"jsonrpc":"2.0","id":'"$id"',"result":{}}' ;;
    *'"method":"session/load"'*)
      say '{"jsonrpc":"2.0","id":'"$id"',"error":{"code":-32002,"message":"No such session"}}' ;;
    *'"method":"session/prompt"'*)
      update '{"sessionUpdate":"agent_thought_chunk","content":{"type":"text","text":"hm"}}'
      update '{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":"I write"}}'
      update '{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":" it."}}'
      update '{"sessionUpdate":"tool_call","toolCallId":"t-1","title":"Write","kind":"edit","status":"pending","rawInput":{"file_path":"a.txt","content":"hi"}}'
      say '{"jsonrpc":"2.0","method":"craft/whatever","id":99,"params":{}}'
      read -r answer
      say '{"jsonrpc":"2.0","id":100,"method":"session/request_permission","params":{"sessionId":"s-1","toolCall":{"toolCallId":"t-1","title":"Write","rawInput":{"file_path":"a.txt","content":"hi"},"content":[{"type":"diff","path":"a.txt","oldText":null,"newText":"hi"}]},"options":[{"optionId":"yes-1","name":"Yes","kind":"allow_once"},{"optionId":"all","name":"Always","kind":"allow_always"},{"optionId":"no-1","name":"No","kind":"reject_once"}]}}'
      # The answer, and before it, if the turn is stopped, the notification that says so.
      while read -r answer; do
        case "$answer" in *'"id":100'*) break ;; esac
      done
      case "$answer" in
        *'"outcome":"cancelled"'*)
          say '{"jsonrpc":"2.0","id":'"$id"',"result":{"stopReason":"cancelled"}}'
          continue ;;
        *'"id":100'*'"optionId":"yes-1"'*|*'"id":100'*'"optionId":"all"'*)
          update '{"sessionUpdate":"tool_call_update","toolCallId":"t-1","status":"completed","content":[{"type":"content","content":{"type":"text","text":"written"}},{"type":"diff","path":"a.txt","oldText":null,"newText":"hi\n"}]}'
          update '{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":"I wrote it."}}' ;;
        *)
          update '{"sessionUpdate":"tool_call_update","toolCallId":"t-1","status":"failed","content":[{"type":"content","content":{"type":"text","text":"not granted"}}]}'
          update '{"sessionUpdate":"agent_message_chunk","content":{"type":"text","text":"I could not."}}' ;;
      esac
      say '{"jsonrpc":"2.0","id":'"$id"',"result":{"stopReason":"end_turn"}}' ;;
  esac
done
