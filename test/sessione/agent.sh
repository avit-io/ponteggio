#!/bin/sh
# A stand-in for Claude Code, as far as a session goes.  It is started as Claude Code is, and
# tells as Claude Code does: a line of JSON at a time, with the parts a session reads and some
# it does not.  For every line it is given it tells one turn: it says what it will do, uses a
# tool, asks leave of its host and waits for the answer, a line; with leave it uses the tool,
# without it it says so; and it ends the turn.  With "fail" among its arguments it prints what
# is wrong and ends, as Claude Code does with a session it does not find.
#   sh test/sessione/agent.sh ...
case " $* " in
  *" fail "*) echo "No conversation found"; exit 1 ;;
esac
echo '{"type":"system","subtype":"init","session_id":"stand-in","tools":["Write"]}'
while read -r line; do
  echo '{"type":"assistant","message":{"content":[{"type":"thinking","thinking":""}]}}'
  echo '{"type":"assistant","message":{"content":[{"type":"text","text":"I write it."},{"type":"tool_use","name":"Write","input":{"file_path":"a.txt","content":"hi"}}]}}'
  echo '{"type":"rate_limit_event","rate_limit_info":{"status":"allowed"}}'
  echo '{"type":"control_request","request_id":"r-1","request":{"subtype":"can_use_tool","tool_name":"Write","input":{"file_path":"a.txt","content":"hi"},"tool_use_id":"t-1"}}'
  read -r answer
  case "$answer" in
    *'"request_id":"r-1"'*'"behavior":"allow"'*)
      echo '{"type":"user","message":{"content":[{"type":"tool_result","content":"written"}]}}'
      echo '{"type":"assistant","message":{"content":[{"type":"text","text":"I wrote it."}]}}' ;;
    *)
      echo '{"type":"system","subtype":"permission_denied","tool_name":"Write","message":"not granted"}'
      echo '{"type":"user","message":{"content":[{"type":"tool_result","is_error":true,"content":"not granted"}]}}'
      echo '{"type":"assistant","message":{"content":[{"type":"text","text":"I could not."}]}}' ;;
  esac
  echo '{"type":"result","subtype":"success","is_error":false}'
done
