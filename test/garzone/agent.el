;;; agent.el --- A stand-in for Claude Code, as far as its hooks go  -*- lexical-binding: t; -*-

;;; Commentary:
;; It is started as Claude Code is, with the hooks in --settings, and it runs them as Claude
;; Code does: the command of each hook of an event, in a shell, with the event as JSON on the
;; standard input, in the environment it was started in.  What it tells is one turn: it
;; begins, waits for a line, takes it as a message, asks leave to use a tool, waits for a line,
;; uses the tool and ends the turn, waits for a line, and ends.
;;   emacs --batch -Q -l test/garzone/agent.el --settings JSON

;;; Code:

(require 'seq)

(let* ((settings (json-parse-string (cadr (member "--settings" command-line-args-left))
                                    :object-type 'alist :array-type 'list))
       (tell (lambda (event &rest fields)
               (seq-do (lambda (group)
                         (seq-do (lambda (hook)
                                   (with-temp-buffer
                                     (insert (json-serialize `((hook_event_name . ,event)
                                                               (session_id . "stand-in")
                                                               (cwd . ,default-directory)
                                                               ,@fields)))
                                     (call-process-region (point-min) (point-max) "sh" nil nil nil
                                                          "-c" (alist-get 'command hook))))
                                 (alist-get 'hooks group)))
                       (alist-get (intern event) (alist-get 'hooks settings))))))
  ;; The arguments are this script's, not Emacs's.
  (setq command-line-args-left nil)
  (funcall tell "SessionStart" '(source . "startup"))
  (read-from-minibuffer "")
  (funcall tell "UserPromptSubmit" '(prompt . "run the tests"))
  (funcall tell "PermissionRequest" '(tool_name . "Bash") '(tool_input . ((command . "make test"))))
  (read-from-minibuffer "")
  (funcall tell "PostToolUse" '(tool_name . "Bash"))
  (funcall tell "Stop" '(last_assistant_message . "They pass."))
  (read-from-minibuffer "")
  (funcall tell "SessionEnd" '(reason . "other"))
  (kill-emacs 0))

;;; agent.el ends here
