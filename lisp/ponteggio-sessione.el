;;; ponteggio-sessione.el --- An agent in a buffer: events instead of a terminal  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0") (acp "0.18") (mcp-server-lib "0.4"))

;;; Commentary:
;; A garzone is a terminal: what one sees there is drawn by the agent, and Emacs does not know
;; what it says.  A session is the same agent without its terminal.  It tells what happens, and
;; takes what one says; the buffer is Emacs's, and what is in it is text one can search and move
;; in.
;;
;; The agent is still run, not replaced: the turn, the tools and the model are its own.  It is
;; spoken to in ACP, the Agent Client Protocol, which agents speak to the editors that host
;; them: Qwen Code with --acp, Claude Code through claude-agent-acp, and others.  The protocol
;; is the `acp' library's; what an agent tells in it is read here into events, a sum,
;; `ponteggio-told', and from there it is values.  What one reads of an event is a string,
;; `ponteggio-sessione-show', and the buffer is the events shown one after the other: nothing
;; else is kept.  The state after an event is `ponteggio-sessione-step', and it is the state of
;; any agent, so the line and `ponteggio-next' know nothing of sessions.
;; `ponteggio-sessione-event' is the only place where the buffer of a session changes.
;;
;; A session says which one it is: the agent gives its id when the session begins, and the
;; buffer keeps it, so that what the buffer is says how to take it up again.
;;
;; Leave is asked in the buffer.  What the agent may not do by its own rules it asks, and the
;; request is an event like the others: the session waits for you, the line says so, and y,
;; a or n is the answer.  What needs leave is the agent's to say, by its rules, its settings and
;; its mode, which one can choose among those it gives: Ponteggio asks you what it is asked, and
;; decides nothing.
;; shortcut: no rules of Ponteggio's own (what only reads passes, what changes the world waits);
;; when the agent's modes and its "always" are not enough.
;; shortcut: of what the agent asks its host only leave is read; another request is answered
;; that it is not known here, and the agent goes on without it.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'acp)
(require 'sinopia-sum)
(require 'sinopia-edit)
(require 'ponteggio-pontata)
(require 'ponteggio-garzone)
(require 'ponteggio-strumenti)

(declare-function project-root "project")
;; The harness is loaded after: it is a source of the events of a session, as ACP is.
(declare-function ponteggio-harness-model "ponteggio-harness")
(declare-function ponteggio-harness-run "ponteggio-harness")
(declare-function ponteggio-harness-say "ponteggio-harness")
(declare-function ponteggio-harness-stop "ponteggio-harness")
(declare-function ponteggio-harness-answer "ponteggio-harness")

;;;; Events

;; What happens in a session.  Ready: the session has begun, ID is the one the agent gives it,
;; and MODES those it can be put in.  Mode: the agent is in its mode ID.  Said: a message of yours.  Reply: text of the agent, as it comes, a piece at a time.
;; Use: it uses TOOL, and INPUT is what it gives it, as JSON.  Result: what a tool gave, TEXT,
;; and whether it went well.  Note: what Ponteggio says of the session: what went wrong
;; between it and the agent, or that you stopped the turn.  Ask: it asks leave to use TOOL,
;; and REQUEST is what it asks, the options among them; ID is what the answer says.
;; Answered: your answer to the request ID, yes or no.  Done: the turn has ended, well or not.
;; End: the process is no more.  Change: FILE was changed, and PATCH says how, a unified diff.
;; Plan: what the agent means to do, ENTRIES, each (STATUS . WHAT).  Helper: the agent sent a
;; helper, ID, to do WHAT, and it works on its own.  Aside: EVENT happened to the helper ID, not
;; to the agent.  Helped: the helper ID is back, well or not, and TEXT is what it says.  Goal:
;; you want TEXT of the session.  Reached: the agent says the goal TEXT is reached.
;;
;; This is the one language of a session: whichever agent it is, what it says is read into
;; these, and the rest of Ponteggio knows no other.  Not every agent says all of them: what
;; one can say is in its session, and `ponteggio-sessione-tells' gives it.
(sinopia-defdata ponteggio-told
  (ready id modes)
  (mode id)
  (said text)
  (reply text)
  (use tool input)
  (result ok text)
  (note text)
  (ask id tool request)
  (answered id yes)
  (done ok)
  (end)
  (change file patch)
  (plan entries)
  (helper id what)
  (aside id event)
  (helped id ok text)
  (goal text)
  (reached text))

(defun ponteggio-sessione--brief (text)
  "The first line of TEXT that says something, and of that what fits in a line.
A fence of Markdown, which agents put around what a tool gave, says nothing."
  (truncate-string-to-width
   (or (seq-find (lambda (line) (not (or (string-blank-p line) (string-prefix-p "```" line))))
                 (split-string text "\n"))
       "")
   160 nil nil "…"))

(defun ponteggio-sessione--shown (event)
  "What one reads of EVENT, a `ponteggio-told', whatever came before it."
  (pcase-exhaustive event
    (`(ready . ,_) "")
    (`(mode ,id) (format "  # the mode is %s\n" id))
    (`(said ,text) (format "\n> %s\n" (string-replace "\n" "\n> " text)))
    (`(reply ,text) (concat "\n" text))
    (`(use ,tool ,input)
     (if (string-empty-p input)
         (format "\n[%s]\n" tool)
       (format "\n[%s] %s\n" tool (ponteggio-sessione--brief input))))
    (`(result ,ok ,text)
     (let ((brief (ponteggio-sessione--brief text)))
       (if (string-empty-p brief) "" (format "  %s %s\n" (if ok "=" "!") brief))))
    (`(note ,text) (format "  # %s\n" text))
    (`(ask ,_ ,tool ,request)
     (format "  ? %s asks leave: y, %sor n\n" tool
             (if (ponteggio-sessione-option request 'always) "a for always, " "")))
    (`(answered ,_ ,yes) (pcase yes ('always "  = yes, always\n") ('nil "  ! no\n") (_ "  = yes\n")))
    (`(done ,ok) (if ok "" "\n! the turn failed\n"))
    (`(end) "\n~ the session has ended\n")
    (`(change ,file ,_) (format "  + %s\n" file))
    (`(plan ,entries)
     (concat "\n[plan]\n"
             (mapconcat (pcase-lambda (`(,status . ,what))
                          (format "  %s %s\n"
                                  (pcase status ("completed" "[x]") ("in_progress" "[>]") (_ "[ ]"))
                                  what))
                        entries "")))
    (`(helper ,_ ,what) (format "\n[helper] %s\n" what))
    ;; What a helper replies comes back with it, in helped: of the pieces nothing is shown.
    (`(aside ,_ (reply ,_)) "")
    (`(aside ,_ ,inner)
     (let ((text (string-trim (ponteggio-sessione--shown inner))))
       (if (string-empty-p text)
           ""
         (concat (mapconcat (lambda (line) (concat "  | " line)) (split-string text "\n") "\n")
                 "\n"))))
    (`(helped ,_ ,ok ,text)
     (format "  %s helper: %s\n" (if ok "=" "!") (ponteggio-sessione--brief text)))
    (`(goal ,text) (format "\n[goal] %s\n" text))
    (`(reached ,text) (format "  = goal reached: %s\n" text))))

(defun ponteggio-sessione-show (event &optional before)
  "What one reads of EVENT, a `ponteggio-told', after BEFORE: a string.
The buffer of a session is its events, shown one after the other.  A reply
comes in pieces: a piece after a piece goes on the same line, and what follows
the last piece begins a line of its own."
  (pcase (list (car-safe before) event)
    (`(reply (reply ,text)) text)
    (`(reply ,_) (concat "\n" (ponteggio-sessione--shown event)))
    (_ (ponteggio-sessione--shown event))))

(defun ponteggio-sessione-goals (goals event)
  "GOALS after EVENT: each (TEXT . REACHED), in the order they were set.
A goal joins them; that it is reached marks the first one of that text not
reached yet."
  (pcase event
    (`(goal ,text) (append goals (list (cons text nil))))
    (`(reached ,text)
     (let ((at (seq-position goals (cons text nil))))
       (if at
           (append (seq-take goals at) (list (cons text t)) (seq-drop goals (1+ at)))
         goals)))
    (_ goals)))

(defun ponteggio-sessione-goals-line (goals)
  "What the header of a session says of its GOALS, or nil if it has none."
  (and goals
       (concat "Goals: "
               (mapconcat (pcase-lambda (`(,text . ,reached))
                            (format "%s %s" (if reached "[x]" "[ ]") text))
                          goals " · "))))

(defun ponteggio-sessione-step (state event)
  "The state of a session that was in STATE, after EVENT.
A message of yours, and whatever the agent does: it works.  It asks leave: it
waits, for that tool.  A turn that ends: it is idle.  The process that ends: it
is gone.  That it is ready, its mode, a note and the goals change nothing.
This is the state when nothing else is asked: `ponteggio-sessione-after' knows
what is."
  (pcase-exhaustive event
    ((or `(ready . ,_) `(mode ,_) `(note ,_) `(goal ,_) `(reached ,_)) state)
    ((or `(said ,_) `(reply ,_) `(use ,_ ,_) `(result ,_ ,_) `(answered ,_ ,_)
         `(change ,_ ,_) `(plan ,_) `(helper ,_ ,_) `(aside ,_ ,_) `(helped ,_ ,_ ,_))
     (ponteggio-state-working))
    (`(ask ,_ ,tool ,_) (ponteggio-state-waiting tool))
    (`(done ,_) (ponteggio-state-idle))
    (`(end) (ponteggio-state-gone))))

(defun ponteggio-sessione-after (session event)
  "SESSION after EVENT: both are (STATE . PENDING).
STATE is the state of the session, and PENDING what has begun and not ended, in
the order it came: the turn, what you said, the requests for leave, and the
helpers at work.  What you said, a request or a helper joins them; an answer, or
a helper back, takes its own away.  The end of the turn takes the turn and the
requests, and the end of the process takes all.
While something is asked the session waits, for the first; while a helper
works, it works, even if the turn has ended; otherwise the state is what
`ponteggio-sessione-step' says."
  (pcase-let* ((`(,state . ,pending) session)
               (gone (lambda (tag id)
                       (seq-remove (lambda (begun) (equal (seq-take begun 2) (list tag id)))
                                   pending)))
               (left (pcase event
                       ((or `(said . ,_) `(ask . ,_) `(helper . ,_)) (append pending (list event)))
                       (`(answered ,id ,_) (funcall gone 'ask id))
                       (`(helped ,id . ,_) (funcall gone 'helper id))
                       (`(done ,_) (seq-filter (lambda (begun) (eq (car begun) 'helper)) pending))
                       (`(end) nil)
                       (_ pending)))
               (after (ponteggio-sessione-step state event)))
    (cons (pcase (seq-find (lambda (begun) (eq (car begun) 'ask)) left)
            (`(ask ,_ ,tool ,_) (ponteggio-state-waiting tool))
            (_ (if (and (eq (car after) 'idle) (assq 'helper left))
                   (ponteggio-state-working)
                 after)))
          left)))

;;;; ACP

(defun ponteggio-sessione--text (value)
  "VALUE if it is a string, and the empty string if it is not."
  (if (stringp value) value ""))

(defun ponteggio-sessione--lines (text)
  "The lines of TEXT, or none if it is no string, or empty."
  (and (stringp text) (not (string-empty-p text))
       (split-string (string-remove-suffix "\n" text) "\n")))

(defun ponteggio-sessione--common (one two)
  "How many lines ONE and TWO, lists of lines, have the same from their start."
  (named-let count ((one one) (two two) (same 0))
    (if (and one two (equal (car one) (car two)))
        (count (cdr one) (cdr two) (1+ same))
      same)))

(defun ponteggio-sessione--patch (diff)
  "DIFF, what ACP says of a file that changes, as a unified diff.
DIFF has the path, the old text, if the file was there, and the new.  The diff
is a hunk: the lines that changed, and three lines around them."
  ;; shortcut: one hunk, however far apart the changes are; a hunk each when they are far.
  ;; And if an agent gives a piece of the file, not all of it, lines count from the piece.
  (let* ((file (alist-get 'path diff))
         (old (ponteggio-sessione--lines (alist-get 'oldText diff)))
         (new (ponteggio-sessione--lines (alist-get 'newText diff)))
         (head (ponteggio-sessione--common old new))
         (tail (min (ponteggio-sessione--common (reverse old) (reverse new))
                    (- (length old) head) (- (length new) head)))
         (before (min head 3))
         (after (min tail 3))
         (from (- head before))
         (end (- (length old) tail))
         (removed (seq-subseq old head end))
         (added (seq-subseq new head (- (length new) tail)))
         (range (lambda (count) (format "%d,%d" (if (zerop count) from (1+ from)) count)))
         (lines (lambda (mark lines) (mapconcat (lambda (line) (concat mark line "\n")) lines ""))))
    (format "--- %s\n+++ %s\n@@ -%s +%s @@\n%s%s%s%s" file file
            (funcall range (+ before (length removed) after))
            (funcall range (+ before (length added) after))
            (funcall lines " " (seq-subseq old from head))
            (funcall lines "-" removed)
            (funcall lines "+" added)
            (funcall lines " " (seq-subseq old end (+ end after))))))

(defun ponteggio-sessione--hunks (file hunks)
  "The unified diff of FILE whose HUNKS Claude Code gives, its structuredPatch."
  (concat (format "--- %s\n+++ %s\n" file file)
          (mapconcat (lambda (hunk)
                       (format "@@ -%s,%s +%s,%s @@\n%s"
                               (alist-get 'oldStart hunk) (alist-get 'oldLines hunk)
                               (alist-get 'newStart hunk) (alist-get 'newLines hunk)
                               (mapconcat (lambda (line) (concat line "\n"))
                                          (alist-get 'lines hunk) "")))
                     hunks "")))

(defun ponteggio-sessione--content (content)
  "The text of CONTENT, what a tool call of ACP gave: its parts that are text."
  (mapconcat (lambda (part) (ponteggio-sessione--text (alist-get 'text (alist-get 'content part))))
             (seq-filter (lambda (part) (equal (alist-get 'type part) "content")) content)
             "\n"))

(defun ponteggio-sessione--claude (update)
  "What Claude Code adds to UPDATE, beside the protocol: its _meta, or nil."
  (alist-get 'claudeCode (alist-get '_meta update)))

(defun ponteggio-sessione--helper-p (update)
  "Whether the tool call UPDATE tells of is a helper the agent sent.
Helpers are not of the protocol: Claude Code says which calls are."
  (and (member (alist-get 'toolName (ponteggio-sessione--claude update)) '("Agent" "Task")) t))

(defun ponteggio-sessione--called (update)
  "The event of a tool call that begins, UPDATE: a use, or a helper sent."
  (let ((title (ponteggio-sessione--text (alist-get 'title update)))
        (input (alist-get 'rawInput update)))
    (if (ponteggio-sessione--helper-p update)
        (ponteggio-told-helper (alist-get 'toolCallId update)
                               (or (alist-get 'description input) title))
      (ponteggio-told-use title (if input (json-serialize input) "")))))

(defun ponteggio-sessione--changes (update)
  "The changes a tool call tells, UPDATE: one for each diff, once it is done.
It is done when the call has completed, or Claude Code gives what the tool
answered; before, a diff is what the tool is to do.  Claude Code gives only the
lines around the change as the old text, and its hunks beside it: those."
  (let* ((response (alist-get 'toolResponse (ponteggio-sessione--claude update)))
         (hunks (alist-get 'structuredPatch response)))
    (and (or (equal (alist-get 'status update) "completed") response)
         (seq-map (lambda (diff)
                    (let ((file (alist-get 'path diff)))
                      (ponteggio-told-change
                       file (if (and (vectorp hunks) (> (length hunks) 0))
                                (ponteggio-sessione--hunks file hunks)
                              (ponteggio-sessione--patch diff)))))
                  (seq-filter (lambda (part) (equal (alist-get 'type part) "diff"))
                              (alist-get 'content update))))))

(defun ponteggio-sessione--ended (update)
  "The event of a tool call that has ended, UPDATE, well or not, in a list.
None while it has not: a result, or a helper back."
  (let ((status (alist-get 'status update)))
    (and (member status '("completed" "failed"))
         (let ((ok (equal status "completed"))
               (text (ponteggio-sessione--content (alist-get 'content update))))
           (list (if (ponteggio-sessione--helper-p update)
                     (ponteggio-told-helped (alist-get 'toolCallId update) ok text)
                   (ponteggio-told-result ok text)))))))

(defun ponteggio-sessione--update (update)
  "The events UPDATE says, a session/update of ACP, whoever says them."
  (pcase (alist-get 'sessionUpdate update)
    ("agent_message_chunk"
     (let ((text (alist-get 'text (alist-get 'content update))))
       (and (stringp text) (not (string-empty-p text)) (list (ponteggio-told-reply text)))))
    ("plan"
     (list (ponteggio-told-plan
            (seq-map (lambda (entry)
                       (cons (ponteggio-sessione--text (alist-get 'status entry))
                             (ponteggio-sessione--text (alist-get 'content entry))))
                     (alist-get 'entries update)))))
    ("tool_call" (list (ponteggio-sessione--called update)))
    ("current_mode_update"
     (let ((id (alist-get 'currentModeId update)))
       (and (stringp id) (list (ponteggio-told-mode id)))))
    ("tool_call_update"
     (append (ponteggio-sessione--changes update) (ponteggio-sessione--ended update)))))

(defun ponteggio-sessione-read (message)
  "The events MESSAGE says, a notification or a request of an agent in ACP.
MESSAGE is as the `acp' library reads it.  Of all an agent says only what is an
event is read: what it thinks, what it spends, its commands and the like are
none, and so is what is not well formed.  What a helper does is aside."
  (pcase (sinopia-try
          (lambda ()
            (let-alist message
              (pcase .method
                ("session/update"
                 (let ((events (ponteggio-sessione--update .params.update))
                       (helper (alist-get 'parentToolUseId
                                          (ponteggio-sessione--claude .params.update))))
                   (if (stringp helper)
                       (seq-map (lambda (event) (ponteggio-told-aside helper event)) events)
                     events)))
                ("session/request_permission"
                 (list (ponteggio-told-ask
                        .id (ponteggio-sessione--text .params.toolCall.title) .params)))))))
    (`(ok ,events) events)))

(defun ponteggio-sessione-option (request yes)
  "The option of REQUEST, a request for leave, that says YES or no: its id, or nil.
YES is `always' for leave the agent keeps: what is always is its to say.
Options are told by their kind, since their ids are each agent's own."
  (alist-get 'optionId
             (seq-find (lambda (option)
                         (equal (alist-get 'kind option)
                                (pcase yes
                                  ('always "allow_always") ('nil "reject_once") (_ "allow_once"))))
                       (alist-get 'options request))))

(defun ponteggio-sessione-tells (what)
  "The tags of `ponteggio-told' the agent of WHAT can tell, a session.
Nil for what is no session, or whose agent does not say."
  (pcase (and (eq (car-safe what) 'sessione) (ponteggio-garzone--agent what))
    (`(agent ,_ ,_ ,_ (session ,_ ,tells)) tells)
    ;; A model with Ponteggio's harness tells what the loop tells.
    (`(agent ,_ ,_ ,_ (model . ,_)) '(ready said reply use result note ask answered done))))

;;;; The way in

(defvar-local ponteggio-sessione-pending nil
  "What has begun in this session and not ended: the turn, requests and helpers.")

(defvar-local ponteggio-sessione-modes nil
  "The modes the agent gives this session, as it gives them: each has its id.")

(defvar-local ponteggio-sessione-current-mode nil
  "The id of the mode the agent of this session is in, as it says; nil if unsaid.")

(defvar-local ponteggio-sessione-last nil
  "The event shown last in this session, which the next one is shown after.")

(defvar-local ponteggio-sessione-goals nil
  "The goals of this session, each (TEXT . REACHED).")

(defvar-local ponteggio-sessione-key nil
  "What this session is called among the servers of tools: its own server.")

(defun ponteggio-sessione-text (event before)
  "The text EVENT adds to its session, after BEFORE: what is shown of it.
A change keeps its patch on its text, and what you say is marked: the review
reads there the changes, and where a turn begins."
  (let ((text (ponteggio-sessione-show event before)))
    (pcase event
      ((or `(change ,_ ,patch) `(aside ,_ (change ,_ ,patch)))
       (propertize text 'ponteggio-change patch))
      (`(said ,_) (propertize text 'ponteggio-said t))
      (_ text))))

(defun ponteggio-sessione--keeping-the-end (buffer change)
  "Call CHANGE, which adds to BUFFER, the current one: what was at its end stays.
Point, and any window that shows the end, follow what is added."
  (let ((following (seq-filter (lambda (window) (= (window-point window) (point-max)))
                               (get-buffer-window-list buffer nil t)))
        (at-end (= (point) (point-max))))
    (funcall change)
    (when at-end (goto-char (point-max)))
    (seq-do (lambda (window) (set-window-point window (point-max))) following)))

(defun ponteggio-sessione--advance (event)
  "Move the session one is on by EVENT: its state and what has begun in it.
The buffer tells it, and what is asked, in words."
  (pcase-let* ((before (or ponteggio-buffer-state (ponteggio-state-idle)))
               (`(,after . ,pending)
                (ponteggio-sessione-after (cons before ponteggio-sessione-pending) event)))
    (setq-local ponteggio-sessione-pending pending)
    (setq-local ponteggio-buffer-asks
                (and (assq 'ask pending)
                     (string-trim (ponteggio-sessione--shown (assq 'ask pending)))))
    (ponteggio-state-set (current-buffer) after)))

(defvar-local ponteggio-sessione-first nil
  "What the session is told as soon as it has begun, once; nil for nothing.")

(defvar-local ponteggio-sessione-first-mode nil
  "The mode the agent must be in before it is told the first; nil for any.")

(defun ponteggio-sessione-event (buffer event)
  "Take EVENT, a `ponteggio-told', for the session in BUFFER.
This is where the buffer of a session changes, and only here: its state and what
has begun in it, the id and the modes the agent gives it, its goals, which its
header says, and its text, to which what the event shows is added."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (ponteggio-sessione--advance event)
      (pcase event
        (`(ready ,id ,modes)
         (pcase-let ((`(sessione ,agent ,folder ,_) ponteggio-buffer-what))
           (setq-local ponteggio-buffer-what (ponteggio-what-sessione agent folder id))
           (setq-local ponteggio-sessione-modes modes))
         ;; What it was opened to be told, it is told as soon as it can hear, and in the mode
         ;; it was opened to be in: if it cannot be, it is not told.
         (let ((first ponteggio-sessione-first))
           (setq-local ponteggio-sessione-first nil)
           (ponteggio-sessione--in-mode buffer ponteggio-sessione-first-mode
                                        (lambda ()
                                          (when first
                                            (with-current-buffer buffer
                                              (ponteggio-sessione-say first)))))))
        (`(mode ,id) (setq-local ponteggio-sessione-current-mode id)))
      (setq-local ponteggio-sessione-goals (ponteggio-sessione-goals ponteggio-sessione-goals event))
      (setq-local header-line-format (ponteggio-sessione-goals-line ponteggio-sessione-goals))
      (ponteggio-sessione--keeping-the-end
       buffer
       (lambda ()
         (let ((inhibit-read-only t))
           (sinopia-edit-apply
            (sinopia-edit (point-max) (point-max)
                          (ponteggio-sessione-text event ponteggio-sessione-last))))))
      (setq-local ponteggio-sessione-last event))
    (force-mode-line-update t)))

(defun ponteggio-sessione--client ()
  "The `acp' client of the session one is on, if it is ready; nil if not."
  (when-let* ((process (get-buffer-process (current-buffer))))
    (and (process-get process 'ponteggio-ready) (process-get process 'ponteggio-client))))

(defun ponteggio-sessione--failed (buffer)
  "What to do when a request of the session in BUFFER fails: a note says why."
  (lambda (error)
    (ponteggio-sessione-event
     buffer (ponteggio-told-note (ponteggio-sessione--text (alist-get 'message error))))))

(defun ponteggio-sessione--listen (client buffer)
  "Read what CLIENT tells into events of BUFFER, and answer what it asks.
A request that is not for leave is answered that it is not known here."
  (let ((tell (lambda (event) (ponteggio-sessione-event buffer event))))
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (message) (seq-do tell (ponteggio-sessione-read message))))
    (acp-subscribe-to-requests
     :client client
     :on-request
     (lambda (message)
       (pcase (ponteggio-sessione-read message)
         ('nil (acp-send-response
                :client client
                :response `((:request-id . ,(alist-get 'id message))
                            (:error . ,(acp-make-error :code -32601
                                                       :message "Not known to Ponteggio")))))
         (events (seq-do tell events)))))))

(defun ponteggio-sessione--command (what)
  "The command that starts the agent of WHAT, a session, as a list of strings."
  (pcase-let* ((`(sessione ,agent . ,_) what)
               (`(agent ,_ ,_ ,_ ,session)
                (or (ponteggio-garzone--agent what)
                    (user-error "No agent named %s in `ponteggio-agents'" agent))))
    (pcase session
      (`(session ,command . ,_) command)
      (_ (user-error "The agent %s has no sessions: a garzone has it" agent)))))

(defun ponteggio-sessione--begin (client buffer)
  "Begin with CLIENT the session that BUFFER is: new, or taken up again by its id.
When it has begun, what the agent tells is read, and the session is ready."
  (pcase-let* ((`(sessione ,_ ,folder ,id) (buffer-local-value 'ponteggio-buffer-what buffer))
               (servers (ponteggio-sessione--servers buffer))
               (failed (ponteggio-sessione--failed buffer))
               (begun (lambda (result)
                        (ponteggio-sessione--listen client buffer)
                        (process-put (map-elt client :process) 'ponteggio-ready t)
                        (let ((mode (alist-get 'currentModeId (alist-get 'modes result))))
                          (when (stringp mode)
                            (ponteggio-sessione-event buffer (ponteggio-told-mode mode))))
                        (ponteggio-sessione-event
                         buffer (ponteggio-told-ready
                                 (or id (alist-get 'sessionId result))
                                 (append (alist-get 'availableModes (alist-get 'modes result))
                                         nil))))))
    (acp-send-request
     :client client
     :request (acp-make-initialize-request :protocol-version 1
                                           :client-info '((name . "ponteggio") (version . "0.1.0")))
     :on-failure failed
     :on-success
     (lambda (_)
       (acp-send-request
        :client client
        :request (if id
                     (acp-make-session-load-request :session-id id :cwd folder :mcp-servers servers)
                   (acp-make-session-new-request :cwd folder :mcp-servers servers))
        :on-success begun
        :on-failure failed)))))

(defun ponteggio-sessione--attach (client buffer)
  "Make the process of CLIENT the process of BUFFER: its end is the session's."
  (let* ((process (map-elt client :process))
         (theirs (process-sentinel process)))
    (set-process-buffer process buffer)
    (process-put process 'ponteggio-client client)
    (set-process-sentinel process (lambda (process change)
                                    (funcall theirs process change)
                                    (ponteggio-sessione--sentinel process change)))))

(defun ponteggio-sessione-run (buffer)
  "Start the agent of the session that BUFFER is, in BUFFER, and give BUFFER.
This is where the agent of a session is started.  If the session has an id it
is taken up again, and what was read stays; otherwise it is new, and the agent
gives it its id.  What the agent tells of a session taken up again, the old
turns, is not read twice.  A model with Ponteggio's harness has no agent to
start: its loop is `ponteggio-harness'."
  (if (ponteggio-harness-model (buffer-local-value 'ponteggio-buffer-what buffer))
      (ponteggio-harness-run buffer)
    (ponteggio-sessione--run-agent buffer)))

(defun ponteggio-sessione--run-agent (buffer)
  "Start the agent that speaks ACP of the session BUFFER is; see the caller."
  (with-current-buffer buffer
    (let* ((command (ponteggio-sessione--command ponteggio-buffer-what))
           (client (let ((process-environment
                          (ponteggio-garzone-environment-of default-directory)))
                     (acp-make-client :command (car command) :command-params (cdr command)
                                      :environment-variables ponteggio-garzone-environment))))
      (ponteggio-sessione--begin client buffer)
      (ponteggio-sessione--attach client buffer)
      (setq-local ponteggio-sessione-pending nil)
      (ponteggio-state-set buffer (ponteggio-state-idle))
      buffer)))

(defun ponteggio-sessione--sentinel (process _change)
  "When PROCESS is no more, its session has ended."
  (unless (process-live-p process)
    (ponteggio-sessione-event (process-buffer process) (ponteggio-told-end))))

;;;; The effect

(defvar-keymap ponteggio-sessione-mode-map
  :doc "The keys of a session: RET writes something to say, s says a line; y, a and n
answer a request; m chooses the mode of the agent; d shows the changes of the
turn; o sets a goal; C-c C-c stops the turn."
  "RET" #'ponteggio-sessione-write
  "s" #'ponteggio-sessione-say
  "y" #'ponteggio-sessione-yes
  "n" #'ponteggio-sessione-no
  "a" #'ponteggio-sessione-always
  "m" #'ponteggio-sessione-set-mode
  "d" #'ponteggio-sessione-review
  "o" #'ponteggio-sessione-goal
  "C-c C-c" #'ponteggio-sessione-stop)

(define-derived-mode ponteggio-sessione-mode special-mode "Sessione"
  "The mode of a session: what the agent and you have said, to read.
One does not write in it: its keys are commands.

\\{ponteggio-sessione-mode-map}"
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

(defun ponteggio-sessione-open (name what &optional first mode)
  "Open WHAT, a session, in a buffer named NAME, and give the buffer.
The buffer says what it is, as `ponteggio-pontata-read' reads it.  FIRST, if
given, is said as soon as the session has begun, and in MODE, if given: if the
agent cannot be in it, FIRST is not said."
  (pcase-let* ((`(sessione ,_ ,directory ,_) what)
               (buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      ;; Its directory before its mode: what turns on with the mode is of that directory.
      (setq-local default-directory (file-name-as-directory directory))
      (ponteggio-sessione-mode)
      (ponteggio-pontata-mark what)
      (setq-local ponteggio-sessione-first first)
      (setq-local ponteggio-sessione-first-mode mode)
      (setq-local ponteggio-sessione-key (format "ponteggio-%x" (random most-positive-fixnum)))
      (add-hook 'kill-buffer-hook
                (lambda () (ignore-errors (mcp-server-lib-unregister-server ponteggio-sessione-key)))
                nil t))
    (condition-case failure
        (ponteggio-sessione-run buffer)
      (error (kill-buffer buffer)
             (signal (car failure) (cdr failure))))))

(defvar-local ponteggio-sessione-to nil
  "The buffer of the session what one writes here is said to.")

(defvar-keymap ponteggio-sessione-write-mode-map
  :doc "The keys of what one writes to a session: C-c C-c says it, C-c C-k leaves it."
  "C-c C-c" #'ponteggio-sessione-send
  "C-c C-k" #'ponteggio-sessione-leave)

(define-derived-mode ponteggio-sessione-write-mode text-mode "Scrivi"
  "The mode of what one writes to a session, as many lines as one wants.
\\[ponteggio-sessione-send] says it, \\[ponteggio-sessione-leave] leaves it."
  (setq-local header-line-format
              (substitute-command-keys
               "\\<ponteggio-sessione-write-mode-map>\\[ponteggio-sessione-send] says it, \\[ponteggio-sessione-leave] leaves it")))

(defun ponteggio-sessione-write ()
  "Write what to say to the session one is on, in a buffer of its own.
It is shown where Emacs shows what a command makes, as the message of a commit
is: Ponteggio says nothing of where.  Said or left, it goes, and what was
there is there again.  What was written and not said is still there."
  (interactive nil ponteggio-sessione-mode)
  (let ((session (current-buffer))
        (buffer (get-buffer-create (format "*say: %s*" (buffer-name)))))
    (with-current-buffer buffer
      (unless (derived-mode-p 'ponteggio-sessione-write-mode) (ponteggio-sessione-write-mode))
      (setq-local ponteggio-sessione-to session))
    (pop-to-buffer buffer)))

(defun ponteggio-sessione-send ()
  "Say what is written here to its session, and close it.
If it cannot be said, it stays, so that nothing written is lost."
  (interactive nil ponteggio-sessione-write-mode)
  (let ((text (string-trim (buffer-string)))
        (session ponteggio-sessione-to))
    (unless (buffer-live-p session) (user-error "The session is no more"))
    (with-current-buffer session (ponteggio-sessione-say text))
    (ponteggio-sessione-leave)))

(defun ponteggio-sessione-leave ()
  "Close what one writes here, unsaid."
  (interactive nil ponteggio-sessione-write-mode)
  (quit-window t))

(defun ponteggio-sessione-say (text)
  "Say TEXT to the agent of the session one is on."
  (interactive (list (read-string "Say: ")) ponteggio-sessione-mode)
  (let ((buffer (current-buffer))
        (client (ponteggio-sessione--client)))
    (cond
     ((and (ponteggio-harness-model ponteggio-buffer-what) (string-blank-p text))
      (user-error "Nothing to say"))
     ((ponteggio-harness-model ponteggio-buffer-what) (ponteggio-harness-say buffer text))
     ((not (get-buffer-process buffer))
      (user-error "No agent runs here: `ponteggio-garzone-again' starts it again"))
     ((not client) (user-error "The session has not begun yet"))
     ((string-blank-p text) (user-error "Nothing to say"))
     ;; A turn at a time: what one said in a turn would end it twice.
     ((assq 'said ponteggio-sessione-pending)
      (user-error "The agent is in a turn: wait for it, or C-c C-c stops it"))
     (t
      (let ((done (lambda (ok) (ponteggio-sessione-event buffer (ponteggio-told-done ok)))))
        (acp-send-request
         :client client
         :request (acp-make-session-prompt-request
                   :session-id (nth 3 ponteggio-buffer-what)
                   :prompt (vector `((type . "text") (text . ,text))))
         ;; A turn you stopped has not failed: it has ended as you wanted.
         :on-success (lambda (result)
                       (funcall done (and (member (alist-get 'stopReason result) '("end_turn" "cancelled")) t)))
         :on-failure (lambda (error)
                       (funcall (ponteggio-sessione--failed buffer) error)
                       (funcall done nil))))
      (ponteggio-sessione-event buffer (ponteggio-told-said text))))))

(defun ponteggio-sessione--answer (yes)
  "Answer the first thing the agent of the session one is on asks: YES, or no.
YES is `always' for leave the agent keeps, if it gives that."
  (if (ponteggio-harness-model ponteggio-buffer-what)
      (ponteggio-harness-answer (current-buffer) yes)
    (ponteggio-sessione--answer-agent yes)))

(defun ponteggio-sessione--answer-agent (yes)
  "Answer the agent that speaks ACP of the session one is on: YES, or no."
  (pcase (list (ponteggio-sessione--client)
               (seq-find (lambda (begun) (eq (car begun) 'ask)) ponteggio-sessione-pending))
    (`(,(and client (pred identity)) (ask ,id ,_ ,request))
     (let ((option (ponteggio-sessione-option request yes)))
       (when (and (eq yes 'always) (not option))
         (user-error "The agent gives no leave for always here: y, or n"))
       (acp-send-response
        :client client
        :response (if option
                      (acp-make-session-request-permission-response :request-id id :option-id option)
                    (acp-make-session-request-permission-response :request-id id :cancelled t))))
     (ponteggio-sessione-event (current-buffer) (ponteggio-told-answered id yes)))
    (_ (user-error "Nothing is asked here"))))

(defun ponteggio-sessione-changes (buffer &optional all)
  "The patches of the changes the session in BUFFER tells, in order.
Of its last turn, from the last thing one said; with ALL, of the whole session."
  (with-current-buffer buffer
    (save-excursion
      (goto-char (point-max))
      ;; By the mark, not by a line that begins with "> ": a reply can quote so.
      (let ((start (or (and (not all)
                            (previous-single-property-change (point) 'ponteggio-said))
                       (point-min))))
        (named-let collect ((at start) (found nil))
          (if (>= at (point-max))
              (reverse found)
            (collect (next-single-property-change at 'ponteggio-change nil (point-max))
                     (if-let* ((patch (get-text-property at 'ponteggio-change)))
                         (cons patch found)
                       found))))))))

(defun ponteggio-sessione-review (&optional all)
  "Show the changes of the last turn of the session one is on, as a diff.
With a prefix argument, ALL: those of the whole session.  The diff is in
`diff-mode': one moves among the files and goes to them as in any diff.  It is
shown where Emacs shows what a command makes: Ponteggio says nothing of where."
  (interactive "P" ponteggio-sessione-mode)
  (pcase (ponteggio-sessione-changes (current-buffer) all)
    ('nil (user-error "No change in %s" (if all "this session" "the last turn")))
    (patches
     (let ((directory default-directory)
           (review (get-buffer-create (format "*review: %s*" (buffer-name)))))
       (with-current-buffer review
         (let ((inhibit-read-only t))
           (erase-buffer)
           (insert (apply #'concat patches)))
         (diff-mode)
         (setq-local default-directory directory)
         (read-only-mode 1)
         (goto-char (point-min)))
       (pop-to-buffer review)))))

(defun ponteggio-sessione-goal (text)
  "Set TEXT as a goal of the session one is on.
The header says the goals, and the agent reads them, and says when one is
reached, with the tools it is given: goals and goal-reached."
  (interactive (list (read-string "Goal: ")) ponteggio-sessione-mode)
  (when (string-blank-p text) (user-error "No goal"))
  (ponteggio-sessione-event (current-buffer) (ponteggio-told-goal (string-trim text))))

(defun ponteggio-sessione-goals-text (goals)
  "GOALS as the agent reads them: a line each, its number, reached or not, what."
  (if goals
      (mapconcat (pcase-lambda (`(,n ,text . ,reached))
                   (format "%d %s %s" n (if reached "[x]" "[ ]") text))
                 (seq-mapn #'cons (number-sequence 1 (length goals)) goals)
                 "\n")
    "No goals are set."))

(defun ponteggio-sessione-reach (buffer number)
  "Say that the goal NUMBER of the session in BUFFER is reached: (ok TEXT).
NUMBER is what the agent gives, a string or a number, and it may be anything:
(err TEXT) if it names no goal."
  (let ((n (if (stringp number) (string-to-number number) number)))
    (pcase (and (natnump n) (> n 0)
                (nth (1- n) (buffer-local-value 'ponteggio-sessione-goals buffer)))
      ('nil (sinopia-err (format "No goal %s: the tool goals gives those there are" number)))
      (`(,text . ,_)
       (ponteggio-sessione-event buffer (ponteggio-told-reached text))
       (sinopia-ok (format "Goal %s is reached: %s" number text))))))

(defun ponteggio-sessione--tools (buffer)
  "The tools of the session in BUFFER, for its server: of its agents and its goals."
  ;; `mcp-server-lib' calls a tool by its symbol: a symbol of this session's own, not interned,
  ;; whose function knows BUFFER, and which goes with the server.
  (let ((goals (make-symbol "ponteggio-sessione-goals"))
        (reached (make-symbol "ponteggio-sessione-goal-reached")))
    (fset goals (lambda ()
                  "The goals the user set for this session, a line each."
                  (ponteggio-sessione-goals-text
                   (buffer-local-value 'ponteggio-sessione-goals buffer))))
    (fset reached (lambda (number)
                    "Say that the goal NUMBER is reached.

MCP Parameters:
  number - the number of the goal, as goals gives it"
                    (pcase (ponteggio-sessione-reach buffer number)
                      (`(ok ,text) text)
                      (`(err ,text) (mcp-server-lib-tool-throw text)))))
    (append
     (ponteggio-strumenti-tools buffer)
     (list (list goals :id "goals" :read-only t
                 :description "The goals the user set for this session: number, reached or not, what")
           (list reached :id "goal-reached"
                 :description "Say that a goal of the user is reached, when the work has reached it")))))

(defun ponteggio-sessione--servers (buffer)
  "The servers of tools the session in BUFFER is given: its own, with its tools."
  (ponteggio-strumenti-servers (buffer-local-value 'ponteggio-sessione-key buffer)
                               (ponteggio-sessione--tools buffer)))

(defun ponteggio-sessione-stop ()
  "Stop the turn of the agent of the session one is on.
What it asks is answered that the turn is stopped; the agent ends the turn, and
says so."
  (interactive nil ponteggio-sessione-mode)
  (if (ponteggio-harness-model ponteggio-buffer-what)
      (ponteggio-harness-stop (current-buffer))
    (ponteggio-sessione--stop-agent)))

(defun ponteggio-sessione--stop-agent ()
  "Stop the turn of the agent that speaks ACP of the session one is on."
  (let ((client (ponteggio-sessione--client))
        (buffer (current-buffer)))
    (unless (and client (memq (car ponteggio-buffer-state) '(working waiting)))
      (user-error "No turn to stop here"))
    (acp-send-notification
     :client client
     :notification (acp-make-session-cancel-notification :session-id (nth 3 ponteggio-buffer-what)))
    (seq-do (pcase-lambda (`(ask ,id . ,_))
              (acp-send-response
               :client client
               :response (acp-make-session-request-permission-response :request-id id :cancelled t))
              (ponteggio-sessione-event buffer (ponteggio-told-answered id nil)))
            (seq-filter (lambda (begun) (eq (car begun) 'ask)) ponteggio-sessione-pending))
    (ponteggio-sessione-event buffer (ponteggio-told-note "you stopped the turn"))))

(defun ponteggio-sessione-set-mode (id)
  "Put the agent of the session one is on in its mode ID, one of those it gives.
The mode says what the agent does without asking leave: in some it asks for all
that changes the world, in others for nothing."
  (interactive
   (list (completing-read "Mode: "
                          (seq-map (lambda (mode) (alist-get 'id mode))
                                   (or ponteggio-sessione-modes
                                       (user-error "The agent gives no modes here")))
                          nil t))
   ponteggio-sessione-mode)
  (unless (ponteggio-sessione--client)
    (user-error "The session has not begun yet"))
  (ponteggio-sessione--in-mode (current-buffer) id (lambda () (message "The mode is %s" id))))

(defun ponteggio-sessione--in-mode (buffer id then)
  "Have the agent of the session in BUFFER in its mode ID, and then call THEN.
A nil ID is the mode it is in.  If the agent cannot be in ID, or puts itself
in another, THEN is not called, and a note says why."
  (let ((before (buffer-local-value 'ponteggio-sessione-current-mode buffer)))
    (if (or (null id) (equal id before))
        (funcall then)
      (acp-send-request
       :client (with-current-buffer buffer (ponteggio-sessione--client))
       :request (acp-make-session-set-mode-request
                 :session-id (nth 3 (buffer-local-value 'ponteggio-buffer-what buffer))
                 :mode-id id)
       :on-success
       (lambda (_)
         (when (buffer-live-p buffer)
           ;; An agent may take another mode than ID, as Claude's adapter takes acceptEdits
           ;; for auto on a model without it: it says so before it answers.
           (pcase (buffer-local-value 'ponteggio-sessione-current-mode buffer)
             ((pred (equal id)) (funcall then))
             ((pred (equal before)) (ponteggio-sessione-event buffer (ponteggio-told-mode id))
              (funcall then))
             (other (ponteggio-sessione-event
                     buffer (ponteggio-told-note (format "the agent took %s, not %s" other id)))))))
       :on-failure (ponteggio-sessione--failed buffer)))))

(defun ponteggio-sessione-yes ()
  "Give the agent of the session one is on the leave it asks, for this once."
  (interactive nil ponteggio-sessione-mode)
  (ponteggio-sessione--answer t))

(defun ponteggio-sessione-always ()
  "Give the agent of the session one is on the leave it asks, for always.
How long always is, and for what, is the agent's: Claude Code keeps it for the
session."
  (interactive nil ponteggio-sessione-mode)
  (ponteggio-sessione--answer 'always))

(defun ponteggio-sessione-no ()
  "Deny the agent of the session one is on the leave it asks."
  (interactive nil ponteggio-sessione-mode)
  (ponteggio-sessione--answer nil))

(defun ponteggio-sessione-start (directory &optional agent first mode)
  "Open a session in DIRECTORY with AGENT, and give its buffer; show it nowhere.
AGENT is a name of `ponteggio-agents', and `ponteggio-garzone-agent' when it is
not said.  FIRST, if given, is said to the agent as soon as the session has
begun, as one would write it, and in the mode MODE, if given."
  (let* ((directory (expand-file-name directory))
         (agent (or agent ponteggio-garzone-agent))
         (name (format "%s: %s" agent (file-name-nondirectory (directory-file-name directory))))
         (what (ponteggio-what-sessione agent directory nil)))
    (ponteggio-sessione-open name what first mode)))

;;;###autoload
(defun ponteggio-sessione (directory &optional agent)
  "Open a session in DIRECTORY: AGENT without its terminal; go to it.
AGENT is a name of `ponteggio-agents', and `ponteggio-garzone-agent' when it is
not said.  Interactively it asks where, and the project one is in is proposed;
with a prefix argument it asks which agent too."
  (interactive
   (list (read-directory-name "Session in: "
                              (if-let* ((project (project-current))) (project-root project)))
         (and current-prefix-arg
              (intern (completing-read "Agent: " (seq-map #'car ponteggio-agents) nil t)))))
  (ponteggio-go (ponteggio-sessione-start directory agent)))

(keymap-set ponteggio-command-map "S" #'ponteggio-sessione)

(provide 'ponteggio-sessione)
;;; ponteggio-sessione.el ends here
