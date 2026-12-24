;;; ponteggio-acp.el --- The channel of an agent that speaks ACP  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0") (acp "0.18") (mcp-server-lib "0.4"))

;;; Commentary:
;; The agent of a session is run, not replaced: the turn, the tools and the model are its own.
;; It is spoken to in ACP, the Agent Client Protocol, which agents speak to the editors that
;; host them: Qwen Code with --acp, Claude Code through claude-agent-acp, and others.  The
;; protocol is the `acp' library's; what an agent tells in it is read here into the events of a
;; session, `ponteggio-told', by `ponteggio-acp-read', and from there it is values.
;;
;; When it begins the agent is given the tools of `ponteggio-strumenti', and those of the goals.
;; shortcut: of what the agent asks its host only leave is read; another request is answered
;; that it is not known here, and the agent goes on without it.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'acp)
(require 'sinopia-sum)
(require 'ponteggio-pontata)
(require 'ponteggio-garzone)
(require 'ponteggio-sessione)
(require 'ponteggio-strumenti)

;;;; What an agent says

(defun ponteggio-acp--text (value)
  "VALUE if it is a string, and the empty string if it is not."
  (if (stringp value) value ""))

(defun ponteggio-acp--lines (text)
  "The lines of TEXT, or none if it is no string, or empty."
  (and (stringp text) (not (string-empty-p text))
       (split-string (string-remove-suffix "\n" text) "\n")))

(defun ponteggio-acp--ends-p (text)
  "Whether TEXT ends with a newline, or has no line to end."
  (or (not (stringp text)) (string-empty-p text) (string-suffix-p "\n" text)))

(defun ponteggio-acp--common (one two)
  "How many lines ONE and TWO, lists of lines, have the same from their start."
  (named-let count ((one one) (two two) (same 0))
    (if (and one two (equal (car one) (car two)))
        (count (cdr one) (cdr two) (1+ same))
      same)))

(defun ponteggio-acp-patch (diff)
  "DIFF, what ACP says of a file that changes, as a unified diff.
DIFF has the path, the old text, if the file was there, and the new.  The diff
is a hunk: the lines that changed, and three lines around them.  If only one of
the two ends with a newline, that is a change too: the last line of the other
says that it has none, as in every unified diff."
  ;; shortcut: one hunk, however far apart the changes are; a hunk each when they are far.
  ;; And if an agent gives a piece of the file, not all of it, lines count from the piece.
  (let* ((file (alist-get 'path diff))
         (old-text (alist-get 'oldText diff))
         (new-text (alist-get 'newText diff))
         ;; If neither has it nothing is said: a piece of a file has no newline either.
         (alike (or (null (ponteggio-acp--lines old-text))
                    (eq (ponteggio-acp--ends-p old-text) (ponteggio-acp--ends-p new-text))))
         (lines-of (lambda (text)
                     (let ((lines (ponteggio-acp--lines text)))
                       (if (or alike (ponteggio-acp--ends-p text))
                           lines
                         (append (butlast lines)
                                 (list (concat (car (last lines)) "\n\\ No newline at end of file")))))))
         (old (funcall lines-of old-text))
         (new (funcall lines-of new-text))
         (head (ponteggio-acp--common old new))
         (tail (min (ponteggio-acp--common (reverse old) (reverse new))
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

(defun ponteggio-acp--hunks (file hunks)
  "The unified diff of FILE whose HUNKS Claude Code gives, its structuredPatch."
  (concat (format "--- %s\n+++ %s\n" file file)
          (mapconcat (lambda (hunk)
                       (format "@@ -%s,%s +%s,%s @@\n%s"
                               (alist-get 'oldStart hunk) (alist-get 'oldLines hunk)
                               (alist-get 'newStart hunk) (alist-get 'newLines hunk)
                               (mapconcat (lambda (line) (concat line "\n"))
                                          (alist-get 'lines hunk) "")))
                     hunks "")))

(defun ponteggio-acp--content (content)
  "The text of CONTENT, what a tool call of ACP gave: its parts that are text."
  (mapconcat (lambda (part) (ponteggio-acp--text (alist-get 'text (alist-get 'content part))))
             (seq-filter (lambda (part) (equal (alist-get 'type part) "content")) content)
             "\n"))

(defun ponteggio-acp--claude (update)
  "What Claude Code adds to UPDATE, beside the protocol: its _meta, or nil."
  (alist-get 'claudeCode (alist-get '_meta update)))

(defun ponteggio-acp--helper-p (update)
  "Whether the tool call UPDATE tells of is a helper the agent sent.
Helpers are not of the protocol: Claude Code says which calls are."
  (and (member (alist-get 'toolName (ponteggio-acp--claude update)) '("Agent" "Task")) t))

(defun ponteggio-acp--called (update)
  "The event of a tool call that begins, UPDATE: a use, or a helper sent."
  (let ((title (ponteggio-acp--text (alist-get 'title update)))
        (input (alist-get 'rawInput update)))
    (if (ponteggio-acp--helper-p update)
        (ponteggio-told-helper (alist-get 'toolCallId update)
                               (or (alist-get 'description input) title))
      (ponteggio-told-use title (if input (json-serialize input) "")))))

(defun ponteggio-acp--changes (update)
  "The changes a tool call tells, UPDATE: one for each diff, once it is done.
It is done when the call has completed, or Claude Code gives what the tool
answered; before, a diff is what the tool is to do.  Claude Code gives a diff
for each place of the file that changed, with only the lines around it as the
old text, and beside them the hunks of all: then those are the one change."
  (let* ((response (alist-get 'toolResponse (ponteggio-acp--claude update)))
         (hunks (alist-get 'structuredPatch response))
         (diffs (seq-filter (lambda (part) (equal (alist-get 'type part) "diff"))
                            (alist-get 'content update))))
    (cond ((not (or (equal (alist-get 'status update) "completed") response)) nil)
          ((and diffs (vectorp hunks) (> (length hunks) 0))
           (let ((file (alist-get 'path (car diffs))))
             (list (ponteggio-told-change file (ponteggio-acp--hunks file hunks)))))
          (t (seq-map (lambda (diff)
                        (ponteggio-told-change (alist-get 'path diff) (ponteggio-acp-patch diff)))
                      diffs)))))

(defun ponteggio-acp--ended (update)
  "The event of a tool call that has ended, UPDATE, well or not, in a list.
None while it has not: a result, or a helper back."
  (let ((status (alist-get 'status update)))
    (and (member status '("completed" "failed"))
         (let ((ok (equal status "completed"))
               (text (ponteggio-acp--content (alist-get 'content update))))
           (list (if (ponteggio-acp--helper-p update)
                     (ponteggio-told-helped (alist-get 'toolCallId update) ok text)
                   (ponteggio-told-result ok text)))))))

(defun ponteggio-acp--update (update)
  "The events UPDATE says, a session/update of ACP, whoever says them."
  (pcase (alist-get 'sessionUpdate update)
    ("agent_message_chunk"
     (let ((text (alist-get 'text (alist-get 'content update))))
       (and (stringp text) (not (string-empty-p text)) (list (ponteggio-told-reply text)))))
    ("plan"
     (list (ponteggio-told-plan
            (seq-map (lambda (entry)
                       (cons (ponteggio-acp--text (alist-get 'status entry))
                             (ponteggio-acp--text (alist-get 'content entry))))
                     (alist-get 'entries update)))))
    ("tool_call" (list (ponteggio-acp--called update)))
    ("current_mode_update"
     (let ((id (alist-get 'currentModeId update)))
       (and (stringp id) (list (ponteggio-told-mode id)))))
    ("tool_call_update"
     (append (ponteggio-acp--changes update) (ponteggio-acp--ended update)))))

(defun ponteggio-acp-read (message)
  "The events MESSAGE says, a notification or a request of an agent in ACP.
MESSAGE is as the `acp' library reads it.  Of all an agent says only what is an
event is read: what it thinks, what it spends, its commands and the like are
none, and so is what is not well formed.  What a helper does is aside."
  (pcase (sinopia-try
          (lambda ()
            (let-alist message
              (pcase .method
                ("session/update"
                 (let ((events (ponteggio-acp--update .params.update))
                       (helper (alist-get 'parentToolUseId
                                          (ponteggio-acp--claude .params.update))))
                   (if (stringp helper)
                       (seq-map (lambda (event) (ponteggio-told-aside helper event)) events)
                     events)))
                ("session/request_permission"
                 (list (ponteggio-told-ask
                        .id (ponteggio-acp--text .params.toolCall.title) .params)))))))
    (`(ok ,events) events)))

;;;; The way in

(defvar-local ponteggio-acp-key nil
  "What this session is called among the servers of tools: its own server.")

(defun ponteggio-acp--client ()
  "The `acp' client of the session one is on, if it is ready; nil if not."
  (when-let* ((process (get-buffer-process (current-buffer))))
    (and (process-get process 'ponteggio-ready) (process-get process 'ponteggio-client))))

(defun ponteggio-acp--tell (token event)
  "Tell EVENT of the session TOKEN started; if that is past, nobody hears.
What a process told is read a little at a time, and what was asked of it fails
when it ends: both can come when another has taken its place in the buffer."
  (ponteggio-sessione-event (ponteggio-garzone-of-token token) event))

(defun ponteggio-acp--failed (token)
  "What to do when a request of the session TOKEN started fails: a note says why."
  (lambda (error)
    (ponteggio-acp--tell
     token (ponteggio-told-note (ponteggio-acp--text (alist-get 'message error))))))

(defun ponteggio-acp--listen (client token)
  "Read what CLIENT tells into events of what TOKEN started; answer what it asks.
A request that is not for leave is answered that it is not known here."
  (let ((tell (lambda (event) (ponteggio-acp--tell token event))))
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (message) (seq-do tell (ponteggio-acp-read message))))
    (acp-subscribe-to-requests
     :client client
     :on-request
     (lambda (message)
       (pcase (ponteggio-acp-read message)
         ('nil (acp-send-response
                :client client
                :response `((:request-id . ,(alist-get 'id message))
                            (:error . ,(acp-make-error :code -32601
                                                       :message "Not known to Ponteggio")))))
         (events (seq-do tell events)))))))

(defun ponteggio-acp--tools (buffer)
  "The tools of the session in BUFFER, for its server: of its agents and its goals."
  ;; `mcp-server-lib' calls a tool by its symbol: a symbol of this session's own, not interned,
  ;; whose function knows BUFFER, and which goes with the server.
  (let ((goals (make-symbol "ponteggio-sessione-goals"))
        (reached (make-symbol "ponteggio-sessione-goal-reached")))
    (fset goals (lambda ()
                  "The goals the user set for this session, a line each."
                  (ponteggio-sessione-goals-text
                   (ponteggio-known 'goals buffer))))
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

(defun ponteggio-acp--servers (buffer)
  "The servers of tools the session in BUFFER is given: its own, with its tools."
  (ponteggio-strumenti-servers (buffer-local-value 'ponteggio-acp-key buffer)
                               (ponteggio-acp--tools buffer)))

(defun ponteggio-acp--begin (client buffer)
  "Begin with CLIENT the session that BUFFER is: new, or taken up again by its id.
When it has begun, what the agent tells is read, and the session is ready."
  (pcase-let* ((folder (ponteggio-folder-of buffer))
               (id (ponteggio-conversation buffer))
               (token (buffer-local-value 'ponteggio-garzone-token buffer))
               (servers (ponteggio-acp--servers buffer))
               (failed (ponteggio-acp--failed token))
               (begun (lambda (result)
                        (ponteggio-acp--listen client token)
                        (process-put (map-elt client :process) 'ponteggio-ready t)
                        (let ((mode (alist-get 'currentModeId (alist-get 'modes result))))
                          (when (stringp mode)
                            (ponteggio-acp--tell token (ponteggio-told-mode mode))))
                        ;; What it answered can be read when it has ended already: then it is gone.
                        (when (process-live-p (map-elt client :process))
                          (ponteggio-acp--tell
                           token (ponteggio-told-ready
                                  (or id (alist-get 'sessionId result))
                                  (append (alist-get 'availableModes (alist-get 'modes result))
                                          nil)))))))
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

(defun ponteggio-acp--attach (client buffer)
  "Make the process of CLIENT the process of BUFFER: its end is the session's."
  (let* ((process (map-elt client :process))
         (token (buffer-local-value 'ponteggio-garzone-token buffer))
         (theirs (process-sentinel process)))
    (set-process-buffer process buffer)
    (process-put process 'ponteggio-client client)
    (set-process-sentinel process (lambda (process change)
                                    (funcall theirs process change)
                                    (unless (process-live-p process)
                                      (ponteggio-acp--tell token (ponteggio-told-end)))))))

;;;; The effect

(cl-defmethod ponteggio-canale-tells ((channel (head session)))
  "What the agent of CHANNEL can tell, as `ponteggio-session' has it."
  (nth 2 channel))

(cl-defmethod ponteggio-canale-run ((channel (head session)) buffer)
  "Start in BUFFER the agent CHANNEL has the command of.
What it tells of a session taken up again, the old turns, is not read twice."
  (with-current-buffer buffer
    (unless ponteggio-acp-key
      (setq-local ponteggio-acp-key (format "ponteggio-%x" (random most-positive-fixnum)))
      (add-hook 'kill-buffer-hook
                (lambda () (ignore-errors (mcp-server-lib-unregister-server ponteggio-acp-key)))
                nil t))
    ;; `acp' starts the program at the first request, and not as the client is made.
    (pcase-let* ((`(,program . ,arguments) (nth 1 channel))
                 (process-environment
                  (ponteggio-garzone-environment-of (ponteggio-space-of buffer)))
                 (client (acp-make-client :command program :command-params arguments
                                          :environment-variables ponteggio-garzone-environment)))
      (ponteggio-acp--begin client buffer)
      (ponteggio-acp--attach client buffer)
      (ponteggio-state-begin buffer))))

(cl-defmethod ponteggio-canale-say ((_channel (head session)) buffer text)
  "Say TEXT to the agent of the session in BUFFER: a turn begins."
  (with-current-buffer buffer
    (unless (get-buffer-process buffer)
      (user-error "No agent runs here: `ponteggio-garzone-again' starts it again"))
    (let* ((token ponteggio-garzone-token)
           (done (lambda (ok) (ponteggio-acp--tell token (ponteggio-told-done ok)))))
      (acp-send-request
       :client (or (ponteggio-acp--client) (user-error "The session has not begun yet"))
       :request (acp-make-session-prompt-request
                 :session-id (ponteggio-conversation (current-buffer))
                 :prompt (vector `((type . "text") (text . ,text))))
       ;; A turn you stopped has not failed: it has ended as you wanted.
       :on-success (lambda (result)
                     (funcall done (and (member (alist-get 'stopReason result)
                                                '("end_turn" "cancelled"))
                                        t)))
       :on-failure (lambda (error)
                     (funcall (ponteggio-acp--failed token) error)
                     (funcall done nil))))
    (ponteggio-sessione-event buffer (ponteggio-told-said text))))

(cl-defmethod ponteggio-canale-answer ((_channel (head session)) buffer ask yes)
  "Answer the agent of the session in BUFFER on ASK: YES, or no."
  (pcase-let* ((`(ask ,id ,_ ,request) ask)
               (option (ponteggio-sessione-option request yes)))
    (when (and (eq yes 'always) (not option))
      (user-error "The agent gives no leave for always here: y, or n"))
    (acp-send-response
     :client (with-current-buffer buffer (ponteggio-acp--client))
     :response (if option
                   (acp-make-session-request-permission-response :request-id id :option-id option)
                 (acp-make-session-request-permission-response :request-id id :cancelled t)))
    (ponteggio-sessione-event buffer (ponteggio-told-answered id yes))))

(cl-defmethod ponteggio-canale-stop ((_channel (head session)) buffer)
  "Stop the turn of the agent of the session in BUFFER, and what it asks."
  (with-current-buffer buffer
    (let ((client (ponteggio-acp--client)))
      (acp-send-notification
       :client client
       :notification (acp-make-session-cancel-notification
                      :session-id (ponteggio-conversation (current-buffer))))
      (seq-do (pcase-lambda (`(ask ,id . ,_))
                (acp-send-response
                 :client client
                 :response (acp-make-session-request-permission-response :request-id id :cancelled t))
                (ponteggio-sessione-event buffer (ponteggio-told-answered id nil)))
              (seq-filter (lambda (begun) (eq (car begun) 'ask)) ponteggio-buffer-pending))
      (ponteggio-sessione-event buffer (ponteggio-told-note "you stopped the turn")))))

(cl-defmethod ponteggio-canale-mode ((_channel (head session)) buffer id then)
  "Ask the agent of the session in BUFFER to be in its mode ID; then THEN.
If it puts itself in another, THEN is not called."
  (let ((token (buffer-local-value 'ponteggio-garzone-token buffer))
        (before (ponteggio-known 'mode buffer)))
    (acp-send-request
     :client (or (with-current-buffer buffer (ponteggio-acp--client))
                 (user-error "The session has not begun yet"))
     :request (acp-make-session-set-mode-request
               :session-id (ponteggio-conversation buffer)
               :mode-id id)
     :on-success
     (lambda (_)
       ;; Asked of an agent that is past, it says nothing of the one that runs now.
       (when (ponteggio-garzone-of-token token)
         ;; An agent may take another mode than ID, as Claude's adapter takes acceptEdits
         ;; for auto on a model without it: it says so before it answers.
         (pcase (ponteggio-known 'mode buffer)
           ((pred (equal id)) (funcall then))
           ((pred (equal before)) (ponteggio-sessione-event buffer (ponteggio-told-mode id))
            (funcall then))
           (other (ponteggio-sessione-event
                   buffer (ponteggio-told-note (format "the agent took %s, not %s" other id)))))))
     :on-failure (ponteggio-acp--failed token))))

(provide 'ponteggio-acp)
;;; ponteggio-acp.el ends here
