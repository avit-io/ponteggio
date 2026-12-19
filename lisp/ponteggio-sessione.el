;;; ponteggio-sessione.el --- A session in a tile: events instead of a terminal  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A garzone is a terminal: what one sees there is drawn by the agent, and Emacs does not know
;; what it says.  A session is the same agent without its terminal.  It tells what happens a
;; line at a time, and takes what one says a line at a time; the buffer is Emacs's, and what is
;; in it is text one can search and move in.
;;
;; The agent is still run, not replaced: the turn, the tools and the model are its own.  How it
;; is started, how a line of its is read and how a message is written for it are handles of
;; the agent, the SESSION of `ponteggio-agent'.  From there it is values.  A line is read into
;; events, a sum, `ponteggio-told'.  What one reads of an event is a string,
;; `ponteggio-sessione-show', and the buffer is the events shown one after the other: nothing
;; else is kept.  The state after an event is `ponteggio-sessione-step', and it is the state of
;; any tile, so the line and `ponteggio-next' know nothing of sessions.
;; `ponteggio-sessione-event' is the only place where the tile of a session changes.
;;
;; A session says which one it is: its id is chosen here, when it is opened, so that what the
;; tile is says how to take it up again.
;;
;; Leave is asked in the tile.  What the agent may not do by its own rules it asks, and the
;; request is an event like the others: the session waits for you, the line says so, and y or
;; n is the answer, a line written back.  What needs leave is the agent's to say, by its rules
;; and its settings: Ponteggio asks you what it is asked, and decides nothing.
;; shortcut: an answer is yes or no, for that one use; "always", and rules of Ponteggio's own
;; (what only reads passes, what changes the world waits), when one is tired of answering.
;; shortcut: of what the agent asks its host only leave to use a tool is read; another
;; request is not answered, and the agent may wait for it.
;; shortcut: a turn cannot be stopped but by killing the process, and one says a line read in
;; the minibuffer; an interrupt and a place to write in the buffer when they are missed.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-edit)
(require 'ponteggio-pontata)
(require 'ponteggio-garzone)

(declare-function project-root "project")

;;;; Events

;; What happens in a session.  Ready: the agent has started, and ID is the session it says.
;; Said: a message of yours.  Reply: text of the agent.  Use: it uses TOOL, and INPUT is what
;; it gives it, as JSON.  Result: what a tool gave, TEXT, and whether it went well.  Denied: it
;; was not given leave to use TOOL.  Note: a line of the agent that is not an event, such as an
;; error it prints.  Ask: it asks leave to use TOOL with INPUT, and ID is what the answer says.
;; Answered: your answer to the request ID, yes or no.  Done: the turn has ended, well or not.
;; End: the process is no more.  Change: FILE was changed, and PATCH says how, a unified diff.
;; Helper: the agent sent a helper, ID, to do WHAT, and it works on its own.  Aside: EVENT
;; happened to the helper ID, not to the agent.  Helped: the helper ID is back, well or not,
;; and TEXT is what it says.
;;
;; This is the one language of a session: whichever agent it is, what it says is read into
;; these, and the rest of Ponteggio knows no other.  Not every agent says all of them: what
;; one can say is among its handles, and `ponteggio-sessione-tells' gives it.
(sinopia-defdata ponteggio-told
  (ready id)
  (said text)
  (reply text)
  (use tool input)
  (result ok text)
  (denied tool message)
  (note text)
  (ask id tool input)
  (answered id yes)
  (done ok)
  (end)
  (change file patch)
  (helper id what)
  (aside id event)
  (helped id ok text))

(defun ponteggio-sessione--brief (text)
  "The first line of TEXT, and of that what fits in a line one reads."
  (truncate-string-to-width (car (split-string text "\n")) 160 nil nil "…"))

(defun ponteggio-sessione-show (event)
  "What one reads of EVENT, a `ponteggio-told': a string.
The buffer of a session is its events, shown one after the other."
  (pcase-exhaustive event
    (`(ready ,_) "")
    (`(said ,text) (format "\n> %s\n" (string-replace "\n" "\n> " text)))
    (`(reply ,text) (format "\n%s\n" text))
    (`(use ,tool ,input) (format "\n[%s] %s\n" tool (ponteggio-sessione--brief input)))
    (`(result ,ok ,text)
     (if (string-empty-p text)
         ""
       (format "  %s %s\n" (if ok "=" "!") (ponteggio-sessione--brief text))))
    (`(denied ,tool ,_) (format "  ! %s was not given leave\n" tool))
    (`(note ,text) (format "  # %s\n" text))
    (`(ask ,_ ,tool ,_) (format "  ? %s asks leave: y, or n\n" tool))
    (`(answered ,_ ,yes) (if yes "  = yes\n" "  ! no\n"))
    (`(done ,ok) (if ok "" "\n! the turn failed\n"))
    (`(end) "\n~ the session has ended\n")
    (`(change ,file ,_) (format "  + %s\n" file))
    (`(helper ,_ ,what) (format "\n[helper] %s\n" what))
    (`(aside ,_ ,inner)
     (let ((text (string-trim (ponteggio-sessione-show inner))))
       (if (string-empty-p text)
           ""
         (concat (mapconcat (lambda (line) (concat "  | " line)) (split-string text "\n") "\n")
                 "\n"))))
    (`(helped ,_ ,ok ,text)
     (format "  %s helper: %s\n" (if ok "=" "!") (ponteggio-sessione--brief text)))))

(defun ponteggio-sessione-step (state event)
  "The state of a session that was in STATE, after EVENT.
A message of yours, and whatever the agent does: it works.  It asks leave: it
waits, for that tool.  A turn that ends: it is idle.  The process that ends: it
is gone.  That it is ready, and a line that is not an event, change nothing.
This is the state when nothing else is asked: `ponteggio-sessione-after' knows
what is."
  (pcase-exhaustive event
    ((or `(ready ,_) `(note ,_)) state)
    ((or `(said ,_) `(reply ,_) `(use ,_ ,_) `(result ,_ ,_) `(denied ,_ ,_) `(answered ,_ ,_)
         `(change ,_ ,_) `(helper ,_ ,_) `(aside ,_ ,_) `(helped ,_ ,_ ,_))
     (ponteggio-state-working))
    (`(ask ,_ ,tool ,_) (ponteggio-state-waiting tool))
    (`(done ,_) (ponteggio-state-idle))
    (`(end) (ponteggio-state-gone))))

(defun ponteggio-sessione-after (session event)
  "SESSION after EVENT: both are (STATE . PENDING).
STATE is the state of the tile, and PENDING what has begun and not ended, in
the order it came: the requests for leave, and the helpers at work.  A request
or a helper joins them; an answer, or a helper back, takes its own away.  The
end of the turn takes the requests, and the end of the process takes all.
While something is asked the session waits, for the first; while a helper
works, it works, even if the turn has ended; otherwise the state is what
`ponteggio-sessione-step' says."
  (pcase-let* ((`(,state . ,pending) session)
               (gone (lambda (tag id)
                       (seq-remove (lambda (begun) (equal (seq-take begun 2) (list tag id)))
                                   pending)))
               (left (pcase event
                       ((or `(ask . ,_) `(helper . ,_)) (append pending (list event)))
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

;;;; Lines

(defun ponteggio-sessione-lines (pending chunk)
  "The lines that end in CHUNK, after PENDING: (LINES . PENDING).
PENDING is what came before without its end of line.  A process gives its
output in pieces that know nothing of lines; however it is cut, the lines are
the same."
  (let ((parts (split-string (concat pending chunk) "\n")))
    (cons (butlast parts) (car (last parts)))))

;;;; Claude Code

(defun ponteggio-sessione-claude-start (command id again)
  "How Claude Code is started as the session ID: (ARGUMENTS).
COMMAND with what makes it read and write a line of JSON at a time.  The
session is new and has that id; if AGAIN, it is the one to take up again.  Leave
is asked on the same lines, of whoever started it."
  (list (append command
                (list "-p" "--output-format" "stream-json" "--input-format" "stream-json"
                      "--verbose" "--permission-prompt-tool" "stdio"
                      (if again "--resume" "--session-id") id))))

(defun ponteggio-sessione--text (value)
  "VALUE if it is a string, and the empty string if it is not."
  (if (stringp value) value ""))

(defun ponteggio-sessione--patch (result)
  "What a tool that changed a file tells of it, RESULT: a unified diff, or nil.
RESULT is its tool_use_result: the hunks it already has, or the whole content of
a file it created."
  (let ((file (alist-get 'filePath result))
        (hunks (alist-get 'structuredPatch result))
        (content (alist-get 'content result)))
    (and (stringp file)
         (let ((body (cond ((and (vectorp hunks) (> (length hunks) 0))
                            (mapconcat
                             (lambda (hunk)
                               (format "@@ -%s,%s +%s,%s @@\n%s\n"
                                       (alist-get 'oldStart hunk) (alist-get 'oldLines hunk)
                                       (alist-get 'newStart hunk) (alist-get 'newLines hunk)
                                       (mapconcat #'identity (alist-get 'lines hunk) "\n")))
                             hunks ""))
                           ((and (equal (alist-get 'type result) "create") (stringp content))
                            (let ((lines (split-string (string-remove-suffix "\n" content) "\n")))
                              (format "@@ -0,0 +1,%d @@\n%s\n" (length lines)
                                      (mapconcat (lambda (line) (concat "+" line)) lines "\n")))))))
           (and body (format "--- %s\n+++ %s\n%s" file file body))))))

(defun ponteggio-sessione--claude-events (object)
  "The events that OBJECT says, a line of Claude Code read as JSON.
A line of a helper says events of the helper: each is aside."
  (let ((events (ponteggio-sessione--claude-own object))
        (helper (alist-get 'parent_tool_use_id object)))
    (if (stringp helper)
        (seq-map (lambda (event) (ponteggio-told-aside helper event)) events)
      events)))

(defun ponteggio-sessione--claude-own (object)
  "The events that OBJECT says, a line of Claude Code as JSON, whoever says them."
  ;; A message is an object with parts, but where leave is denied it is a string.
  (let ((blocks (let ((message (alist-get 'message object)))
                  (and (listp message) (alist-get 'content message)))))
    (pcase (list (alist-get 'type object) (alist-get 'subtype object))
      (`("system" "init")
       (list (ponteggio-told-ready
              (ponteggio-sessione--text (alist-get 'session_id object)))))
      (`("control_request" ,_)
       (let ((request (alist-get 'request object)))
         (and (equal (alist-get 'subtype request) "can_use_tool")
              (list (ponteggio-told-ask
                     (ponteggio-sessione--text (alist-get 'request_id object))
                     (ponteggio-sessione--text (alist-get 'tool_name request))
                     (json-serialize (alist-get 'input request)))))))
      (`("system" "task_started")
       (list (ponteggio-told-helper
              (ponteggio-sessione--text (alist-get 'tool_use_id object))
              (ponteggio-sessione--text (alist-get 'description object)))))
      (`("system" "task_notification")
       (list (ponteggio-told-helped
              (ponteggio-sessione--text (alist-get 'tool_use_id object))
              (equal (alist-get 'status object) "completed")
              (ponteggio-sessione--text (alist-get 'summary object)))))
      (`("system" "permission_denied")
       (list (ponteggio-told-denied
              (ponteggio-sessione--text (alist-get 'tool_name object))
              (ponteggio-sessione--text (alist-get 'message object)))))
      (`("assistant" ,_)
       (seq-mapcat
        (lambda (block)
          (pcase (alist-get 'type block)
            ("text" (list (ponteggio-told-reply
                           (ponteggio-sessione--text (alist-get 'text block)))))
            ("tool_use" (list (ponteggio-told-use
                               (ponteggio-sessione--text (alist-get 'name block))
                               (json-serialize (alist-get 'input block)))))))
        (and (vectorp blocks) blocks)))
      (`("user" ,_)
       (append
        (seq-mapcat
        (lambda (block)
          (pcase (alist-get 'type block)
            ("tool_result"
             (let ((content (alist-get 'content block)))
               (list (ponteggio-told-result
                      (not (eq (alist-get 'is_error block) t))
                      (if (vectorp content)
                          (mapconcat (lambda (part)
                                       (ponteggio-sessione--text (alist-get 'text part)))
                                     content "\n")
                        (ponteggio-sessione--text content))))))))
        (and (vectorp blocks) blocks))
        (let* ((result (alist-get 'tool_use_result object))
               (patch (and (listp result) (ponteggio-sessione--patch result))))
          (and patch (list (ponteggio-told-change (alist-get 'filePath result) patch))))))
      (`("result" ,_)
       (list (ponteggio-told-done (not (eq (alist-get 'is_error object) t))))))))

(defun ponteggio-sessione-claude-read (line)
  "The events that LINE says, a line of the stream-json of Claude Code.
A message of the agent is as many events as it has parts.  Of all it says only
what is an event is read: what it thinks, what it spends and the like are none.
A line that is not JSON is a note, since it is what the agent prints when
something is wrong; an empty one is nothing."
  (pcase (sinopia-try (lambda () (json-parse-string line :object-type 'alist)))
    (`(ok ,object)
     (pcase (sinopia-try (lambda () (ponteggio-sessione--claude-events object)))
       (`(ok ,events) events)))
    (_ (and (not (string-blank-p line))
            (list (ponteggio-told-note (string-trim line)))))))

(defun ponteggio-sessione-claude-write (text)
  "TEXT, a message of yours, as the line Claude Code reads."
  (json-serialize `((type . "user") (message . ((role . "user") (content . ,text))))))

(defun ponteggio-sessione-claude-answer (id input yes)
  "Your answer to the request ID, as the line Claude Code reads.
YES is whether leave is given.  INPUT is what the tool was to be given, as JSON:
with leave, it is what it is given."
  (json-serialize
   `((type . "control_response")
     (response . ((subtype . "success")
                  (request_id . ,id)
                  (response . ,(if yes
                                   `((behavior . "allow")
                                     (updatedInput . ,(json-parse-string input
                                                                         :object-type 'alist)))
                                 '((behavior . "deny") (message . "The user said no.")))))))))

(defun ponteggio-sessione-claude-tells ()
  "What Claude Code tells, of `ponteggio-told': all but a plan, which it has not."
  '(ready said reply use result denied note ask answered done end change helper aside helped))

(defconst ponteggio-sessione-claude
  (list 'session #'ponteggio-sessione-claude-start #'ponteggio-sessione-claude-read
        #'ponteggio-sessione-claude-write #'ponteggio-sessione-claude-answer
        #'ponteggio-sessione-claude-tells)
  "The handles of a session of Claude Code.
They are (session START READ WRITE ANSWER TELLS).
START takes the command, an id and whether to take it up again, and gives
\(ARGUMENTS . ENVIRONMENT).  READ takes a line and gives its events.  WRITE
takes a message of yours and gives the line that says it.  ANSWER takes the id
of a request for leave, what the tool was to be given and whether leave is
given, and gives the line that says so.  TELLS gives the tags of the events
READ can give: what a view of the session can count on.")

(defun ponteggio-sessione-tells (what)
  "The tags of `ponteggio-told' the agent of WHAT can tell, a tile of a session.
Nil for a tile that is no session, or whose agent does not say."
  (pcase (and (eq (car-safe what) 'sessione) (ponteggio-garzone--agent what))
    (`(agent ,_ ,_ ,_ (session ,_ ,_ ,_ ,_ ,tells)) (funcall tells))))

;;;; The way in

(defvar-local ponteggio-sessione-pending nil
  "What has begun in this session and not ended: requests and helpers, in order.")

(defun ponteggio-sessione-event (buffer event)
  "Take EVENT, a `ponteggio-told', for the session in BUFFER.
This is where the tile of a session changes, and only here: its state and what
it is asked, and its text, to which what the event shows is added.  A window
that was at the end stays at the end.  When it begins to wait, it is said."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((following (seq-filter (lambda (window) (= (window-point window) (point-max)))
                                   (get-buffer-window-list buffer nil t)))
            (at-end (= (point) (point-max)))
            (inhibit-read-only t))
        (pcase-let* ((before (or ponteggio-tile-state (ponteggio-state-idle)))
                     (`(,after . ,asks)
                      (ponteggio-sessione-after (cons before ponteggio-sessione-pending) event)))
          (setq-local ponteggio-tile-state after)
          (setq-local ponteggio-sessione-pending asks)
          (when (and (eq (car after) 'waiting) (not (eq (car before) 'waiting)))
            (message "%s waits for you: y, or n" (buffer-name buffer))))
        (sinopia-edit-apply (sinopia-edit (point-max) (point-max)
                                          (ponteggio-sessione-show event)))
        (when at-end (goto-char (point-max)))
        (seq-do (lambda (window) (set-window-point window (point-max))) following)))
    (force-mode-line-update t)))

(defun ponteggio-sessione--filter (process chunk)
  "Take CHUNK, what PROCESS has just told: its lines are events of its buffer."
  (pcase-let ((`(session ,_ ,read . ,_) (process-get process 'ponteggio-session))
              (`(,lines . ,pending)
               (ponteggio-sessione-lines (or (process-get process 'ponteggio-pending) "") chunk)))
    (process-put process 'ponteggio-pending pending)
    (seq-do (lambda (event) (ponteggio-sessione-event (process-buffer process) event))
            (seq-mapcat read lines))))

(defun ponteggio-sessione--sentinel (process _change)
  "When PROCESS is no more, its session has ended."
  (unless (process-live-p process)
    (ponteggio-sessione-event (process-buffer process) (ponteggio-told-end))))

;;;; The effect

(defvar-keymap ponteggio-sessione-mode-map
  :doc "The keys of a session: RET, or s, says something; y and n answer a request."
  "RET" #'ponteggio-sessione-say
  "s" #'ponteggio-sessione-say
  "y" #'ponteggio-sessione-yes
  "n" #'ponteggio-sessione-no)

(define-derived-mode ponteggio-sessione-mode special-mode "Sessione"
  "The mode of a session: what the agent and you have said, to read.
One does not write in it: \\[ponteggio-sessione-say] says something, and
\\[ponteggio-sessione-yes] or \\[ponteggio-sessione-no] answers when leave is asked."
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

(defun ponteggio-sessione--id ()
  "A new id for a session: a UUID, as the agents want it."
  (let ((hex (md5 (format "%s %s %s" (emacs-pid) (current-time) (random)))))
    (format "%s-%s-4%s-8%s-%s" (substring hex 0 8) (substring hex 8 12) (substring hex 13 16)
            (substring hex 17 20) (substring hex 20 32))))

(defun ponteggio-sessione-run (buffer)
  "Start the agent of the session that BUFFER is, in BUFFER, and give BUFFER.
This is where the agent of a session is started.  If something was said there
the session is taken up again, and what was read stays; otherwise it is new."
  (with-current-buffer buffer
    (pcase-let* ((`(sessione ,agent ,_ ,id) ponteggio-tile-what)
                 (`(agent ,command ,_ ,_ ,session)
                  (or (ponteggio-garzone--agent ponteggio-tile-what)
                      (user-error "No agent named %s in `ponteggio-agents'" agent)))
                 (`(session ,start . ,_)
                  (or session (user-error "The agent %s has no sessions: a garzone has it" agent)))
                 ;; A message of yours is a line that begins so, and no session has one before it.
                 (again (save-excursion (goto-char (point-min))
                                        (and (re-search-forward "^> " nil t) t)))
                 (`(,arguments . ,environment) (funcall start command id again))
                 (process-environment
                  (append environment ponteggio-garzone-environment process-environment)))
      (process-put (make-process :name (buffer-name) :buffer buffer :command arguments
                                 :connection-type 'pipe :coding 'utf-8
                                 :filter #'ponteggio-sessione--filter
                                 :sentinel #'ponteggio-sessione--sentinel)
                   'ponteggio-session session)
      (setq-local ponteggio-tile-state (ponteggio-state-idle))
      (setq-local ponteggio-sessione-pending nil)
      (force-mode-line-update t)
      buffer)))

(defun ponteggio-sessione-open (name what)
  "Open WHAT, a session, in a buffer named NAME, and give the buffer.
The buffer says what it is, as `ponteggio-pontata-read' reads it."
  (pcase-let* ((`(sessione ,_ ,directory ,_) what)
               (buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (ponteggio-sessione-mode)
      (setq-local default-directory (file-name-as-directory directory))
      (setq-local ponteggio-tile-what what))
    (condition-case failure
        (ponteggio-sessione-run buffer)
      (error (kill-buffer buffer)
             (signal (car failure) (cdr failure))))))

(defun ponteggio-sessione-say (text)
  "Say TEXT to the agent of the session one is on."
  (interactive (list (read-string "Say: ")) ponteggio-sessione-mode)
  (let ((process (get-buffer-process (current-buffer))))
    (pcase (and process (process-get process 'ponteggio-session))
      ((and `(session ,_ ,_ ,write . ,_) (guard (not (string-blank-p text))))
       (process-send-string process (concat (funcall write text) "\n"))
       (ponteggio-sessione-event (current-buffer) (ponteggio-told-said text)))
      ('nil (user-error "No agent runs here: `ponteggio-garzone-again' starts it again"))
      (_ (user-error "Nothing to say")))))

(defun ponteggio-sessione--answer (yes)
  "Answer the first thing the agent of the session one is on asks: YES, or no."
  (pcase (list (get-buffer-process (current-buffer))
               (seq-find (lambda (begun) (eq (car begun) 'ask)) ponteggio-sessione-pending))
    (`(,(and process (pred processp)) (ask ,id ,_ ,input))
     (pcase-let ((`(session ,_ ,_ ,_ ,answer) (process-get process 'ponteggio-session)))
       (process-send-string process (concat (funcall answer id input yes) "\n"))
       (ponteggio-sessione-event (current-buffer) (ponteggio-told-answered id yes))))
    (_ (user-error "Nothing is asked here"))))

(defun ponteggio-sessione-yes ()
  "Give the agent of the session one is on the leave it asks, for this once."
  (interactive nil ponteggio-sessione-mode)
  (ponteggio-sessione--answer t))

(defun ponteggio-sessione-no ()
  "Deny the agent of the session one is on the leave it asks."
  (interactive nil ponteggio-sessione-mode)
  (ponteggio-sessione--answer nil))

;;;###autoload
(defun ponteggio-sessione (directory &optional agent)
  "Open a session in DIRECTORY: AGENT without its terminal, as a tile; go to it.
AGENT is a name of `ponteggio-agents', and `ponteggio-garzone-agent' when it is
not said.  Interactively it asks where, and the project one is in is proposed;
with a prefix argument it asks which agent too."
  (interactive
   (list (read-directory-name "Session in: "
                              (if-let* ((project (project-current))) (project-root project)))
         (and current-prefix-arg
              (intern (completing-read "Agent: " (seq-map #'car ponteggio-agents) nil t)))))
  (let* ((directory (expand-file-name directory))
         (agent (or agent ponteggio-garzone-agent))
         (name (format "%s: %s" agent (file-name-nondirectory (directory-file-name directory)))))
    (with-current-buffer
        (ponteggio-sessione-open name (ponteggio-what-sessione agent directory
                                                               (ponteggio-sessione--id)))
      (ponteggio-add)
      (ponteggio-go (current-buffer)))))

(keymap-set ponteggio-command-map "S" #'ponteggio-sessione)

(provide 'ponteggio-sessione)
;;; ponteggio-sessione.el ends here
