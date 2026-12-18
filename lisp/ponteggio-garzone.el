;;; ponteggio-garzone.el --- Who works in a tile: its events, its state  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A garzone is the boy of the workshop: here an agent that writes code, Claude Code, in a
;; terminal of Emacs that is a tile.  Ponteggio runs it and does not take its place: the agent
;; is the program as it is published, it signs in by itself, and it is the one that calls the
;; model.  What Ponteggio wants of it is to know how it is doing, so as to say who waits for
;; you.
;;
;; Claude Code tells: at some events it runs a command of yours, a hook, and gives it the event
;; as JSON.  The hooks are given to it when it is started, with --settings, so nothing is written
;; in its files and only the agents started here tell.  The command is one line, the same for
;; every event: it hands the event to this Emacs with emacsclient.
;;
;; From there it is values.  The JSON is a string that means something: `ponteggio-event-codec'
;; reads it into an event, a sum.  The state of a garzone is a sum too, `ponteggio-state', and
;; `ponteggio-garzone-step' is the state after an event: pure, and all there is to know about
;; how a garzone goes from working to waiting.  `ponteggio-garzone-event' is the only place
;; where the state of a tile changes.
;;
;; Emacs has to be a server, for emacsclient to reach it: `server-start', or emacs --daemon.
;; ponytail: Claude Code tells when it asks leave, not when leave is given: a tile waits until
;; the tool it asked for has finished, or the turn has.
;; ponytail: other agents, when one is wanted: what changes is the arguments and the events.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'server)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'ponteggio-pontata)

(declare-function term-mode "term")
(declare-function term-exec "term")
(declare-function term-char-mode "term")
(declare-function project-root "project")

(defcustom ponteggio-garzone-command '("claude")
  "The command of the agent: the program and its arguments, a list of strings."
  :type '(repeat string)
  :group 'ponteggio)

(defcustom ponteggio-garzone-environment nil
  "What to change in the environment of the agent, a list of strings.
Each is NAME=VALUE, which sets a variable, or NAME, which takes it away: as in
`process-environment'.  With (\"ANTHROPIC_API_KEY\") an agent started here does
not find a key that Emacs has for something else."
  :type '(repeat string)
  :group 'ponteggio)

(defcustom ponteggio-garzone-terminal #'ponteggio-garzone-term
  "The function that opens a terminal: it takes a name and a list of arguments.
It gives the buffer of a terminal that runs the arguments, in
`default-directory' and with `process-environment' as it finds them."
  :type 'function
  :group 'ponteggio)

;;;; Events

;; What a garzone tells.  Start and end are of the session; prompt is a message of yours, or a
;; turn it begins by itself; tool is a tool that has finished, well or badly; permission is
;; that it needs leave to use TOOL; notice is a notification of KIND; stop is the end of a turn.
(sinopia-defdata ponteggio-event
  (start)
  (prompt)
  (tool)
  (permission tool)
  (notice kind)
  (stop)
  (end))

(defconst ponteggio-garzone-hooks
  '(("SessionStart" . start)
    ("UserPromptSubmit" . prompt)
    ("PostToolUse" . tool)
    ("PostToolUseFailure" . tool)
    ("PostToolBatch" . tool)
    ("PermissionRequest" . permission)
    ("Notification" . notice)
    ("Stop" . stop)
    ("StopFailure" . stop)
    ("Interrupt" . stop)
    ("SessionEnd" . end))
  "The events of Claude Code that are listened to, each with what it is read as.")

(defconst ponteggio-garzone-asking
  '("permission_prompt" "elicitation_dialog" "elicitation_url_dialog" "agent_needs_input")
  "The kinds of notification that say the agent cannot go on without you.")

(defun ponteggio-event--parse (string)
  "The event that STRING says, the JSON a hook is given; or an error."
  (let* ((object (json-parse-string string :object-type 'alist :null-object nil))
         (text (lambda (key)
                 (let ((value (alist-get key object)))
                   (if (stringp value) value (signal 'wrong-type-argument (list key value)))))))
    (pcase-exhaustive (cdr (assoc (funcall text 'hook_event_name) ponteggio-garzone-hooks))
      ('start (ponteggio-event-start))
      ('prompt (ponteggio-event-prompt))
      ('tool (ponteggio-event-tool))
      ('permission (ponteggio-event-permission (funcall text 'tool_name)))
      ('notice (ponteggio-event-notice (funcall text 'notification_type)))
      ('stop (ponteggio-event-stop))
      ('end (ponteggio-event-end)))))

(defun ponteggio-event--render (event)
  "EVENT as the JSON of a hook, with the fields that say it and no other."
  (let ((named (lambda (kind) (car (rassq kind ponteggio-garzone-hooks)))))
    (json-serialize
     (pcase-exhaustive event
       (`(permission ,tool)
        `((hook_event_name . ,(funcall named 'permission)) (tool_name . ,tool)))
       (`(notice ,kind)
        `((hook_event_name . ,(funcall named 'notice)) (notification_type . ,kind)))
       (`(,kind) `((hook_event_name . ,(funcall named kind))))))))

(defconst ponteggio-event-codec
  (sinopia-codec
   :name 'ponteggio-event-codec
   :parse #'ponteggio-event--parse
   :render #'ponteggio-event--render
   :gen (sinopia-gen-one-of
         (list (sinopia-gen-element (list (ponteggio-event-start) (ponteggio-event-prompt)
                                          (ponteggio-event-tool) (ponteggio-event-stop)
                                          (ponteggio-event-end)))
               (sinopia-gen-map #'ponteggio-event-permission
                                (sinopia-gen-element '("Bash" "Edit" "Write" "mcp__files__read")))
               (sinopia-gen-map #'ponteggio-event-notice
                                (sinopia-gen-element (append ponteggio-garzone-asking
                                                             '("idle_prompt" "auth_success")))))))
  "An event of a garzone: the JSON a hook of Claude Code is given, and the event.
Of the JSON only what says the event is read.  An event it is not listened to
is not read, and neither is one that lacks the field that says it.")

;;;; The state after an event

(defun ponteggio-garzone-step (state event)
  "The state of a garzone that was in STATE, after EVENT.
A message of yours or a tool that has finished: it works.  It needs leave: it
waits, for that tool.  A notification that it cannot go on without you: it
waits, and if it already did, for what it did.  A turn that ends: it is idle.
The session that ends: it is gone.  Any other notification changes nothing."
  (pcase-exhaustive event
    (`(start) (ponteggio-state-idle))
    (`(prompt) (ponteggio-state-working))
    (`(tool) (ponteggio-state-working))
    (`(permission ,tool) (ponteggio-state-waiting tool))
    (`(notice ,kind)
     (if (and (member kind ponteggio-garzone-asking) (not (eq (car state) 'waiting)))
         (ponteggio-state-waiting nil)
       state))
    (`(stop) (ponteggio-state-idle))
    (`(end) (ponteggio-state-gone))))

;;;; The way in

(defvar-local ponteggio-garzone-token nil
  "What a garzone says to be known: a string that only the buffer of its tile has.")
(put 'ponteggio-garzone-token 'permanent-local t)

(defun ponteggio-garzone--read (payload)
  "The event in PAYLOAD, the JSON of a hook in base64: a result."
  (pcase (sinopia-try (lambda () (decode-coding-string (base64-decode-string payload) 'utf-8)))
    (`(ok ,json) (sinopia-codec-read ponteggio-event-codec json))
    (failed failed)))

(defun ponteggio-garzone-event (token payload)
  "Take an event from the garzone that says TOKEN: PAYLOAD is its JSON, in base64.
This is where the state of a tile changes, and only here.  It is what the hooks
call, with emacsclient.  An event that is not read, or of a garzone that is not
there, changes nothing.  When a garzone begins to wait, it is said.  The answer
is nil: a hook has nothing to hear."
  (let ((buffer (seq-find (lambda (buffer)
                            (equal (buffer-local-value 'ponteggio-garzone-token buffer) token))
                          (buffer-list))))
    (pcase (and buffer (ponteggio-garzone--read payload))
      (`(ok ,event)
       (let* ((before (buffer-local-value 'ponteggio-tile-state buffer))
              (after (ponteggio-garzone-step (or before (ponteggio-state-idle)) event)))
         (with-current-buffer buffer
           (setq-local ponteggio-tile-state after))
         (when (and (eq (car after) 'waiting) (not (eq (car before) 'waiting)))
           (message "%s waits for you" (buffer-name buffer)))
         (force-mode-line-update t))))
    nil))

;;;; What the agent is given

(defconst ponteggio-garzone-hook-command
  (concat "[ -z \"$PONTEGGIO_TILE\" ] || "
          "\"${PONTEGGIO_EMACSCLIENT:-emacsclient}\" --eval "
          "\"(ponteggio-garzone-event \\\"$PONTEGGIO_TILE\\\" \\\"$(base64 | tr -d '\\n')\\\")\" "
          "> /dev/null 2>&1 || true")
  "The command of every hook: it hands the event to Emacs, and says nothing.
The event comes on the standard input and goes in base64, where no character
needs care in a string of Lisp.  Outside a tile it does nothing; and whatever
happens it ends well and prints nothing, so that it decides nothing for
Claude Code.")

(defconst ponteggio-garzone--hook
  `((type . "command") (command . ,ponteggio-garzone-hook-command) (timeout . 5))
  "A hook, as the settings want it: the command, and five seconds to run it.")

(defun ponteggio-garzone-settings ()
  "The settings that make Claude Code tell its events: JSON, for --settings.
One hook for each event of `ponteggio-garzone-hooks', all with the same command,
`ponteggio-garzone-hook-command'."
  (json-serialize
   `((hooks . ,(seq-map (pcase-lambda (`(,event . ,_))
                          (cons (intern event)
                                (vector `((hooks . ,(vector ponteggio-garzone--hook))))))
                        ponteggio-garzone-hooks)))))

(defun ponteggio-garzone-arguments (what)
  "The arguments that start WHAT, a garzone: its command, and the settings."
  (pcase-let ((`(garzone ,command ,_) what))
    (append command (list "--settings" (ponteggio-garzone-settings)))))

(defun ponteggio-garzone--client ()
  "The emacsclient of this Emacs: the one beside it, or the one that is found."
  (let ((beside (expand-file-name "emacsclient" invocation-directory)))
    (if (file-executable-p beside)
        beside
      (or (executable-find "emacsclient") "emacsclient"))))

(defun ponteggio-garzone--environment (token)
  "The environment of a garzone that says TOKEN.
It has what a hook needs to reach this Emacs, and what
`ponteggio-garzone-environment' changes."
  (append ponteggio-garzone-environment
          (list (concat "PONTEGGIO_TILE=" token)
                (concat "PONTEGGIO_EMACSCLIENT=" (ponteggio-garzone--client))
                (if server-use-tcp
                    (concat "EMACS_SERVER_FILE=" (expand-file-name server-name server-auth-dir))
                  (concat "EMACS_SOCKET_NAME=" (expand-file-name server-name server-socket-dir))))
          process-environment))

;;;; The effect

(defun ponteggio-garzone-term (name arguments)
  "Open a `term' named NAME that runs ARGUMENTS, and give its buffer.
It is the terminal that Emacs has.  One that draws better is a function like
this one, in `ponteggio-garzone-terminal'."
  (require 'term)
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (term-mode)
      (term-exec buffer name (car arguments) nil (cdr arguments))
      (term-char-mode))
    buffer))

(defun ponteggio-garzone-open (name what)
  "Open WHAT, a garzone, in a terminal named NAME, and give its buffer.
The buffer says what it is, as `ponteggio-pontata-read' reads it.  This is
where an agent is started.  It finds in its environment what its hooks need,
and the buffer has the token they say.  Emacs has to be a server."
  (unless server-process
    (user-error "Emacs is not a server, so the agent could not tell: M-x server-start"))
  (pcase-let* ((`(garzone ,_ ,directory) what)
               (token (format "%d-%s" (emacs-pid) (format-time-string "%s%N")))
               (buffer (let ((default-directory (file-name-as-directory directory))
                             (process-environment (ponteggio-garzone--environment token)))
                         (funcall ponteggio-garzone-terminal name
                                  (ponteggio-garzone-arguments what)))))
    (with-current-buffer buffer
      (setq-local ponteggio-garzone-token token)
      (setq-local ponteggio-tile-what what)
      (setq-local ponteggio-tile-state (ponteggio-state-idle)))
    buffer))

;;;###autoload
(defun ponteggio-garzone (directory)
  "Open a garzone in DIRECTORY: a terminal with the agent, as a tile, first.
The agent is `ponteggio-garzone-command'.  Interactively it asks where: the
project one is in is proposed."
  (interactive
   (list (read-directory-name "Garzone in: "
                              (if-let* ((project (project-current))) (project-root project)))))
  (let* ((directory (expand-file-name directory))
         (name (format "%s: %s" (file-name-nondirectory (car ponteggio-garzone-command))
                       (file-name-nondirectory (directory-file-name directory)))))
    (with-current-buffer
        (ponteggio-garzone-open name (ponteggio-what-garzone ponteggio-garzone-command directory))
      (ponteggio-add))))

;;;###autoload
(defun ponteggio-garzone-again ()
  "Start again the garzone of the tile one is on, when its agent has ended.
The same command in the same directory, in a new terminal that takes the name
and the columns of the old one, and is put first.  It is a new session: what
the agent remembers of the old one is its own affair."
  (interactive)
  (pcase ponteggio-tile-what
    ((and `(garzone . ,_) what (guard (not (get-buffer-process (current-buffer)))))
     (let ((old (current-buffer))
           (name (buffer-name))
           (columns ponteggio-tile-columns))
       (with-current-buffer (ponteggio-garzone-open name what)
         (kill-buffer old)
         (rename-buffer name)
         (ponteggio-add columns))))
    (_ (user-error "No garzone to start again here: it is not one, or its agent still runs"))))

(keymap-set ponteggio-command-map "g" #'ponteggio-garzone)
(keymap-set ponteggio-command-map "G" #'ponteggio-garzone-again)

(provide 'ponteggio-garzone)
;;; ponteggio-garzone.el ends here
