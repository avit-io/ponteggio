;;; ponteggio-garzone.el --- An agent in a terminal: its events, its state  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A garzone is the boy of the workshop: here an agent that writes code, Claude Code, in a
;; terminal of Emacs.  Ponteggio runs it and does not take its place: the agent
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
;; reads it into an event, a sum, and `ponteggio-event-told' says it in the language of every
;; garzone.  From there on nothing is of the terminal: the state is in `ponteggio-events'.
;;
;; Emacs has to be a server, for emacsclient to reach it: `server-start', or emacs --daemon.
;; Claude Code tells when it asks leave, not when leave is given: the key one gives it with is
;; heard in the terminal, `ponteggio-garzone-hear-answer'.
;;
;; Which agent it is, is a value: `ponteggio-agent', its command, how it is started so that it
;; tells, and the codec that reads what it tells.  Those are the handles; the events, the state
;; and the buffer are the same for all.  Claude Code and Qwen Code are the two that are here.
;; The agent may not be there.  A shell is the agent that tells nothing and is given nothing:
;; a garzone of it is a terminal in a directory, like the others, that never waits.  So
;; working without agents is working with that one, and nothing else changes.
;;
;; The way back, from Emacs to the agent, is not a garzone's: its terminal is what one types
;; in.  An agent that is answered from Emacs is a session, `ponteggio-sessione', and how the
;; agent is one is a value of the agent too, `ponteggio-session'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'server)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'ponteggio-pontata)
(require 'ponteggio-events)

(declare-function term-mode "term")
(declare-function term-exec "term")
(declare-function term-char-mode "term")
(declare-function vterm-mode "ext:vterm")
(declare-function eat-mode "ext:eat")
(declare-function eat-exec "ext:eat")
(declare-function eat-term-display-beginning "ext:eat")
(declare-function eat-term-display-cursor "ext:eat")
(defvar vterm-shell)
(defvar vterm-kill-buffer-on-exit)
(declare-function project-root "project")
(declare-function ponteggio-sessione-run "ponteggio-sessione")

(defcustom ponteggio-garzone-environment nil
  "What to change in the environment of the agent, a list of strings.
Each is NAME=VALUE, which sets a variable, or NAME, which takes it away: as in
`process-environment'.  With (\"ANTHROPIC_API_KEY\") an agent started here does
not find a key that Emacs has for something else."
  :type '(repeat string)
  :group 'ponteggio)

(defcustom ponteggio-garzone-terminal #'ponteggio-garzone-term
  "The function that makes the current buffer a terminal, of a list of arguments.
The terminal runs the arguments, in `default-directory' and with
`process-environment' as it finds them, and is as large as the selected
window, where the buffer is shown if it is."
  :type 'function
  :group 'ponteggio)

;;;; Events

;; What a garzone tells.  Start and end are of the session; compact is that it made a summary of
;; the conversation to go on with, by itself or because you asked; prompt is a message of yours, TEXT,
;; or a turn it begins by itself; tool is a tool that has finished, well or badly, and INPUT is
;; what it was given, an object as an alist; permission is that it needs leave to use TOOL with
;; INPUT; notice is a notification of KIND; stop is the end of a turn, and TEXT what it answered.
;; What an agent does not say is the empty string, or nil for INPUT.
(sinopia-defdata ponteggio-event
  (start)
  (compact)
  (prompt text)
  (tool tool input)
  (permission tool input)
  (notice kind)
  (stop text)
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
                   (if (stringp value) value (signal 'wrong-type-argument (list key value))))))
         ;; These say more of the event, and it is one without them.
         (said (lambda (key) (let ((value (alist-get key object))) (if (stringp value) value ""))))
         (input (let ((value (alist-get 'tool_input object))) (and (listp value) value))))
    (pcase-exhaustive (cdr (assoc (funcall text 'hook_event_name) ponteggio-garzone-hooks))
      ;; The hook of a session that begins is run after a summary too, in the middle of a turn.
      ('start (if (equal (funcall said 'source) "compact")
                  (ponteggio-event-compact)
                (ponteggio-event-start)))
      ('prompt (ponteggio-event-prompt (funcall said 'prompt)))
      ('tool (ponteggio-event-tool (funcall said 'tool_name) input))
      ('permission (ponteggio-event-permission (funcall text 'tool_name) input))
      ('notice (ponteggio-event-notice (funcall text 'notification_type)))
      ('stop (ponteggio-event-stop (funcall said 'last_assistant_message)))
      ('end (ponteggio-event-end)))))

(defun ponteggio-event--render (event)
  "EVENT as the JSON of a hook, with the fields that say it and no other."
  (let ((named (lambda (kind) (car (rassq kind ponteggio-garzone-hooks)))))
    (json-serialize
     (pcase-exhaustive event
       (`(,(and kind (or 'tool 'permission)) ,tool ,input)
        `((hook_event_name . ,(funcall named kind)) (tool_name . ,tool) (tool_input . ,input)))
       ('(compact) `((hook_event_name . ,(funcall named 'start)) (source . "compact")))
       (`(prompt ,text) `((hook_event_name . ,(funcall named 'prompt)) (prompt . ,text)))
       (`(stop ,text)
        `((hook_event_name . ,(funcall named 'stop)) (last_assistant_message . ,text)))
       (`(notice ,kind)
        `((hook_event_name . ,(funcall named 'notice)) (notification_type . ,kind)))
       (`(,kind) `((hook_event_name . ,(funcall named kind))))))))

(defconst ponteggio-event-codec
  (sinopia-codec
   :name 'ponteggio-event-codec
   :parse #'ponteggio-event--parse
   :render #'ponteggio-event--render
   :gen (sinopia-gen-one-of
         (list (sinopia-gen-element (list (ponteggio-event-start) (ponteggio-event-compact)
                                          (ponteggio-event-end)))
               (sinopia-gen-map #'ponteggio-event-prompt (sinopia-gen-string "ab \nè"))
               (sinopia-gen-map #'ponteggio-event-stop (sinopia-gen-string "ab \nè"))
               (sinopia-gen-map
                (pcase-lambda (`(,make ,tool ,input)) (funcall make tool input))
                (sinopia-gen-tuple
                 (list (sinopia-gen-element (list #'ponteggio-event-permission #'ponteggio-event-tool))
                       (sinopia-gen-element '("Bash" "Edit" "Write" "mcp__files__read"))
                       (sinopia-gen-element
                        '(nil ((command . "rm -rf \"build\"\nls") (timeout . 5))
                              ((file_path . "/w/api/a.el") (content . "é\n"))
                              ((edits . [((old . "a") (new . "b"))])))))))
               (sinopia-gen-map #'ponteggio-event-notice
                                (sinopia-gen-element (append ponteggio-garzone-asking
                                                             '("idle_prompt" "auth_success")))))))
  "An event of a garzone: the JSON a hook of Claude Code is given, and the event.
Of the JSON only what says the event is read.  An event it is not listened to
is not read, and neither is one that lacks the field that says it.")

;;;; From a hook to what is told

(defun ponteggio-event-told (event)
  "What EVENT, of a hook, says in the language of every garzone: a list.
An agent in its terminal does not say when you answer.  The key you answer with
does, `ponteggio-garzone-hear-answer', and whatever comes after a request closes
it.  But a notification does not: if it asks, it is one more
request, and the first that was asked is the one that is said; if it does not,
it is nothing.  Nor is a summary: who worked works, and who was idle is idle.
A request has what the tool is given where ACP has it."
  (let ((closed (ponteggio-told-answered 'hook t)))
    (pcase-exhaustive event
      (`(start) (list (ponteggio-told-ready nil nil)))
      (`(compact) nil)
      (`(prompt ,text) (list closed (ponteggio-told-said text)))
      (`(tool ,tool ,input)
       (append (list closed)
               (and (not (string-empty-p tool))
                    (list (ponteggio-told-use tool (json-serialize input))))
               (list (ponteggio-told-result t ""))))
      (`(permission ,tool ,input)
       (list closed (ponteggio-told-ask 'hook tool `((toolCall (rawInput . ,input))))))
      (`(notice ,kind)
       (and (member kind ponteggio-garzone-asking) (list (ponteggio-told-ask 'hook nil nil))))
      (`(stop ,text)
       (append (and (not (string-blank-p text)) (list (ponteggio-told-reply text)))
               (list (ponteggio-told-done t))))
      (`(end) (list (ponteggio-told-end))))))

;;;; The way in

(defun ponteggio-garzone--read (codec payload)
  "The event that CODEC reads in PAYLOAD, what an agent hands, in base64: a result."
  (pcase (sinopia-try (lambda () (decode-coding-string (base64-decode-string payload) 'utf-8)))
    (`(ok ,json) (sinopia-codec-read codec json))
    (failed failed)))

(defun ponteggio-garzone--told (buffer payload)
  "What the garzone in BUFFER tells with PAYLOAD, read by its codec: a result.
An agent without a codec tells nothing: nobody reads what is handed for it."
  (pcase (ponteggio-garzone--agent (buffer-local-value 'ponteggio-buffer-what buffer))
    (`(agent ,_ ,_ ,(and codec (guard codec)) ,_) (ponteggio-garzone--read codec payload))
    (_ (sinopia-err "No codec reads what this agent tells"))))

(defun ponteggio-garzone-event (token payload)
  "Take an event from the garzone TOKEN started: PAYLOAD is its JSON, in base64.
It is what the hooks call, with emacsclient.  An event that is not read, or of a
run that is past, changes nothing.  The answer is nil: a hook has nothing to
hear."
  (when-let* ((buffer (ponteggio-garzone-of-token token)))
    (pcase (ponteggio-garzone--told buffer payload)
      (`(ok ,event) (ponteggio-state-tell buffer (ponteggio-event-told event)))))
  nil)

;;;; Your answer, in its terminal

;; An agent in its terminal says when it asks, and when the tool has finished: between the two,
;; as long as the tool runs, it says nothing, and it would seem to wait still.  But the answer is
;; a key, and Emacs is who gives it to the program.

(defconst ponteggio-garzone-answers
  '(?\r return 27 escape backtab ?1 ?2 ?3 ?4 ?5 ?6 ?7 ?8 ?9)
  "The keys that answer what an agent asks in its terminal, as events.
Claude Code and Qwen Code ask with a list: a number, or RET, chooses, ESC says
no, and S-TAB yes for the session.  The arrows only move.")

(defconst ponteggio-garzone-typing
  '(eat-self-input vterm--self-insert vterm-send-return vterm-send-escape term-send-raw)
  "The commands that give the key one types to the program of a terminal.
One of another command, as when one reads back, is for Emacs.")

(defun ponteggio-garzone-hear-answer ()
  "Take the key just given to the garzone here as your answer, if it asks.
For `post-command-hook', in the buffer of a terminal.  If it still asks, as when
there is another request after that one, its next hook says so."
  ;; shortcut: a number typed in the reason of a no counts as the answer, a little before it is
  ;; given; one is there, looking at it.  To be read from the screen if it is ever not enough.
  (when (and (memq this-command ponteggio-garzone-typing)
             (memq last-command-event ponteggio-garzone-answers)
             (assq 'ask ponteggio-buffer-pending))
    (ponteggio-state-tell (current-buffer) (list (ponteggio-told-answered 'hook t)))))

;; It stays when the mode of the buffer changes, as what the buffer is does.
(put 'ponteggio-garzone-hear-answer 'permanent-local-hook t)

;;;; What the agent is given

(defconst ponteggio-garzone-hook-command
  (concat "[ -z \"$PONTEGGIO_TOKEN\" ] || "
          "{ printf '(ponteggio-garzone-event \"%s\" \"' \"$PONTEGGIO_TOKEN\"; "
          "base64 | tr -d '\\n'; printf '\")'; } | "
          "\"${PONTEGGIO_EMACSCLIENT:-emacsclient}\" --eval > /dev/null 2>&1 || true")
  "The command of every hook: it hands the event to Emacs, and says nothing.
The event comes on the standard input and goes in base64, where no character
needs care in a string of Lisp.  It goes to emacsclient on its standard input
too: an event has in it what a tool is to write, and an argument has a limit.
Outside a garzone it does nothing; and whatever happens it ends well and prints
nothing, so that it decides nothing for Claude Code.")

(defconst ponteggio-garzone--hook
  `((type . "command") (command . ,ponteggio-garzone-hook-command) (timeout . 5))
  "A hook, as the settings want it: the command, and five seconds to run it.")

(defun ponteggio-garzone-settings (events)
  "The settings that make an agent tell EVENTS, names of hooks: JSON.
One hook for each, all with the same command, `ponteggio-garzone-hook-command'.
It is the form Claude Code wants, and Qwen Code after it."
  (json-serialize
   `((hooks . ,(seq-map (lambda (event)
                          (cons (intern event)
                                (vector `((hooks . ,(vector ponteggio-garzone--hook))))))
                        events)))))

;;;; Agents

(defun ponteggio-agent (command launch codec &optional session)
  "An agent: what Ponteggio needs to know of a program that writes code.
COMMAND is the program and its arguments, a list of strings.  LAUNCH takes
COMMAND and gives (ARGUMENTS . ENVIRONMENT): what to run, and what to add to
the environment, so that the agent hands its events to
`ponteggio-garzone-hook-command'.  CODEC reads what it hands into a
`ponteggio-event', or is nil if it hands nothing.  Those are of the agent in
its terminal.  SESSION is of the
agent without it, a `ponteggio-session', or nil if it has none."
  (list 'agent command launch codec session))

(defun ponteggio-session (command tells)
  "How an agent is without its terminal: COMMAND, which speaks ACP.
COMMAND is the program and its arguments, a list of strings.  TELLS is what it
can tell, the tags of `ponteggio-told' it gives: what a view of the session can
count on."
  (list 'session command tells))

(defun ponteggio-agent-claude-launch (command)
  "How Claude Code is started so that it tells: the hooks, with --settings.
Nothing is written in its files."
  (list (append command
                (list "--settings"
                      (ponteggio-garzone-settings (seq-map #'car ponteggio-garzone-hooks))))))

(defun ponteggio-agent-qwen-launch (command)
  "How Qwen Code is started so that it tells: the hooks, as its system defaults.
It has no --settings: it reads the file QWEN_CODE_SYSTEM_DEFAULTS_PATH names,
below every other of its settings.  The file is Ponteggio's, among those of
Emacs; nothing is written in the files of Qwen Code."
  ;; shortcut: system defaults of one's own in /etc/qwen-code are not read by a garzone;
  ;; merge them into the file when someone has them.
  (let ((file (expand-file-name (locate-user-emacs-file "ponteggio-qwen.json"))))
    (write-region (ponteggio-garzone-settings
                   (remove "Interrupt" (seq-map #'car ponteggio-garzone-hooks)))
                  nil file nil 'silent)
    (list command (concat "QWEN_CODE_SYSTEM_DEFAULTS_PATH=" file))))

(defun ponteggio-agent-plain-launch (command)
  "How a program that tells nothing is started: as it is, COMMAND and no more."
  (list command))

(defcustom ponteggio-agents
  (list (cons 'claude (ponteggio-agent '("claude") #'ponteggio-agent-claude-launch
                                       ponteggio-event-codec
                                       ;; Claude Code speaks ACP through its adapter; it has no
                                       ;; plan to tell, and it tells its helpers.
                                       (ponteggio-session
                                        '("claude-agent-acp")
                                        '(ready mode said reply use result note ask answered done end
                                                change helper aside helped goal reached))))
        (cons 'qwen (ponteggio-agent '("qwen") #'ponteggio-agent-qwen-launch
                                     ponteggio-event-codec
                                     ;; Its helpers it does not say whose they are.
                                     (ponteggio-session
                                      '("qwen" "--acp")
                                      '(ready mode said reply use result note ask answered done end
                                              change plan goal reached))))
        ;; The agent that is not there: a shell, which tells nothing and is given nothing.
        (cons 'shell (ponteggio-agent (list shell-file-name) #'ponteggio-agent-plain-launch
                                      nil)))
  "The agents a garzone can be: an alist from a name to a `ponteggio-agent'.
A name is a symbol.  Another agent, or one of these with other arguments, is
another entry; and so is any program one wants in a terminal, as `shell' is."
  :type '(alist :key-type symbol :value-type sexp)
  :group 'ponteggio)

(defcustom ponteggio-garzone-agent 'claude
  "The agent `ponteggio-garzone' starts when it is not told which.
A name of `ponteggio-agents'."
  :type 'symbol
  :group 'ponteggio)

(defun ponteggio-garzone--agent (what)
  "The agent of WHAT, or nil if `ponteggio-agents' has none of its name.
A buffer like any other is no garzone, and has no agent."
  (pcase what (`(garzone ,_ ,name . ,_) (alist-get name ponteggio-agents))))

(defun ponteggio-garzone--client ()
  "The emacsclient of this Emacs: the one beside it, or the one that is found."
  (let ((beside (expand-file-name "emacsclient" invocation-directory)))
    (if (file-executable-p beside)
        beside
      (or (executable-find "emacsclient") "emacsclient"))))

(defun ponteggio-garzone-environment-of (directory)
  "The environment Emacs gives a buffer in DIRECTORY, as a `process-environment'.
It is the environment of an agent that works there: whatever gives one to the
buffers of a directory, as envrc gives them that of its .envrc, gives it to the
agent too, and Ponteggio need not know what it is."
  ;; The modes of a buffer turn on when it has a major mode: so a buffer with none.
  (let ((buffer (generate-new-buffer " *ponteggio-environment*")))
    (unwind-protect
        (with-current-buffer buffer
          (setq-local default-directory (file-name-as-directory directory))
          (fundamental-mode)
          process-environment)
      (kill-buffer buffer))))

(defun ponteggio-garzone--environment (token directory)
  "The environment of a garzone in DIRECTORY that TOKEN starts.
It is the environment of a buffer there, with what a hook needs to reach this
Emacs, and what `ponteggio-garzone-environment' changes.  Where to find this
Emacs is said only if it is a server; and then an emacsclient started in the
terminal, as an editor is by a program, finds this Emacs too."
  (append ponteggio-garzone-environment
          (list (concat "PONTEGGIO_TOKEN=" token)
                (concat "PONTEGGIO_EMACSCLIENT=" (ponteggio-garzone--client)))
          (and server-process
               (list (if server-use-tcp
                         (concat "EMACS_SERVER_FILE="
                                 (expand-file-name server-name server-auth-dir))
                       (concat "EMACS_SOCKET_NAME="
                               (expand-file-name server-name server-socket-dir)))))
          (ponteggio-garzone-environment-of directory)))

;;;; The effect

(defun ponteggio-garzone-term (arguments)
  "Make the current buffer a `term' that runs ARGUMENTS.
It is the terminal that Emacs has.  One that draws better is a function like
this one, in `ponteggio-garzone-terminal'."
  (require 'term)
  (term-mode)
  (term-exec (current-buffer) (buffer-name) (car arguments) nil (cdr arguments))
  (term-char-mode))

(defun ponteggio-garzone-vterm (arguments)
  "Make the current buffer a vterm that runs ARGUMENTS.
It is the terminal of the package vterm, which has to be installed: it draws
better than `term', and faster.  For `ponteggio-garzone-terminal'."
  (unless (require 'vterm nil t)
    (user-error "The package vterm is not installed"))
  ;; vterm gives its command to a shell: a line, not a list.
  (let ((vterm-shell (mapconcat #'shell-quote-argument arguments " ")))
    (vterm-mode))
  ;; The buffer stays when who works there has ended: it says so, and is started again.
  ;; vterm asks its option when the process ends, and not in this buffer.
  (let* ((process (get-buffer-process (current-buffer)))
         (sentinel (process-sentinel process)))
    (set-process-sentinel process
                          (lambda (process change)
                            (let ((vterm-kill-buffer-on-exit nil))
                              (funcall sentinel process change))))))

;; shortcut: a remedy for a fault of eat 0.9.4, that uses two of its private variables; it goes
;; when eat follows a window that a tab gives back.
(defvar eat-terminal)
(defvar eat--semi-char-mode)
(defvar eat--char-mode)

(defun ponteggio-garzone-eat-follow (window)
  "Keep WINDOW, that shows an eat terminal, on the cursor of its program.
While the keys go to the program, that is: with \\`C-c C-e' one reads back.
eat follows only a window whose point is on the cursor, and a tab one comes
back to, or a terminal opened again, has the point where it was."
  (with-current-buffer (window-buffer window)
    (when (and eat-terminal
               (or eat--semi-char-mode eat--char-mode)
               (not (region-active-p)))   ; the mouse is selecting
      (let ((cursor (marker-position (eat-term-display-cursor eat-terminal))))
        (unless (= (window-point window) cursor)
          (set-window-start window (eat-term-display-beginning eat-terminal))
          (set-window-point window cursor))))))

(defun ponteggio-garzone-eat (arguments)
  "Make the current buffer an eat terminal that runs ARGUMENTS.
It is the terminal of the package eat, which has to be installed: all in Lisp,
it draws better than `term'.  For `ponteggio-garzone-terminal'."
  (unless (require 'eat nil t)
    (user-error "The package eat is not installed"))
  (eat-mode)
  (add-hook 'pre-redisplay-functions #'ponteggio-garzone-eat-follow nil t)
  (eat-exec (current-buffer) (buffer-name) (car arguments) nil (cdr arguments)))

(defun ponteggio-garzone--watch (buffer)
  "Make the end of the program in BUFFER the end of its garzone.
An agent tells that its session ends; one that is killed, or fails, does not."
  (let* ((process (get-buffer-process buffer))
         (theirs (and process (process-sentinel process)))
         (ended (lambda ()
                  (when (buffer-live-p buffer)
                    (ponteggio-state-tell buffer (list (ponteggio-told-end)))))))
    (if (not process)
        (funcall ended)
      (set-process-sentinel process (lambda (process change)
                                      (funcall theirs process change)
                                      (unless (process-live-p process) (funcall ended)))))))

(defun ponteggio-garzone-open (name what &optional show)
  "Open WHAT, a garzone, in a terminal named NAME, and give its buffer.
The buffer says what it is, as `ponteggio-snapshot-read' reads it.  This is
where an agent is started.  It finds in its environment what its hooks need,
and the buffer has the token they say.  For an agent that tells, Emacs has to
be a server.  SHOW, if given, is called with the buffer before the terminal
starts, to show it: the terminal is born as large as the window it is in."
  (pcase-let* ((`(garzone ,_ ,agent ,space . ,_) what)
               (`(agent ,command ,launch ,codec ,_)
                (or (ponteggio-garzone--agent what)
                    (user-error "No agent named %s in `ponteggio-agents'" agent)))
               (`(,arguments . ,environment)
                (cond
                 ((not launch)
                  (user-error (substitute-command-keys
                               "The agent %s has no terminal: \\[ponteggio-sessione] opens it in text")
                              agent))
                 ((and codec (not server-process))
                  (user-error
                   "Emacs is not a server, so the agent could not tell: M-x server-start"))
                 (t (funcall launch command))))
               (token (ponteggio-garzone-new-token))
               (environment (append environment
                                    (ponteggio-garzone--environment token space)))
               (buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      (setq-local default-directory (ponteggio-folder what)))
    (when show
      (funcall show buffer))
    ;; Where it is shown, or here: a terminal takes its size from the selected window, once,
    ;; as it starts, and what the window does to it before it runs is lost.
    (with-selected-window (or (get-buffer-window buffer) (selected-window))
      (with-current-buffer buffer
        (condition-case failure
            ;; A new buffer has no environment of its own: the binding is of the one every
            ;; buffer has, and the terminal finds it.
            (let ((process-environment environment))
              (funcall ponteggio-garzone-terminal arguments))
          (error (kill-buffer buffer)
                 (signal (car failure) (cdr failure))))
        ;; The text is of the program: Emacs marks a no-break space as in a file one edits.
        (setq-local nobreak-char-display nil)
        (setq-local ponteggio-garzone-token token)
        (ponteggio-pontata-mark what)))
    ;; Only an agent that tells has a state: a terminal has none, and is no garzone.
    (when codec
      (with-current-buffer buffer
        (add-hook 'post-command-hook #'ponteggio-garzone-hear-answer nil t))
      (ponteggio-state-begin buffer)
      (ponteggio-garzone--watch buffer))
    buffer))

;; Who opens a garzone asks the same, whatever the command: where, and with a prefix argument
;; which agent.  In what way one speaks to it, and if it is on a worktree, the command says.

(defun ponteggio-project-here ()
  "The root of the project one is in, or nil if there is none.
After \\[project-switch-project] it is the one chosen there."
  (and-let* ((project (project-current))) (project-root project)))

(defun ponteggio-space-here ()
  "The space one means where one is, to propose it.
One that was chosen, with \\[project-switch-project], before all.  Then on the list that at
point; in the worktree of a garzone, its space; or else the project."
  (or (and (bound-and-true-p project-current-directory-override) (ponteggio-project-here))
      (and (derived-mode-p 'ponteggio-list-mode) (ponteggio-list-space))
      (seq-some (pcase-lambda (`((garzone ,_ ,_ ,space ,_ ,worktree) . ,_))
                  (and worktree (string-prefix-p worktree (expand-file-name default-directory)) space))
                (ponteggio-snapshot-all (ponteggio-snapshot-read)))
      (ponteggio-project-here)))

(defun ponteggio-read-directory ()
  "Ask where to open a garzone: the space one means here is proposed."
  (read-directory-name "Garzone in: " (ponteggio-space-here)))

(defun ponteggio-read-agent ()
  "The agent to open: the usual one, or with a prefix argument the one asked for."
  (if current-prefix-arg
      (intern (completing-read (format-prompt "Agent" ponteggio-garzone-agent)
                               (seq-map #'car ponteggio-agents) nil t nil nil
                               (symbol-name ponteggio-garzone-agent)))
    ponteggio-garzone-agent))

;;;###autoload
(defun ponteggio-garzone (directory &optional agent)
  "Open a garzone in DIRECTORY: a terminal with AGENT; go to it.
AGENT is a name of `ponteggio-agents', and `ponteggio-garzone-agent' when it is
not said.  Interactively it asks where, and the project one is in is proposed;
with a prefix argument it asks which agent too."
  (interactive
   (list (ponteggio-read-directory) (ponteggio-read-agent)))
  (let ((what (ponteggio-garzone-new (or agent ponteggio-garzone-agent) directory
                                     (ponteggio-channel-terminal))))
    (ponteggio-garzone-open (ponteggio-garzone-name what) what #'ponteggio-go)))

(defun ponteggio-terminal--here ()
  "The directory whose terminal one means: the project one is in, or where one is."
  (or (ponteggio-project-here) default-directory))

(defun ponteggio-terminal--of (directory)
  "The buffer of the terminal of DIRECTORY that runs, or nil if there is none."
  (let ((space (file-name-as-directory (expand-file-name directory))))
    (seq-find (lambda (buffer)
                (and (equal (cddr (buffer-local-value 'ponteggio-buffer-what buffer))
                            (list 'shell space (ponteggio-channel-terminal) nil))
                     (get-buffer-process buffer)))
              (buffer-list))))

;;;###autoload
(defun ponteggio-terminal (directory &optional another)
  "Go to the terminal of DIRECTORY: a shell, and no agent.
If there is none it is opened, as the garzone of the agent `shell'.  With
ANOTHER, one more is opened.  Interactively DIRECTORY is the project one is in,
or where one is, and ANOTHER the prefix argument."
  (interactive (list (ponteggio-terminal--here) current-prefix-arg))
  (let ((directory (file-name-as-directory (expand-file-name directory)))
        (there (ponteggio-terminal--of directory)))
    (if (and there (not another))
        (ponteggio-go there)
      (ponteggio-garzone directory 'shell))))

(defun ponteggio-garzone--running ()
  "The buffers of the garzoni whose program runs."
  (seq-filter (lambda (buffer)
                (and (equal (nth 4 (buffer-local-value 'ponteggio-buffer-what buffer))
                            (ponteggio-channel-terminal))
                     (get-buffer-process buffer)))
              (buffer-list)))

(defun ponteggio-terminal-input (text)
  "TEXT as a terminal takes it typed: each of its lines, and a return after each.
A return is what the key sends, and what a program that reads keys waits for."
  (concat (string-replace "\n" "\r" (string-trim-right text "\n+")) "\r"))

;;;###autoload
(defun ponteggio-send (text &optional buffer)
  "Send TEXT to the terminal of the project one is in, as if typed there.
One stays where one is.  With BUFFER, to the garzone in that buffer, whoever
works there: a line sent to an agent is a message for it.  Interactively TEXT
is the region, or the line one is on, and with a prefix argument it asks which
garzone."
  (interactive
   (list (if (use-region-p)
             (buffer-substring-no-properties (region-beginning) (region-end))
           (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
         (and current-prefix-arg
              (completing-read "Send to: "
                               (seq-map #'buffer-name (ponteggio-garzone--running)) nil t))))
  (let ((target (or (if buffer (get-buffer buffer) (ponteggio-terminal--of (ponteggio-terminal--here)))
                    (user-error "No terminal runs here: `ponteggio-terminal' opens it"))))
    (when-let* ((why (ponteggio-deaf target))) (user-error "%s" why))
    (process-send-string (get-buffer-process target) (ponteggio-terminal-input text))))

;;;###autoload
(defun ponteggio-garzone-again ()
  "Start again the agent of the buffer one is on, when it has ended.
Of a garzone: the same agent in the same directory, in a new terminal that
takes the name, the columns and the window of the old one, and who it is.  It is
a new session: what the agent remembers of the old one is its own affair.  Of a
session: the agent takes it up again, in the buffer it was in.  If no window
shows it, none does after."
  (interactive)
  (when (get-buffer-process (current-buffer))
    (user-error "The agent still runs here"))
  (pcase ponteggio-buffer-what
    ((pred ponteggio-text-p) (ponteggio-sessione-run (current-buffer)))
    ((and `(garzone . ,_) what)
     (let* ((old (current-buffer))
            (name (buffer-name))
            (window (get-buffer-window old t)))
       ;; In the window of the old one, as it was.
       (with-current-buffer (ponteggio-garzone-open
                             name what (and window
                                            (lambda (buffer)
                                              (with-selected-window window (switch-to-buffer buffer)))))
         (kill-buffer old)
         (rename-buffer name))))
    (_ (user-error "No agent to start again here"))))

(keymap-set ponteggio-command-map "g" #'ponteggio-garzone)
(keymap-set ponteggio-command-map "t" #'ponteggio-terminal)
(keymap-set ponteggio-command-map "s" #'ponteggio-send)
(keymap-set ponteggio-command-map "G" #'ponteggio-garzone-again)

(provide 'ponteggio-garzone)
;;; ponteggio-garzone.el ends here
