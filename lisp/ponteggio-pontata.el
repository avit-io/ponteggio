;;; ponteggio-pontata.el --- Who works in a space, and who waits for you  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A pontata is the band of a fresco painted from one level of the scaffold.  Here it is the
;; work of a space: the buffers where an agent works, and the state of each.  What a buffer is
;; is a sum: a garzone, a terminal where an agent works, or a session, an agent without its
;; terminal.  The state is a sum too: idle, working, waiting for you, gone.  Here the state is
;; only read and shown; how it gets there is in `ponteggio-garzone' and `ponteggio-sessione'.
;;
;; Ponteggio says which buffer, never where.  It shows one as `C-x b' does: where a window
;; shows it, or in the window one is in; what is just opened too, as `find-file' does.
;; `display-buffer-alist' says otherwise if one wants; and Ponteggio remembers no layout, as
;; Emacs does not, but for the one each tab keeps.  Split, close, `C-x 1': nothing of Ponteggio
;; is lost, since nothing of it is in a window.
;;
;; Nothing is kept here between one command and the next: Emacs keeps it.  What a buffer is and
;; its state are on the buffer; which ones are shown are the windows.  A command reads them into
;; a value, `ponteggio-snapshot-read', and what it decides is a function of that value.
;;
;; An agent's buffer says three things of itself: what it is, where it works, and how it is.
;; Where it works is its space: the directory where it was opened, fixed when the buffer is.
;; Its tools are those Emacs gives that directory, with envrc those of its flake: Ponteggio
;; does not choose them.  A file, or any other buffer, is Emacs's: it has no
;; space, and Ponteggio does not know it.  How each garzone is, is read from the agents, of
;; every space: the line says how many wait for you, the list `*Ponteggio*' says them all, and
;; `ponteggio-next' goes to who waits, and then to who has finished unseen.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)

(defgroup ponteggio nil
  "Agents in Emacs buffers, and who waits for you."
  :group 'tools
  :prefix "ponteggio-")

;;;; What a buffer is, and its state

;; How one speaks to a garzone: in the terminal of its agent, or in text, in a buffer of Emacs.
;; CONVERSATION is what the agent remembers, by the name it gives it; nil until it gives one.
(sinopia-defdata ponteggio-channel
  (terminal)
  (text conversation))

;; Who a garzone is.  ID is a string that no other has: it has it as it opens, and keeps it.
;; Its name is not here: it is that of the buffer, it can change, and it is for who reads.
;; AGENT is a name of `ponteggio-agents', SPACE the directory it was opened in, and CHANNEL a
;; `ponteggio-channel'.  WORKTREE is the directory it works in, if that is not the space but a
;; worktree of it, or nil.  Nothing of it changes, but for the conversation, which is the agent's
;; to give.  It is what is needed to start it again.
(sinopia-defdata ponteggio-what
  (garzone id agent space channel worktree))

;; Idle: it has finished, or has not begun.  Working: leave it.  Waiting: it cannot go on
;; without you; TOOL is the name of what it asks leave to use, or nil if it asks something
;; else.  Gone: nobody is there any more.
(sinopia-defdata ponteggio-state
  (idle)
  (working)
  (waiting tool)
  (gone))

;; When it stopped working, and whether you know.  Never: it works, or has not begun.  Unseen: it
;; stopped at TIME, and no window has shown it since.  It is beside the state, and not in it: the
;; state is what the agent tells, and this is what you have looked at.
(sinopia-defdata ponteggio-finished
  (never)
  (unseen time)
  (seen time))

(defun ponteggio-finished-after (finished before after time)
  "FINISHED after the state went from BEFORE to AFTER, at TIME.
Who worked and works no more has finished, whether it is idle or gone, and it is
to be seen.  Who works, or has just begun, or begins again, has finished
nothing.  A nil BEFORE is that of one that has just begun."
  (let ((works (lambda (state) (memq (car state) '(working waiting)))))
    (cond ((funcall works after) (ponteggio-finished-never))
          ((funcall works before) (ponteggio-finished-unseen time))
          ((and (memq (car before) '(nil gone)) (eq (car after) 'idle)) (ponteggio-finished-never))
          (t finished))))

(defface ponteggio-unseen '((t :inherit bold))
  "The face of the mark of an agent that has finished, and that you have not seen."
  :group 'ponteggio)

(defface ponteggio-waiting '((t :inherit warning))
  "The face of the mark of an agent that waits for you."
  :group 'ponteggio)

(defun ponteggio-state-mark (state)
  "The mark of STATE in a line: a character, or none.
A star for one that works, an exclamation mark for one that waits, a tilde for
one that is gone; nothing for one that is idle, or that has no state."
  (pcase state
    (`(working) "*")
    (`(waiting ,_) (propertize "!" 'face 'ponteggio-waiting))
    (`(gone) "~")
    (_ "")))

(defvar-local ponteggio-buffer-what nil
  "What the buffer is, a `ponteggio-what'; nil for a buffer like any other.
Who opens the buffer sets it, as `ponteggio-garzone-open' does.")

(defvar-local ponteggio-buffer-state nil
  "The state of who works in the buffer, a `ponteggio-state'; nil if nobody does.
It changes where the events of its agent are taken, and only there.")

(defvar-local ponteggio-garzone-token nil
  "What tells the run of the agent in the buffer from the ones before it: a string.
Started again it has another: so what a process that is past still tells is
known, and is not of the one that runs now.")

(defun ponteggio-garzone-new-token ()
  "A string that was not given before, for a garzone or for a run of it."
  (format "%d-%s-%x" (emacs-pid) (format-time-string "%s%N") (random most-positive-fixnum)))

(defun ponteggio-garzone-new (agent directory channel &optional worktree)
  "Who a garzone of AGENT in DIRECTORY is, spoken to by CHANNEL: one more.
WORKTREE, if given, is where it works.  A value: `ponteggio-garzone-open' and
`ponteggio-sessione-open' open it."
  (let ((folder (lambda (directory) (file-name-as-directory (expand-file-name directory)))))
    (ponteggio-what-garzone (ponteggio-garzone-new-token) agent (funcall folder directory) channel
                            (and worktree (funcall folder worktree)))))

(defun ponteggio-folder (what)
  "The directory the garzone WHAT works in: its worktree, or its space."
  (pcase-let ((`(garzone ,_ ,_ ,space ,_ ,worktree) what))
    (or worktree space)))

(defun ponteggio-garzone-name (what)
  "The name Ponteggio gives the buffer of the garzone WHAT, as it opens it.
You can change it, as that of every buffer."
  (pcase-let ((`(garzone ,_ ,agent ,space . ,_) what))
    (format "%s: %s" agent (file-name-nondirectory (directory-file-name space)))))

(defun ponteggio-garzone-id (buffer)
  "The id of the garzone in BUFFER, or nil if none is there."
  (pcase (buffer-local-value 'ponteggio-buffer-what buffer) (`(garzone ,id . ,_) id)))

(defun ponteggio-conversation (buffer)
  "The conversation of the garzone in BUFFER, as its agent calls it, or nil."
  (pcase (buffer-local-value 'ponteggio-buffer-what buffer)
    (`(garzone ,_ ,_ ,_ (text ,conversation) ,_) conversation)))

(defun ponteggio-text-p (what)
  "Say whether WHAT is a garzone one speaks to in text."
  (pcase what (`(garzone ,_ ,_ ,_ (text ,_) ,_) t)))

(defun ponteggio-garzone-of-token (token)
  "The buffer of the garzone that TOKEN started, or nil if TOKEN is past.
Who tells of a garzone knows it by this, not by its buffer."
  (and token
       (seq-find (lambda (buffer) (equal (buffer-local-value 'ponteggio-garzone-token buffer) token))
                 (buffer-list))))

(defun ponteggio-garzone-of-id (id)
  "The buffer of the garzone ID, or nil if it is closed.
Who has to find a garzone again keeps its id: its name can change."
  (and id
       (seq-find (lambda (buffer) (equal (ponteggio-garzone-id buffer) id))
                 (buffer-list))))

;; What a buffer is does not change with its mode.
(put 'ponteggio-garzone-token 'permanent-local t)
(put 'ponteggio-buffer-what 'permanent-local t)
(put 'ponteggio-buffer-state 'permanent-local t)

;;;; The buffer tells
;;
;; An agent is a buffer, and the buffer says it: a minor mode, `ponteggio-agent-mode', which
;; shows the mark of its state in its own mode line, as any mode shows what it is.  When the
;; state changes the buffer tells it, with `ponteggio-state-functions'; the line of
;; `ponteggio-mode' and the message when one begins to wait are two who listen, and who wants
;; a notification adds one.  The state changes in one place, `ponteggio-state-set'.

(defvar-local ponteggio-buffer-pending nil
  "What is open for the garzone in the buffer: its turn, its requests, its helpers.
As `ponteggio-state-after' has it.")

(defvar-local ponteggio-buffer-known nil
  "What is known of the garzone in the buffer: what you said to it, what it does...
As `ponteggio-known-after' has it.")

(defvar-local ponteggio-buffer-finished nil
  "When the garzone here finished, and if you know: a `ponteggio-finished'.
Nil is as never.  It changes with its state, and when a window shows it.")

(put 'ponteggio-buffer-finished 'permanent-local t)
(put 'ponteggio-buffer-pending 'permanent-local t)
(put 'ponteggio-buffer-known 'permanent-local t)

(defun ponteggio-known (key &optional buffer)
  "What is known, by KEY, of the garzone in BUFFER, or in this one; or nil.
The keys are those of `ponteggio-known-after'."
  (alist-get key (buffer-local-value 'ponteggio-buffer-known (or buffer (current-buffer)))))

(defun ponteggio-agent-lighter ()
  "What the mode line of an agent's buffer says of it: its name, and its mark."
  (concat " Agent" (ponteggio-state-mark ponteggio-buffer-state)))

(define-minor-mode ponteggio-agent-mode
  "The buffer is one where an agent works, and its mode line says how it is.
After its name the mark of its state: * works, ! waits for you, ~ gone.  It is
turned on by who opens the buffer, with `ponteggio-pontata-mark'."
  :lighter (:eval (ponteggio-agent-lighter))
  :group 'ponteggio)

(put 'ponteggio-agent-mode 'permanent-local t)

(defun ponteggio-pontata-mark (what)
  "Make the current buffer an agent's: it is WHAT, a `ponteggio-what', and says so."
  (setq-local ponteggio-buffer-what what)
  ;; Emacs says when a window comes to show it, also with its tab.  Only of this buffer is it
  ;; asked: for who opens a file nothing is different.
  (add-hook 'window-buffer-change-functions #'ponteggio-finished-look-soon nil t)
  (ponteggio-agent-mode 1))

(defun ponteggio-state-redraw (_buffer _before _after)
  "Draw the mode lines again: an agent has changed.
For `ponteggio-state-functions'."
  (force-mode-line-update t))

(defun ponteggio-state-say (buffer before after)
  "Say in the echo area that the agent in BUFFER waits for you, as it begins to.
BEFORE and AFTER are its states.  For `ponteggio-state-functions'."
  (when (and (eq (car after) 'waiting) (not (eq (car before) 'waiting)))
    (let ((asks (ponteggio-brief
                 (ponteggio-asked-words (buffer-local-value 'ponteggio-buffer-pending buffer) after
                                        (ponteggio-folder-of buffer)))))
      (message "%s waits for you%s" (buffer-name buffer)
               (if (string-empty-p asks) "" (concat ": " asks))))))

(defvar ponteggio-state-functions (list #'ponteggio-state-redraw #'ponteggio-state-say)
  "Who listens when the state of an agent changes.
Each is called with the buffer of the agent, the state before and the one
after, `ponteggio-state' values; the one before is nil when the agent has just
begun.  Called in that buffer.")

(defvar ponteggio-known-functions nil
  "Who listens when what is open for a garzone, or known of it, changes.
And when you have seen that it has finished.  Each is called with its buffer, in
that buffer, and after those of `ponteggio-state-functions'.")

(defun ponteggio-state-set (buffer state)
  "Make STATE the state of the agent in BUFFER, and tell it, if it changed.
This is the one place where the state of an agent changes."
  (with-current-buffer buffer
    (let ((before ponteggio-buffer-state))
      (setq-local ponteggio-buffer-state state)
      (unless (equal before state)
        (setq-local ponteggio-buffer-finished
                    (ponteggio-finished-after ponteggio-buffer-finished before state (float-time)))
        (run-hook-with-args 'ponteggio-state-functions buffer before state)
        (ponteggio-finished-look)))))

(defun ponteggio-finished-look (&rest _)
  "Take the garzoni that have finished, and that a window shows, as seen.
While one is in the minibuffer what a window shows can be a preview, of a buffer
one passes over: one looks when that is over."
  (if (active-minibuffer-window)
      (add-hook 'minibuffer-exit-hook #'ponteggio-finished--look-after)
    (seq-do (lambda (buffer)
              (pcase (buffer-local-value 'ponteggio-buffer-finished buffer)
                ((and `(unseen ,time) (guard (get-buffer-window buffer 'visible)))
                 (with-current-buffer buffer
                   (setq-local ponteggio-buffer-finished (ponteggio-finished-seen time))
                   (run-hook-with-args 'ponteggio-known-functions buffer))
                 (force-mode-line-update t))))
            (buffer-list))))

(defun ponteggio-finished-look-soon (&rest _)
  "Look at what windows show, as soon as Emacs has done what it is doing.
For `window-buffer-change-functions'.  They are called as Emacs draws: the line,
changed then, would be drawn as it was until the next key."
  (run-at-time 0 nil #'ponteggio-finished-look))

;; It stays when the mode of the buffer changes, as what the buffer is does.
(put 'ponteggio-finished-look-soon 'permanent-local-hook t)

(defun ponteggio-finished--look-after ()
  "Look at what windows show, once the command that asked is done."
  (remove-hook 'minibuffer-exit-hook #'ponteggio-finished--look-after)
  (ponteggio-finished-look-soon))

(defun ponteggio-first-line (text)
  "The first line of TEXT that says something, or the empty string.
A fence of Markdown, which agents put around what a tool gave, says nothing."
  (or (seq-find (lambda (line) (not (or (string-blank-p line) (string-prefix-p "```" line))))
                (split-string text "\n"))
      ""))

(defun ponteggio-brief (text)
  "The first line of TEXT that says something, and of that what fits in a line."
  (truncate-string-to-width (ponteggio-first-line text) 160 nil nil "…"))

(defun ponteggio-deaf (buffer)
  "Why nothing can be said now to the garzone in BUFFER, in words; nil if it can.
In text it takes a turn at a time.  In a terminal it takes what is typed, also
when it waits: and then a line, and the return after it, would be your answer."
  (let ((state (car (buffer-local-value 'ponteggio-buffer-state buffer))))
    (if (ponteggio-text-p (buffer-local-value 'ponteggio-buffer-what buffer))
        (cond ((eq state 'gone) "No agent runs there: start it again")
              ;; What one said in a turn would end it twice.
              ((assq 'said (buffer-local-value 'ponteggio-buffer-pending buffer))
               "The agent is in a turn: wait for it, or C-c C-c stops it"))
      (cond ((not (get-buffer-process buffer)) "No program runs there: start it again")
            ((eq state 'waiting) "It waits for your answer: go to it and give it there")))))

;;;; What a tool is used for, in words

(defun ponteggio-tool-what (input)
  "What a tool is given in INPUT, the part of it that says most: a text.
INPUT is what an agent gives a tool: an object, as an alist or as its JSON.  A
command, a file, what is searched; or else the first text there is."
  (let* ((object (if (stringp input)
                     (ignore-errors (json-parse-string input :object-type 'alist :null-object nil))
                   input))
         (object (and (listp object) (seq-filter #'consp object)))
         (text (lambda (value)
                 (pcase value
                   ((and (pred stringp) (guard (not (string-blank-p value)))) value)
                   ;; A command can be the list of its words.
                   ((and (or (pred vectorp) (pred consp)) (guard (seq-every-p #'stringp value)))
                    (string-join value " "))))))
    (or (seq-some (lambda (key) (funcall text (alist-get key object)))
                  '(command file_path path notebook_path pattern query url description))
        (seq-some (lambda (field) (and (stringp (cdr field)) (funcall text (cdr field)))) object)
        "")))

(defun ponteggio-tool-words (tool what space)
  "How one reads that TOOL, a name or nil, is used for WHAT, in SPACE.
A file of SPACE is said from there.  What the name of the tool has in it
already, as some agents say it, is not said again."
  (let ((tool (or tool ""))
        (what (string-trim (if (and (not (string-empty-p space)) (not (equal what space)))
                               (string-remove-prefix space what)
                             what))))
    (cond ((or (string-empty-p what) (string-search what tool)) tool)
          ((string-blank-p tool) what)
          (t (concat tool ": " what)))))

(defun ponteggio-ask-words (ask space)
  "How one reads ASK, an event of `ponteggio-told', of a garzone in SPACE.
Its request has in it what the tool is to be given, where ACP has it."
  (pcase-let ((`(ask ,_ ,tool ,request) ask))
    (ponteggio-tool-words
     tool (ponteggio-tool-what (alist-get 'rawInput (alist-get 'toolCall request))) space)))

(defun ponteggio-asked-words (pending state space)
  "What a garzone in SPACE asks, in words: the first request of PENDING.
If there is none, what STATE says that it waits for; or the empty string."
  (pcase (list (assq 'ask pending) state)
    (`(nil (waiting ,(and tool (pred stringp)))) tool)
    (`(nil ,_) "")
    (`(,ask ,_) (ponteggio-ask-words ask space))))

;;;; Spaces

(defun ponteggio-space-of (buffer)
  "The space of the agent in BUFFER: the directory where it was opened.
nil for a buffer that is no agent: a file is Emacs's, and has none."
  (pcase (buffer-local-value 'ponteggio-buffer-what buffer) (`(garzone ,_ ,_ ,space . ,_) space)))

(defun ponteggio-folder-of (buffer)
  "The directory the agent in BUFFER works in, or the empty string if it is none."
  (if-let* ((what (buffer-local-value 'ponteggio-buffer-what buffer))) (ponteggio-folder what) ""))

(defun ponteggio-space-name (space)
  "The name of SPACE, a directory, as the line says it: its last part."
  (if space (file-name-nondirectory (directory-file-name space)) "-"))

;;;; Reading

(cl-defstruct (ponteggio-snapshot
               (:constructor ponteggio-snapshot--make)
               (:copier nil))
  "What a command may know of the garzoni and of the windows, as a value.
ALL are those who work, each (WHAT NAME STATE OPEN KNOWN FINISHED), in the one
order there is: by space and then by name.  WHAT is who it is, a `ponteggio-what';
OPEN is what is open, as `ponteggio-state-after' has it, and KNOWN is as
`ponteggio-known-after' has it; FINISHED is a `ponteggio-finished', or nil.  A
terminal is there too, with no state.
SELECTED is the id of the one one is on, or nil.  `ponteggio-snapshot' makes it."
  (all nil :read-only t)
  (selected nil :read-only t))

(defun ponteggio-snapshot--before-p (one other)
  "Say whether ONE of those who work comes before OTHER.
By the name of the space, as it is read, and by the space, as two can
have one name; and then by its own name."
  (let ((key (pcase-lambda (`((garzone ,_ ,_ ,space . ,_) ,name . ,_))
               (list (ponteggio-space-name space) space name))))
    (named-let before ((a (funcall key one)) (b (funcall key other)))
      (and a (or (string< (car a) (car b))
                 (and (equal (car a) (car b)) (before (cdr a) (cdr b))))))))

(cl-defun ponteggio-snapshot (&key all selected)
  "The snapshot of ALL, given in any order, and SELECTED."
  (ponteggio-snapshot--make :all (seq-sort #'ponteggio-snapshot--before-p all)
                            :selected selected))

(defun ponteggio-snapshot-read ()
  "Read the garzoni, and which one is on, into a snapshot."
  (ponteggio-snapshot
   :all (seq-keep (lambda (buffer)
                    (when-let* ((what (buffer-local-value 'ponteggio-buffer-what buffer)))
                      (list what (buffer-name buffer)
                            (buffer-local-value 'ponteggio-buffer-state buffer)
                            (buffer-local-value 'ponteggio-buffer-pending buffer)
                            (buffer-local-value 'ponteggio-buffer-known buffer)
                            (buffer-local-value 'ponteggio-buffer-finished buffer))))
                  (buffer-list))
   :selected (ponteggio-garzone-id (window-buffer (selected-window)))))

(defun ponteggio-snapshot-garzoni (snapshot)
  "The garzoni of SNAPSHOT, in its order: those with a state.
A terminal has none, and is not one."
  (seq-filter (pcase-lambda (`(,_ ,_ ,state . ,_)) state) (ponteggio-snapshot-all snapshot)))

(defun ponteggio-snapshot--sign (garzone)
  "What GARZONE, as a snapshot has it, has for you: `waiting', `unseen', or nil."
  (pcase garzone
    (`(,_ ,_ (waiting ,_) . ,_) 'waiting)
    (`(,_ ,_ ,_ ,_ ,_ (unseen ,_)) 'unseen)))

(defun ponteggio-snapshot-calling (snapshot)
  "The ids of the garzoni of SNAPSHOT that have something for you, the next first.
Those that wait, and then those that have finished and you have not seen: a
ring, each in the one order.  On one that waits, the next is the one after it in
the ring, so that who waits, and is left waiting, does not hide the others.  On
anything else it is one that waits, the first after where one is."
  (let* ((from (lambda (at ring)
                 (if at (append (seq-drop ring (1+ at)) (seq-take ring (1+ at))) ring)))
         (with (lambda (sign garzoni)
                 (seq-keep (lambda (one) (and (eq (ponteggio-snapshot--sign one) sign) (cadar one)))
                           garzoni)))
         (all (ponteggio-snapshot-all snapshot))
         (selected (ponteggio-snapshot-selected snapshot))
         (around (funcall from (seq-position (seq-map #'cadar all) selected) all))
         (unseen (funcall with 'unseen around))
         (waiting (funcall with 'waiting all)))
    (if (member selected waiting)
        (funcall from (seq-position waiting selected) (append waiting unseen))
      (append (funcall with 'waiting around) unseen))))

(defun ponteggio-snapshot--count (garzoni)
  "How many of GARZONI, as a snapshot has them, have something for you.
As in \"! 1 • 2\": one waits, and two have finished and were not seen.  What is of
none is not said."
  (let ((signs (seq-map #'ponteggio-snapshot--sign garzoni)))
    (string-join
     (seq-keep (pcase-lambda (`(,sign ,mark ,face))
                 (let ((count (seq-count (lambda (one) (eq one sign)) signs)))
                   (and (> count 0) (propertize (format "%s %d" mark count) 'face face))))
               '((waiting "!" ponteggio-waiting) (unseen "•" ponteggio-unseen)))
     " ")))

(defun ponteggio-snapshot-line (snapshot)
  "How many garzoni of SNAPSHOT have something for you, as in \"! 1 • 2\".
The first wait for you, the others have finished and you have not seen it.
Empty if none does.
It is as short with twenty garzoni as with one, since what shares the line with
it, as the tabs, needs the room.  How each is, the list says."
  (ponteggio-snapshot--count (ponteggio-snapshot-all snapshot)))

(defun ponteggio-snapshot--name (what name)
  "NAME, of the buffer of the garzone WHAT, as its row says it.
In the name that Ponteggio gave it there is its space, which the title of the
section has said: it is left out.  A name you gave is as you gave it."
  (pcase-let* ((`(garzone ,_ ,agent . ,_) what)
               (given (ponteggio-garzone-name what)))
    ;; <2> is what Emacs adds, when the name is taken.
    (if (string-match-p (concat "\\`" (regexp-quote given) "\\(<[0-9]+>\\)?\\'") name)
        (concat (symbol-name agent) (substring name (length given)))
      name)))

(defun ponteggio-snapshot--did (garzone)
  "The last tool GARZONE, as a snapshot has it, has used in its turn: in words."
  (pcase-let ((`(,garzone ,_ ,_ ,_ ,known . ,_) garzone))
    (pcase (alist-get 'did known)
      ('nil "")
      (`(,tool . ,what) (ponteggio-tool-words tool what (ponteggio-folder garzone))))))

(defun ponteggio-snapshot--brief (garzone)
  "What counts most of GARZONE, as a snapshot has it, in a line.
What it asks, if it waits.  Otherwise its helpers at work, how far its goals
are, and then what it does, if it works, or what it has answered, if not."
  (pcase-let ((`(,what ,_ ,state ,open ,known . ,_) garzone))
    (if (eq (car state) 'waiting)
        (ponteggio-brief (ponteggio-asked-words open state (ponteggio-folder what)))
      (let ((helpers (seq-count (lambda (one) (eq (car one) 'helper)) open))
            (goals (alist-get 'goals known)))
        (ponteggio-brief
         (string-join
          (seq-remove
           #'string-empty-p
           (list (pcase helpers (0 "") (1 "1 aiutante") (_ (format "%d aiutanti" helpers)))
                 (if goals (format "obiettivi %d/%d" (seq-count #'cdr goals) (length goals)) "")
                 (cond ((not (eq (car state) 'working))
                        (ponteggio-first-line (or (alist-get 'reply known) "")))
                       ((alist-get 'did known)
                        (ponteggio-first-line (ponteggio-snapshot--did garzone)))
                       ;; It has only just begun: what one said is what it does.
                       ((alist-get 'said known)
                        (concat "> " (ponteggio-first-line (alist-get 'said known))))
                       (t ""))))
          " · "))))))

(defconst ponteggio-snapshot-most-lines 12
  "The most lines the detail has of one thing: the rest is in the buffer.")

(defun ponteggio-snapshot--detail (garzone)
  "What is open of GARZONE, as a snapshot has it, and what is known: the detail.
Each thing is (LABEL . LINES).  Only what there is, and no line that is blank."
  (pcase-let* ((`(,what ,_ ,state ,open ,known . ,_) garzone)
               (folder (ponteggio-folder what))
               (of (lambda (tag) (seq-filter (lambda (one) (eq (car one) tag)) open)))
               (lines (lambda (texts)
                        (let ((lines (seq-remove #'string-blank-p
                                                 (seq-mapcat (lambda (text) (split-string text "[\n\r]+"))
                                                             texts))))
                          (if (> (length lines) ponteggio-snapshot-most-lines)
                              (append (seq-take lines ponteggio-snapshot-most-lines) '("…"))
                            lines)))))
    (seq-filter
     #'cdr
     (seq-map
      (pcase-lambda (`(,label . ,texts)) (cons label (funcall lines (remq nil texts))))
      (list
       (cons "chiede" (or (seq-map (lambda (ask) (ponteggio-ask-words ask folder)) (funcall of 'ask))
                          (list (ponteggio-asked-words nil state folder))))
       (list "detto" (alist-get 'said known))
       (list "fa" (ponteggio-snapshot--did garzone))
       (list "risposta" (alist-get 'reply known))
       (cons "aiutanti" (seq-map (lambda (helper) (nth 2 helper)) (funcall of 'helper)))
       (cons "obiettivi" (seq-map (pcase-lambda (`(,text . ,reached))
                                    (concat (if reached "[x] " "[ ] ") text))
                                  (alist-get 'goals known)))
       (cons "piano" (seq-map (pcase-lambda (`(,status . ,what))
                                (concat (pcase status ("completed" "[x] ") ("in_progress" "[>] ")
                                          (_ "[ ] "))
                                        what))
                              (alist-get 'plan known)))
       (list "modalità" (alist-get 'mode known))
       (list "worktree" (and (nth 5 what) (abbreviate-file-name (nth 5 what)))))))))

(defun ponteggio-snapshot--row (garzone)
  "The row of GARZONE, as a snapshot has it: (ID CELLS DETAIL).
CELLS are its name, its agent, its channel, whether it is on a worktree, its
state in words, and what counts most now.  A row is a line, whatever is asked;
DETAIL has more."
  (pcase-let ((`(,(and what `(garzone ,id ,agent ,_ ,channel ,worktree)) ,name ,state . ,_) garzone))
    (list id
          (vector (ponteggio-brief (ponteggio-snapshot--name what name))
                  (symbol-name agent)
                  (pcase-exhaustive channel
                    (`(terminal) "terminale")
                    (`(text ,_) "testo"))
                  (if worktree "worktree" "")
                  (pcase (cons (ponteggio-snapshot--sign garzone) state)
                    ('(unseen gone) (propertize "• uscito" 'face 'ponteggio-unseen))
                    ('(unseen idle) (propertize "• fermo" 'face 'ponteggio-unseen))
                    (`(,_ working) "* lavora")
                    (`(,_ waiting ,_) (propertize "! aspetta" 'face 'ponteggio-waiting))
                    (`(,_ gone) "~ uscito")
                    (_ "fermo"))
                  (ponteggio-snapshot--brief garzone))
          (ponteggio-snapshot--detail garzone))))

(defun ponteggio-snapshot-sections (snapshot)
  "What the list says of SNAPSHOT: a section for each space, (SPACE TITLE ROWS).
In the one order.  TITLE is the name of the space, where it is, and how many
there have something for you; ROWS are its garzoni, each as
`ponteggio-snapshot--row' says it."
  (seq-map (pcase-lambda (`(,space . ,garzoni))
             (list space
                   (string-join
                    (seq-remove #'string-empty-p
                                (list (propertize (ponteggio-brief (ponteggio-space-name space))
                                                  'face 'bold)
                                      (propertize (ponteggio-brief (abbreviate-file-name space))
                                                  'face 'shadow)
                                      (ponteggio-snapshot--count garzoni)))
                    "  ")
                   (seq-map #'ponteggio-snapshot--row garzoni)))
           (seq-group-by (pcase-lambda (`((garzone ,_ ,_ ,space . ,_) . ,_)) space)
                         (ponteggio-snapshot-garzoni snapshot))))

(defun ponteggio-snapshot-here (snapshot directory)
  "Where in the list of SNAPSHOT one is, being in DIRECTORY; nil if nowhere.
The id of the garzone one is on, or the space that has DIRECTORY: of two, one in
the other, the inner one.  In a worktree, the space of who works there."
  (let* ((garzoni (seq-map #'car (ponteggio-snapshot-garzoni snapshot)))
         (selected (ponteggio-snapshot-selected snapshot))
         (directory (file-name-as-directory (expand-file-name directory))))
    (if (seq-some (pcase-lambda (`(garzone ,id . ,_)) (equal id selected)) garzoni)
        selected
      ;; Each is (WHERE . SPACE): the space itself, and the worktree.
      (cdar (seq-sort-by (lambda (one) (length (car one))) #'>
                         (seq-filter (lambda (one) (string-prefix-p (car one) directory))
                                     (seq-mapcat (pcase-lambda ((and what `(garzone ,_ ,_ ,space . ,_)))
                                                   (list (cons space space)
                                                         (cons (ponteggio-folder what) space)))
                                                 garzoni)))))))

;;;; Commands
;;
;; They change no window but the one one is in, as `C-x b' does: one goes to an agent as to a
;; buffer, and one just opened is shown as `find-file' shows a file.

(defun ponteggio-go (buffer)
  "Be on BUFFER as Emacs goes to a buffer: where a window shows it, or here.
Also one just opened, as `find-file' does.  The buffer is of the category
`ponteggio', so that `display-buffer-alist' can say otherwise for all the
buffers of Ponteggio at once, as with (category . ponteggio)."
  (pop-to-buffer buffer '((display-buffer-reuse-window display-buffer-same-window)
                          (category . ponteggio))))

(defun ponteggio-show--proposed ()
  "The agent C-x b would propose if there were only agents, or nil.
The one seen last of those that no window shows, or else of the others."
  (let ((others (seq-filter (lambda (buffer)
                              (and (buffer-local-value 'ponteggio-buffer-what buffer)
                                   (not (eq buffer (window-buffer)))))
                            (buffer-list (selected-frame)))))
    (or (seq-find (lambda (buffer) (not (get-buffer-window buffer 'visible))) others)
        (car others))))

(defun ponteggio-show--read ()
  "Ask for an agent as Emacs asks for a buffer, and give its name.
With `read-buffer', so that how one completes the name of a buffer, and in which
order, is what one has chosen for C-x b."
  (read-buffer "Agent: " (ponteggio-show--proposed) t
               ;; A candidate is a name, or a name with its buffer.
               (lambda (candidate)
                 (when-let* ((buffer (get-buffer (if (consp candidate) (car candidate) candidate))))
                   (and (buffer-local-value 'ponteggio-buffer-what buffer) t)))))

;;;###autoload
(defun ponteggio-show (buffer)
  "Go to the agent in BUFFER, a buffer or its name, as `ponteggio-go' does.
Interactively it asks which, as \\[switch-to-buffer] does, of the agents alone."
  (interactive
   (list (progn (unless (ponteggio-snapshot-all (ponteggio-snapshot-read))
                  (user-error (substitute-command-keys "No agent: \\[ponteggio-garzone] opens one")))
                (ponteggio-show--read))))
  (ponteggio-go (or (get-buffer buffer) (user-error "No agent is named %s" buffer))))

;;;###autoload
(defun ponteggio-next ()
  "Go to the next agent that waits for you, in any space, and say so if none does.
After those that wait, to those that have finished and you have not seen.  One
goes to it as `ponteggio-go' does."
  (interactive)
  (let ((snapshot (ponteggio-snapshot-read)))
    (pcase (ponteggio-snapshot-calling snapshot)
      ('nil (message "Nobody waits for you"))
      ;; The only one that waits is the one one is on: nothing would move, so it is said.
      ((and `(,id) (guard (equal id (ponteggio-snapshot-selected snapshot))))
       (message "Only this one waits for you"))
      (`(,id . ,_) (ponteggio-go (ponteggio-garzone-of-id id))))))

;;;; The list
;;
;; It is a buffer, `*Ponteggio*', and says what the snapshot does: a section for each space, a
;; row for each garzone, and under the row its detail.  What it says is all in
;; `ponteggio-snapshot-sections', a value; here it is written, and what one did to it is kept:
;; where one is, the sections one closed, and the details one opened.  What is closed is not
;; written: opening it writes the list again.
;;
;; While a window shows it, it hears that a garzone changes, and that the buffers do, which
;; Emacs says when one is opened, closed or renamed.  It hears them from when it is opened to
;; when it is closed: without it, nothing of Ponteggio listens to the buffers.

(defvar-local ponteggio-list--written nil
  "The sections the list has: if they are the same, nothing is written.")

(defvar-local ponteggio-list--closed nil
  "The spaces whose section is closed.")

(defvar-local ponteggio-list--opened nil
  "The ids of the garzoni whose detail is open.")

(defun ponteggio-list--at ()
  "What one is on in the list: the id of a garzone, or a space.
A garzone on its row and on its detail, a space on the title of its section; nil
after the last line."
  (or (tabulated-list-get-id) (get-text-property (pos-bol) 'ponteggio-space)))

(defun ponteggio-list--of (what)
  "The beginning of the first line of WHAT, an id or a space, or nil."
  (and what
       (save-excursion
         (goto-char (point-min))
         (named-let next ()
           (cond ((equal (ponteggio-list--at) what) (point))
                 ((not (eobp)) (forward-line) (next)))))))

(defun ponteggio-list--place (point)
  "Where POINT is in the list: what it is on, how far in it, its line, its column."
  (save-excursion
    (goto-char point)
    (let ((what (ponteggio-list--at)))
      (list what
            (if what (count-lines (ponteggio-list--of what) (pos-bol)) 0)
            (line-number-at-pos)
            (current-column)))))

(defun ponteggio-list--line (line)
  "The beginning of LINE of the list, or of its last one if it is shorter."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (when (and (eobp) (not (bobp)))
      (forward-line -1))
    (point)))

(defun ponteggio-list--space-of (id)
  "The space of the garzone ID, in what the list has, or nil."
  (seq-some (pcase-lambda (`(,space ,_ ,rows)) (and (assoc id rows) space)) ponteggio-list--written))

(defun ponteggio-list--find (place)
  "The point that is at PLACE, as `ponteggio-list--place' gave it.
On its garzone, wherever it is now, and as far in its detail, if there is as
much.  If its section is closed, on the title; if it is gone, on the line where
it was."
  (pcase-let ((`(,what ,inside ,line ,column) place))
    (save-excursion
      (if-let* ((row (ponteggio-list--of what)))
          (progn
            (goto-char row)
            (named-let next ((left inside))
              (when (> left 0)
                (forward-line)
                (if (equal (ponteggio-list--at) what)
                    (next (1- left))
                  (forward-line -1)))))
        (goto-char (or (ponteggio-list--of (ponteggio-list--space-of what))
                       (ponteggio-list--line line))))
      (move-to-column column)
      (point))))

(defun ponteggio-list--print (id cells &optional detail)
  "Write at point the row of the garzone ID: its CELLS, and under them its DETAIL.
For `tabulated-list-printer'.  One is on the garzone on each of the lines.
A click follows the name, as in Dired; elsewhere it only puts point there."
  (tabulated-list-print-entry
   id (vconcat (list (propertize (aref cells 0) 'mouse-face 'highlight)) (seq-drop cells 1)))
  (let ((start (point)))
    (seq-do (pcase-lambda (`(,label . ,lines))
              (seq-do-indexed
               (lambda (line k)
                 (insert "   " (propertize (string-pad (if (zerop k) label "") 11) 'face 'shadow)
                         line "\n"))
               lines))
            detail)
    (add-text-properties start (point) (list 'tabulated-list-id id 'tabulated-list-entry cells))))

(defun ponteggio-list--groups ()
  "What the list has, for `tabulated-list-groups': what is closed is not in it."
  (seq-map (pcase-lambda (`(,space ,title ,rows))
             (let ((closed (member space ponteggio-list--closed)))
               (cons (propertize (if closed (concat title " …") title)
                                 'ponteggio-space space 'mouse-face 'highlight)
                     (and (not closed)
                          (seq-map (pcase-lambda (`(,id ,cells ,detail))
                                     (list id cells (and (member id ponteggio-list--opened) detail)))
                                   rows)))))
           ponteggio-list--written))

(defun ponteggio-list--write (sections)
  "Write SECTIONS in the list one is on; each window stays where it is.
What was closed is closed still, and what was open is open."
  (let ((here (ponteggio-list--place (point)))
        (there (seq-map (lambda (window)
                          (list window
                                (ponteggio-list--place (window-point window))
                                (line-number-at-pos (window-start window))))
                        (get-buffer-window-list nil nil t))))
    (setq-local ponteggio-list--written sections)
    ;; One that goes away and comes back is another.
    (setq-local ponteggio-list--closed
                (seq-filter (lambda (space) (assoc space sections)) ponteggio-list--closed))
    (setq-local ponteggio-list--opened
                (seq-filter #'ponteggio-list--space-of ponteggio-list--opened))
    (setq-local tabulated-list-groups (ponteggio-list--groups))
    (tabulated-list-print)
    (goto-char (ponteggio-list--find here))
    (seq-do (pcase-lambda (`(,window ,place ,top))
              (set-window-start window (ponteggio-list--line top) t)
              (set-window-point window (ponteggio-list--find place)))
            there)))

(defun ponteggio-list--revert (&rest _)
  "Read the garzoni again into the list one is on."
  (ponteggio-list--write (ponteggio-snapshot-sections (ponteggio-snapshot-read))))

(defun ponteggio-list-follow (&rest _)
  "Write the list again, if a window shows it and it is not as it says.
For `ponteggio-state-functions', `ponteggio-known-functions' and
`buffer-list-update-hook'."
  (when-let* ((list (get-buffer "*Ponteggio*"))
              ((eq (buffer-local-value 'major-mode list) 'ponteggio-list-mode))
              ((get-buffer-window list t)))
    (let ((sections (ponteggio-snapshot-sections (ponteggio-snapshot-read))))
      (unless (equal sections (buffer-local-value 'ponteggio-list--written list))
        (with-current-buffer list (ponteggio-list--write sections))))))

(defun ponteggio-list--deaf ()
  "Hear nothing more: the list is closed."
  (remove-hook 'ponteggio-state-functions #'ponteggio-list-follow)
  (remove-hook 'ponteggio-known-functions #'ponteggio-list-follow)
  (remove-hook 'buffer-list-update-hook #'ponteggio-list-follow))

(defun ponteggio-list-space ()
  "The space one is in on the list, on its title or on one of its garzoni, or nil."
  (or (get-text-property (pos-bol) 'ponteggio-space)
      (ponteggio-list--space-of (ponteggio-list--at))))

(defun ponteggio-list-garzone ()
  "The buffer of the garzone one is on in the list, or an error that says why none."
  (let ((id (or (tabulated-list-get-id) (user-error "No garzone on this line"))))
    (or (ponteggio-garzone-of-id id)
        (user-error "It is closed: g reads the garzoni again"))))

(defun ponteggio-list-go ()
  "Go to the garzone of the row one is on, as `ponteggio-go' does.
On the title of a space, open its directory, as `find-file' does."
  (interactive)
  (if-let* ((space (get-text-property (pos-bol) 'ponteggio-space)))
      (find-file space)
    (ponteggio-go (ponteggio-list-garzone))))

(defun ponteggio-list-go-mouse (event)
  "Go where the click EVENT is, as \\<ponteggio-list-mode-map>\\[ponteggio-list-go] does at point."
  (interactive "e")
  (mouse-set-point event)
  (ponteggio-list-go))

(defun ponteggio-list--without (what whats)
  "WHATS without WHAT if it is there, and with it if it is not."
  (if (member what whats) (remove what whats) (cons what whats)))

(defun ponteggio-list-toggle ()
  "Open the detail of the garzone one is on, or close it again.
On the title of a space, close its section or open it."
  (interactive)
  (let ((what (or (ponteggio-list--at) (user-error "Nothing to open on this line"))))
    (cond ((get-text-property (pos-bol) 'ponteggio-space)
           (setq-local ponteggio-list--closed
                       (ponteggio-list--without what ponteggio-list--closed)))
          ((nth 2 (seq-some (pcase-lambda (`(,_ ,_ ,rows)) (assoc what rows)) ponteggio-list--written))
           (setq-local ponteggio-list--opened
                       (ponteggio-list--without what ponteggio-list--opened)))
          (t (user-error "Nothing more is known of it")))
    (ponteggio-list--write ponteggio-list--written)))

(defvar-keymap ponteggio-list-mode-map
  :doc "The keys of the list: RET goes to a garzone, or to the directory of a space;
TAB opens the detail of a garzone, or closes it, and so the section of a space;
g reads them again, q closes the list.  A click on a name is RET there."
  "RET" #'ponteggio-list-go
  "TAB" #'ponteggio-list-toggle
  "<mouse-2>" #'ponteggio-list-go-mouse
  "<follow-link>" 'mouse-face
  ;; It sorts a table, and here the garzoni are in the order of their spaces.
  "S" #'undefined)

(define-derived-mode ponteggio-list-mode tabulated-list-mode "Ponteggio"
  "The garzoni, by the space they work in: how they are, and what they do or ask.
\\<ponteggio-list-mode-map>\\[ponteggio-list-go] goes to one, \\[ponteggio-list-toggle] opens its detail or closes it,
and so a space, \\[revert-buffer] reads them again, \\[quit-window] closes the list."
  (setq-local tabulated-list-format
              [("Garzone" 22 nil) ("Agente" 10 nil) ("Canale" 10 nil) ("Dove" 9 nil) ("Stato" 10 nil)
               ("In breve" 0 nil)])
  (setq-local tabulated-list-padding 1)
  (setq-local revert-buffer-function #'ponteggio-list--revert)
  (setq-local tabulated-list-printer #'ponteggio-list--print)
  (tabulated-list-init-header)
  (add-hook 'ponteggio-state-functions #'ponteggio-list-follow)
  (add-hook 'ponteggio-known-functions #'ponteggio-list-follow)
  (add-hook 'buffer-list-update-hook #'ponteggio-list-follow)
  (add-hook 'kill-buffer-hook #'ponteggio-list--deaf nil t))

;;;###autoload
(defun ponteggio-list ()
  "Show the list of the garzoni, `*Ponteggio*', where Emacs shows a buffer.
One is there on the garzone one was on, or on the space one was in; if it is of
no space, where one was in the list the last time."
  (interactive)
  (let ((here (ponteggio-snapshot-here (ponteggio-snapshot-read) default-directory))
        (buffer (get-buffer-create "*Ponteggio*")))
    (with-current-buffer buffer
      ;; Already there, it keeps what is closed, and where one was.
      (unless (derived-mode-p 'ponteggio-list-mode)
        (ponteggio-list-mode))
      (revert-buffer))
    (unless (eq buffer (window-buffer))
      (pop-to-buffer buffer)
      (when here
        (goto-char (ponteggio-list--find (list here 0 1 0)))))))

(defvar-keymap ponteggio-command-map
  :doc "The commands of Ponteggio, to bind to a prefix."
  "n" #'ponteggio-next
  "b" #'ponteggio-show
  "l" #'ponteggio-list)

(defun ponteggio--line ()
  "The line, and a space after it if it says something.
What is in `global-mode-string' is written one after the other, and each leaves
the room for the next, as the clock of Emacs does."
  (pcase (ponteggio-snapshot-line (ponteggio-snapshot-read))
    ("" "")
    (line (concat line " "))))

(defconst ponteggio--line '(:eval (ponteggio--line))
  "What `ponteggio-mode' adds to the mode line.")

(defvar-keymap ponteggio-mode-map
  :doc "The keys of `ponteggio-mode': none, until one binds a prefix to the commands.
As in (keymap-set ponteggio-mode-map \"C-c p\" ponteggio-command-map).  The
keys of a mode come before the ones of a buffer, so they are heard also in a
terminal, where the other keys go to who works there.")

;;;###autoload
(define-minor-mode ponteggio-mode
  "Show in the mode line how many garzoni wait for you, as in \"! 2\".
And how many have finished and you have not seen, as in \"• 1\".  Nothing is
shown when there is none.  The line is in `global-mode-string'.
The keys are those of `ponteggio-mode-map'."
  :global t
  :group 'ponteggio
  :keymap ponteggio-mode-map
  ;; Turned off, the line is as it was: nothing of the mode is left in it.
  (setq global-mode-string
        (append (remove ponteggio--line global-mode-string)
                (and ponteggio-mode (list ponteggio--line)))))

(provide 'ponteggio-pontata)
;;; ponteggio-pontata.el ends here
