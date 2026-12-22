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
;; `ponteggio-next' goes to who waits.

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
;; `ponteggio-channel'.  Nothing of it changes, but for the conversation, which is the agent's
;; to give.  It is what is needed to start it again.
(sinopia-defdata ponteggio-what
  (garzone id agent space channel))

;; Idle: it has finished, or has not begun.  Working: leave it.  Waiting: it cannot go on
;; without you; TOOL is the name of what it asks leave to use, or nil if it asks something
;; else.  Gone: nobody is there any more.
(sinopia-defdata ponteggio-state
  (idle)
  (working)
  (waiting tool)
  (gone))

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

(defun ponteggio-garzone-new (agent directory channel)
  "Who a garzone of AGENT in DIRECTORY is, spoken to by CHANNEL: one more.
A value: `ponteggio-garzone-open' and `ponteggio-sessione-open' open it."
  (ponteggio-what-garzone (ponteggio-garzone-new-token) agent
                          (file-name-as-directory (expand-file-name directory)) channel))

(defun ponteggio-garzone-id (buffer)
  "The id of the garzone in BUFFER, or nil if none is there."
  (pcase (buffer-local-value 'ponteggio-buffer-what buffer) (`(garzone ,id . ,_) id)))

(defun ponteggio-conversation (buffer)
  "The conversation of the garzone in BUFFER, as its agent calls it, or nil."
  (pcase (buffer-local-value 'ponteggio-buffer-what buffer)
    (`(garzone ,_ ,_ ,_ (text ,conversation)) conversation)))

(defun ponteggio-text-p (what)
  "Say whether WHAT is a garzone one speaks to in text."
  (pcase what (`(garzone ,_ ,_ ,_ (text ,_)) t)))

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

(defvar-local ponteggio-buffer-asks nil
  "What the agent in the buffer asks, in words, when it waits.
nil if it says nothing.  The message says it when the agent begins to wait.")

(put 'ponteggio-buffer-asks 'permanent-local t)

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
  (ponteggio-agent-mode 1))

(defun ponteggio-state-redraw (_buffer _before _after)
  "Draw the mode lines again: an agent has changed.
For `ponteggio-state-functions'."
  (force-mode-line-update t))

(defun ponteggio-state-say (buffer before after)
  "Say in the echo area that the agent in BUFFER waits for you, as it begins to.
BEFORE and AFTER are its states.  For `ponteggio-state-functions'."
  (when (and (eq (car after) 'waiting) (not (eq (car before) 'waiting)))
    (let ((asks (or (buffer-local-value 'ponteggio-buffer-asks buffer) (cadr after))))
      (message "%s waits for you%s" (buffer-name buffer) (if asks (concat ": " asks) "")))))

(defvar ponteggio-state-functions (list #'ponteggio-state-redraw #'ponteggio-state-say)
  "Who listens when the state of an agent changes.
Each is called with the buffer of the agent, the state before and the one
after, `ponteggio-state' values; the one before is nil when the agent has just
begun.  Called in that buffer.")

(defun ponteggio-state-set (buffer state)
  "Make STATE the state of the agent in BUFFER, and tell it, if it changed.
This is the one place where the state of an agent changes."
  (with-current-buffer buffer
    (let ((before ponteggio-buffer-state))
      (setq-local ponteggio-buffer-state state)
      (unless (equal before state)
        (run-hook-with-args 'ponteggio-state-functions buffer before state)))))

(defun ponteggio-brief (text)
  "The first line of TEXT that says something, and of that what fits in a line.
A fence of Markdown, which agents put around what a tool gave, says nothing."
  (truncate-string-to-width
   (or (seq-find (lambda (line) (not (or (string-blank-p line) (string-prefix-p "```" line))))
                 (split-string text "\n"))
       "")
   160 nil nil "…"))

;;;; Spaces

(defun ponteggio-space-of (buffer)
  "The space of the agent in BUFFER: the directory where it was opened.
nil for a buffer that is no agent: a file is Emacs's, and has none."
  (pcase (buffer-local-value 'ponteggio-buffer-what buffer) (`(garzone ,_ ,_ ,space ,_) space)))

(defun ponteggio-space-name (space)
  "The name of SPACE, a directory, as the line says it: its last part."
  (if space (file-name-nondirectory (directory-file-name space)) "-"))

;;;; Reading

(cl-defstruct (ponteggio-snapshot
               (:constructor ponteggio-snapshot--make)
               (:copier nil))
  "What a command may know of the garzoni and of the windows, as a value.
ALL are those who work, each (WHAT NAME STATE), in the one order there is: by
space and then by name.  WHAT is who it is, a `ponteggio-what'.  A terminal is
there too, with no state.  SELECTED is the id of the one one is on, or nil.
`ponteggio-snapshot' makes it."
  (all nil :read-only t)
  (selected nil :read-only t))

(defun ponteggio-snapshot--before-p (one other)
  "Say whether ONE of those who work comes before OTHER.
By the name of the space, as it is read, and by the space, as two can
have one name; and then by its own name."
  (let ((key (pcase-lambda (`((garzone ,_ ,_ ,space ,_) ,name ,_))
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
                            (buffer-local-value 'ponteggio-buffer-state buffer))))
                  (buffer-list))
   :selected (ponteggio-garzone-id (window-buffer (selected-window)))))

(defun ponteggio-snapshot-garzoni (snapshot)
  "The garzoni of SNAPSHOT, in its order: those with a state.
A terminal has none, and is not one."
  (seq-filter (pcase-lambda (`(,_ ,_ ,state)) state) (ponteggio-snapshot-all snapshot)))

(defun ponteggio-snapshot-waiting (snapshot)
  "The ids of the garzoni of SNAPSHOT that wait for you.
In the one order, from the one after the one one is on, and around: so that
going to the first, again and again, goes to them all."
  (let* ((all (ponteggio-snapshot-all snapshot))
         (at (seq-position (seq-map #'cadar all) (ponteggio-snapshot-selected snapshot)))
         (around (if at (append (seq-drop all (1+ at)) (seq-take all (1+ at))) all)))
    (seq-keep (pcase-lambda (`((garzone ,id . ,_) ,_ ,state)) (and (eq (car state) 'waiting) id))
              around)))

(defun ponteggio-snapshot-line (snapshot)
  "How many garzoni of SNAPSHOT wait for you, as in \"! 2\"; empty if none does.
It is as short with twenty garzoni as with one, since what shares the line with
it, as the tabs, needs the room.  How each is, the list says."
  (pcase (length (ponteggio-snapshot-waiting snapshot))
    (0 "")
    (count (propertize (format "! %d" count) 'face 'ponteggio-waiting))))

(defun ponteggio-snapshot-entries (snapshot)
  "The rows of the list of SNAPSHOT, as `tabulated-list-entries' wants them.
One for each garzone, in the one order, each with its id: its space, its
name, its state in words, and what it asks, if it waits.  A row is a line,
whatever is asked."
  (seq-map (pcase-lambda (`((garzone ,id ,_ ,space ,_) ,name ,state))
             (list id
                   (vector (ponteggio-brief (ponteggio-space-name space))
                           (ponteggio-brief name)
                           (pcase state
                             (`(working) "* lavora")
                             (`(waiting ,_) (propertize "! aspetta" 'face 'ponteggio-waiting))
                             (`(gone) "~ uscito")
                             (_ "fermo"))
                           (pcase state
                             (`(waiting ,(and tool (pred stringp))) (ponteggio-brief tool))
                             (_ "")))))
           (ponteggio-snapshot-garzoni snapshot)))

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
                  (user-error "No agent: C-c p g opens one"))
                (ponteggio-show--read))))
  (ponteggio-go (or (get-buffer buffer) (user-error "No agent is named %s" buffer))))

;;;###autoload
(defun ponteggio-next ()
  "Go to the next agent that waits for you, in any space, and say so if none does.
One goes to it as `ponteggio-go' does."
  (interactive)
  (let ((snapshot (ponteggio-snapshot-read)))
    (pcase (ponteggio-snapshot-waiting snapshot)
      ('nil (message "Nobody waits for you"))
      ;; The only one that waits is the one one is on: nothing would move, so it is said.
      ((and `(,id) (guard (equal id (ponteggio-snapshot-selected snapshot))))
       (message "Only this one waits for you"))
      (`(,id . ,_) (ponteggio-go (ponteggio-garzone-of-id id))))))

;;;; The list
;;
;; It is a buffer, `*Ponteggio*', and says what the snapshot does.  While a window shows it,
;; it hears two things: that a state changes, and that the buffers do, which Emacs says when one
;; is opened, closed or renamed.  It hears them from when it is opened to when it is closed:
;; without it, nothing of Ponteggio listens to the buffers.

(defvar-local ponteggio-list--written nil
  "The rows the list has: if they are the same, nothing is written.")

(defun ponteggio-list--place (point)
  "Where POINT is in the list: the id of its garzone, its line, its column."
  (save-excursion
    (goto-char point)
    (list (tabulated-list-get-id) (line-number-at-pos) (current-column))))

(defun ponteggio-list--line (line)
  "The beginning of LINE of the list, or of its last row if it is shorter."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (when (and (eobp) (not (bobp)))
      (forward-line -1))
    (point)))

(defun ponteggio-list--find (place)
  "The point that is at PLACE, as `ponteggio-list--place' gave it.
On its garzone, wherever it is now; if it is closed, on the line where it was."
  (pcase-let ((`(,id ,line ,column) place))
    (save-excursion
      (goto-char (or (and id
                          (named-let next ((at (point-min)))
                            (cond ((equal (tabulated-list-get-id at) id) at)
                                  ((< at (point-max))
                                   (next (save-excursion (goto-char at) (forward-line) (point)))))))
                     (ponteggio-list--line line)))
      (move-to-column column)
      (point))))

(defun ponteggio-list--write (rows)
  "Write ROWS in the list one is on; each window stays on its garzone."
  (let ((here (ponteggio-list--place (point)))
        (there (seq-map (lambda (window)
                          (list window
                                (ponteggio-list--place (window-point window))
                                (line-number-at-pos (window-start window))))
                        (get-buffer-window-list nil nil t))))
    (setq-local ponteggio-list--written rows)
    ;; A copy: sorted by a column, the list is changed in place.
    (setq-local tabulated-list-entries (copy-sequence rows))
    (tabulated-list-print)
    (goto-char (ponteggio-list--find here))
    (seq-do (pcase-lambda (`(,window ,place ,top))
              (set-window-start window (ponteggio-list--line top) t)
              (set-window-point window (ponteggio-list--find place)))
            there)))

(defun ponteggio-list--revert (&rest _)
  "Read the garzoni again into the list one is on."
  (ponteggio-list--write (ponteggio-snapshot-entries (ponteggio-snapshot-read))))

(defun ponteggio-list-follow (&rest _)
  "Write the list again, if a window shows it and it is not as it says.
For `ponteggio-state-functions' and `buffer-list-update-hook'."
  (when-let* ((list (get-buffer "*Ponteggio*"))
              ((eq (buffer-local-value 'major-mode list) 'ponteggio-list-mode))
              ((get-buffer-window list t)))
    (let ((rows (ponteggio-snapshot-entries (ponteggio-snapshot-read))))
      (unless (equal rows (buffer-local-value 'ponteggio-list--written list))
        (with-current-buffer list (ponteggio-list--write rows))))))

(defun ponteggio-list--deaf ()
  "Hear nothing more: the list is closed."
  (remove-hook 'ponteggio-state-functions #'ponteggio-list-follow)
  (remove-hook 'buffer-list-update-hook #'ponteggio-list-follow))

(defun ponteggio-list-go ()
  "Go to the garzone of the row one is on, as `ponteggio-go' does."
  (interactive)
  (ponteggio-go (or (ponteggio-garzone-of-id (or (tabulated-list-get-id)
                                                 (user-error "No garzone on this line")))
                    (user-error "It is closed: g reads the garzoni again"))))

(defvar-keymap ponteggio-list-mode-map
  :doc "The keys of the list: RET goes to a garzone, g reads them again, q closes."
  "RET" #'ponteggio-list-go)

(define-derived-mode ponteggio-list-mode tabulated-list-mode "Ponteggio"
  "The garzoni, one for each line: where they work, how they are, what they ask.
\\<ponteggio-list-mode-map>\\[ponteggio-list-go] goes to one, \\[revert-buffer] reads them again,
\\[quit-window] closes."
  (setq-local tabulated-list-format
              [("Cantiere" 12 t) ("Garzone" 28 t) ("Stato" 11 t) ("Chiede" 0 nil)])
  (setq-local tabulated-list-padding 1)
  (setq-local revert-buffer-function #'ponteggio-list--revert)
  (tabulated-list-init-header)
  (add-hook 'ponteggio-state-functions #'ponteggio-list-follow)
  (add-hook 'buffer-list-update-hook #'ponteggio-list-follow)
  (add-hook 'kill-buffer-hook #'ponteggio-list--deaf nil t))

;;;###autoload
(defun ponteggio-list ()
  "Show the list of the garzoni, `*Ponteggio*', where Emacs shows a buffer."
  (interactive)
  (let ((buffer (get-buffer-create "*Ponteggio*")))
    (with-current-buffer buffer
      ;; Already there, it keeps how it is sorted, and the garzone one was on.
      (unless (derived-mode-p 'ponteggio-list-mode)
        (ponteggio-list-mode))
      (revert-buffer))
    (pop-to-buffer buffer)))

(defvar-keymap ponteggio-command-map
  :doc "The commands of Ponteggio, to bind to a prefix."
  "n" #'ponteggio-next
  "s" #'ponteggio-show
  "e" #'ponteggio-list)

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
Nothing is shown when none does.  The line is in `global-mode-string'.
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
