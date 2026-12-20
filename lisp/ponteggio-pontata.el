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
;; Nothing is kept here between one command and the next: Emacs keeps it.  What a buffer is,
;; its state and its space are on the buffer; which ones are shown are the windows.  A command
;; reads them into a value, `ponteggio-pontata-read', and what it decides is a function of that
;; value.  A space is the root of a project, and a tab says which space it shows; a tab that
;; says none shows the agents that say none, so without tabs everything is as it was.  Who
;; waits is of all the spaces: the line names the others where someone does, and
;; `ponteggio-next' goes there.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)
(require 'tab-bar)

(declare-function project-prompt-project-dir "project")

(defgroup ponteggio nil
  "Agents in Emacs buffers, and who waits for you."
  :group 'tools
  :prefix "ponteggio-")

;;;; What a buffer is, and its state

;; A garzone is a terminal where an agent works: AGENT is its name, a symbol, and FOLDER where
;; it works.  A session is an agent without its terminal: ID is the session it is, as the agent
;; knows it.  It is what is needed to open it again.
(sinopia-defdata ponteggio-what
  (garzone agent folder)
  (sessione agent folder id))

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

(defvar-local ponteggio-buffer-space nil
  "The space of the buffer: the root of a project, or nil for none.
`ponteggio-pontata-join' sets it, to the space of the tab one is on.")

;; What a buffer is does not change with its mode.
(put 'ponteggio-buffer-what 'permanent-local t)
(put 'ponteggio-buffer-state 'permanent-local t)
(put 'ponteggio-buffer-space 'permanent-local t)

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
  "Make the current buffer an agent's: it is WHAT, and says so.
WHAT is a `ponteggio-what'."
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

;;;; Spaces

(defun ponteggio-space-name (space)
  "The name of SPACE, as a tab and the line say it: of a root, its last part.
The space that is none is \"-\"."
  (if space (file-name-nondirectory (directory-file-name space)) "-"))

(defun ponteggio-space--of (tab)
  "The space that TAB says, a tab of the tab bar; nil if it says none."
  (alist-get 'ponteggio-space (cdr tab)))

(defun ponteggio-space-current ()
  "The space of the tab one is on, in the selected frame; nil if it says none."
  (ponteggio-space--of (seq-find (lambda (tab) (eq (car tab) 'current-tab)) (tab-bar-tabs))))

(defun ponteggio-pontata-join (&optional space)
  "Make the current buffer of SPACE, or of the space of the tab one is on."
  (setq-local ponteggio-buffer-space (or space (ponteggio-space-current)))
  (force-mode-line-update t))

;;;; Reading

(cl-defstruct (ponteggio-snapshot
               (:constructor ponteggio-snapshot
                             (&key agents shown selected states space elsewhere))
               (:copier nil))
  "What a command may know of the frame, as a value.
AGENTS are the names of the buffers of the space where an agent works: first
those shown, as the windows are from the top left, then the others, as
`buffer-list' has them for the frame, the one seen last first.  SHOWN are the
names of the buffers the windows show.  SELECTED is the name of the buffer one
is on.  STATES has (NAME . STATE) for the agents that have one.  SPACE is the
space of the tab one is on.  ELSEWHERE are the other spaces where an agent
waits for you."
  (agents nil :read-only t)
  (shown nil :read-only t)
  (selected nil :read-only t)
  (states nil :read-only t)
  (space nil :read-only t)
  (elsewhere nil :read-only t))

(defun ponteggio-pontata-read ()
  "Read the selected frame into a snapshot.
This is where the windows and the agents are read, and only here."
  (let* ((windows (seq-map #'window-buffer (window-list nil 'no-minibuffer (frame-first-window))))
         (space (ponteggio-space-current))
         (here (lambda (buffer) (equal (buffer-local-value 'ponteggio-buffer-space buffer) space)))
         (all (seq-filter (lambda (buffer) (buffer-local-value 'ponteggio-buffer-what buffer))
                          (seq-uniq (append windows (buffer-list (selected-frame))))))
         (agents (seq-filter here all)))
    (ponteggio-snapshot
     :agents (seq-map #'buffer-name agents)
     :shown (seq-map #'buffer-name windows)
     :selected (buffer-name (window-buffer (selected-window)))
     :states (seq-keep (lambda (buffer)
                         (let ((state (buffer-local-value 'ponteggio-buffer-state buffer)))
                           (and state (cons (buffer-name buffer) state))))
                       agents)
     :space space
     :elsewhere (seq-uniq
                 (seq-map (lambda (buffer) (buffer-local-value 'ponteggio-buffer-space buffer))
                          (seq-filter (lambda (buffer)
                                        (eq (car (buffer-local-value 'ponteggio-buffer-state buffer))
                                            'waiting))
                                      (seq-remove here all)))))))

(defun ponteggio-snapshot-hidden (snapshot)
  "The agents of SNAPSHOT that no window shows, in their order."
  (seq-remove (lambda (name) (member name (ponteggio-snapshot-shown snapshot)))
              (ponteggio-snapshot-agents snapshot)))

(defun ponteggio-snapshot-state (snapshot name)
  "The state of the agent named NAME in SNAPSHOT, or nil if it has none."
  (alist-get name (ponteggio-snapshot-states snapshot) nil nil #'equal))

(defun ponteggio-snapshot-waiting (snapshot)
  "The names of the agents of SNAPSHOT that wait for you.
In the order of the agents, from the one after the selected and around: so that
going to the first, again and again, goes to them all."
  (let* ((names (ponteggio-snapshot-agents snapshot))
         (at (seq-position names (ponteggio-snapshot-selected snapshot)))
         (around (if at (append (seq-drop names (1+ at)) (seq-take names (1+ at))) names)))
    (seq-filter (lambda (name) (eq (car (ponteggio-snapshot-state snapshot name)) 'waiting))
                around)))

(defun ponteggio-pontata-line (snapshot)
  "SNAPSHOT in a line: the agents one sees in brackets, then the others.
As in \"[api* | web] docs!, tests\": each name with the mark of its state, as
`ponteggio-state-mark' gives it.  Then the other spaces where someone waits, as
in \"[api] · web!\".  Without agents and with nobody waiting elsewhere it is
the empty string."
  (let* ((names (lambda (agents separator)
                  (mapconcat (lambda (name)
                               (concat name (ponteggio-state-mark
                                             (ponteggio-snapshot-state snapshot name))))
                             agents separator)))
         (hidden (ponteggio-snapshot-hidden snapshot))
         (shown (seq-remove (lambda (name) (member name hidden))
                            (ponteggio-snapshot-agents snapshot)))
         (elsewhere (ponteggio-snapshot-elsewhere snapshot)))
    (string-join
     (append (and shown (list (concat "[" (funcall names shown " | ") "]")))
             (and hidden (list (funcall names hidden ", ")))
             (and elsewhere
                  (list (concat "· "
                                (mapconcat (lambda (space)
                                             (concat (ponteggio-space-name space)
                                                     (ponteggio-state-mark
                                                      (ponteggio-state-waiting nil))))
                                           elsewhere " ")))))
     " ")))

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

(defun ponteggio--names-table (names)
  "A completion table of NAMES, names of buffers, which keeps them in their order.
The order is the answer, so it is not sorted; and an agent is in a buffer, for
whoever acts on what is completed."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        '(metadata (category . buffer)
                   (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (complete-with-action action names string predicate))))

;;;###autoload
(defun ponteggio-show (name)
  "Go to the agent named NAME, as `ponteggio-go' does.
Interactively it asks which, of the space one is in: the ones no window shows
come first."
  (interactive
   (let* ((snapshot (ponteggio-pontata-read))
          (hidden (ponteggio-snapshot-hidden snapshot))
          (names (append hidden (seq-remove (lambda (name) (member name hidden))
                                            (ponteggio-snapshot-agents snapshot)))))
     (unless names
       (user-error "No agent in this space: C-c p g opens one"))
     (list (completing-read (format-prompt "Agent" (car names))
                            (ponteggio--names-table names)
                            nil t nil nil (car names)))))
  (ponteggio-go name))

;;;###autoload
(defun ponteggio-next ()
  "Go to the next agent that waits for you, and say so if none does.
One goes to it as `ponteggio-go' does.  If none waits in the space one is in and
one does in another, one goes to that space, and there to the agent."
  (interactive)
  (let ((snapshot (ponteggio-pontata-read)))
    (pcase (ponteggio-snapshot-waiting snapshot)
      ('nil (pcase (ponteggio-snapshot-elsewhere snapshot)
              (`(,space . ,_)
               (ponteggio-space space)
               (when-let* ((name (car (ponteggio-snapshot-waiting (ponteggio-pontata-read)))))
                 (ponteggio-go name)))
              (_ (message "Nobody waits for you"))))
      ;; The only one that waits is the one one is on: nothing would move, so it is said.
      ((and `(,name) (guard (equal name (ponteggio-snapshot-selected snapshot))))
       (message "Only this one waits for you"))
      (`(,name . ,_) (ponteggio-go name)))))

;;;###autoload
(defun ponteggio-space (root)
  "Go to the space of ROOT, the root of a project: its tab, in this frame.
If no tab shows it, one is opened on its directory, with the name of the
project.  With ROOT nil it is a tab that says no space.  Interactively it asks
which project."
  (interactive (list (project-prompt-project-dir)))
  (let* ((space (and root (file-name-as-directory (expand-file-name root))))
         (at (seq-position (seq-map #'ponteggio-space--of (tab-bar-tabs)) space)))
    (cond (at (tab-bar-select-tab (1+ at)))
          (space
           (let ((tab-bar-new-tab-choice space))
             (tab-bar-new-tab))
           (tab-bar-rename-tab (ponteggio-space-name space))
           (tab-bar-tabs-set
            (seq-map (lambda (tab)
                       (if (eq (car tab) 'current-tab)
                           (append tab (list (cons 'ponteggio-space space)))
                         tab))
                     (tab-bar-tabs))))
          (t (tab-bar-new-tab)))))

(defvar-keymap ponteggio-command-map
  :doc "The commands of Ponteggio, to bind to a prefix."
  "p" #'ponteggio-space
  "n" #'ponteggio-next
  "s" #'ponteggio-show)

(defconst ponteggio--line '(:eval (ponteggio-pontata-line (ponteggio-pontata-read)))
  "What `ponteggio-mode' adds to the mode line.")

(defvar-keymap ponteggio-mode-map
  :doc "The keys of `ponteggio-mode': none, until one binds a prefix to the commands.
As in (keymap-set ponteggio-mode-map \"C-c p\" ponteggio-command-map).  The
keys of a mode come before the ones of a buffer, so they are heard also in a
terminal, where the other keys go to who works there.")

;;;###autoload
(define-minor-mode ponteggio-mode
  "Show the agents of the space in the mode line: those one sees, then others.
Each name has the mark of its state.  The keys are those of
`ponteggio-mode-map'."
  :global t
  :group 'ponteggio
  :keymap ponteggio-mode-map
  (setq global-mode-string
        (append (remove ponteggio--line (or global-mode-string (list "")))
                (and ponteggio-mode (list ponteggio--line)))))

(provide 'ponteggio-pontata)
;;; ponteggio-pontata.el ends here
