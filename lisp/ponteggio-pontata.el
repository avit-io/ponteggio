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
;; a value, `ponteggio-istantanea-read', and what it decides is a function of that value.
;;
;; An agent's buffer says three things of itself: what it is, where it works, and how it is.
;; Where it works is its space: the directory where it was opened, fixed when the buffer is.
;; Its tools are those Emacs gives that directory, with envrc those of its flake: Ponteggio
;; does not choose them.  A file, or any other buffer, is Emacs's: it has no
;; space, and Ponteggio does not know it.  How each garzone is, is read from the agents, of
;; every space: the line says how many wait for you, the elenco `*Ponteggio*' says them all, and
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

(defvar-local ponteggio-garzone-id nil
  "Who the garzone in the buffer is: a string that no other has.
It has it as it opens, and keeps it: renamed or started again, it is the same
garzone.  Its name is for who reads.")

(defvar-local ponteggio-garzone-avvio nil
  "The token of the avvio of the garzone in the buffer: the time its agent started.
Started again it has another: so what a process that is past still tells is
known, and is not of the one that runs now.")

(defun ponteggio-garzone-new-token ()
  "A string that was not given before, for a garzone or for its avvio."
  (format "%d-%s-%x" (emacs-pid) (format-time-string "%s%N") (random most-positive-fixnum)))

(defun ponteggio-garzone-of-avvio (avvio)
  "The buffer of the garzone that AVVIO started, or nil if AVVIO is past.
Who tells of a garzone knows it by this, not by its buffer."
  (and avvio
       (seq-find (lambda (buffer) (equal (buffer-local-value 'ponteggio-garzone-avvio buffer) avvio))
                 (buffer-list))))

(defun ponteggio-garzone-of-id (id)
  "The buffer of the garzone ID, or nil if it is closed.
Who has to find a garzone again keeps its id: its name can change."
  (and id
       (seq-find (lambda (buffer) (equal (buffer-local-value 'ponteggio-garzone-id buffer) id))
                 (buffer-list))))

;; What a buffer is does not change with its mode.
(put 'ponteggio-garzone-id 'permanent-local t)
(put 'ponteggio-garzone-avvio 'permanent-local t)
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

(defvar-local ponteggio-buffer-space nil
  "Where the agent in the buffer works: the directory where it was opened.
Fixed when it opens.")

(put 'ponteggio-buffer-space 'permanent-local t)

(defun ponteggio-pontata-mark (what &optional id)
  "Make the current buffer an agent's: it is WHAT, and says so.
WHAT is a `ponteggio-what'.  It works where WHAT says: its space is fixed
here, once.  ID is who it is, if it was already someone; or it is a new one."
  (setq-local ponteggio-garzone-id (or id (ponteggio-garzone-new-token)))
  (setq-local ponteggio-buffer-what what)
  (setq-local ponteggio-buffer-space
              (pcase what
                (`(,_ ,_ ,folder . ,_) (file-name-as-directory (expand-file-name folder)))))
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
  (buffer-local-value 'ponteggio-buffer-space buffer))

(defun ponteggio-space-name (space)
  "The name of SPACE, a directory, as the line says it: its last part."
  (if space (file-name-nondirectory (directory-file-name space)) "-"))

;;;; Reading

(cl-defstruct (ponteggio-istantanea
               (:constructor ponteggio-istantanea--make)
               (:copier nil))
  "What a command may know of the garzoni and of the windows, as a value.
TUTTI are those who work, each (ID NAME CANTIERE STATO), in the one order
there is: by cantiere and then by name.  A terminal is there too, with no
stato.  MOSTRATI are the ids of those a window shows, and SCELTO that of the
one one is on, or nil.  `ponteggio-istantanea' makes it."
  (tutti nil :read-only t)
  (mostrati nil :read-only t)
  (scelto nil :read-only t))

(defun ponteggio-istantanea--before-p (one other)
  "Say whether ONE of those who work comes before OTHER.
By the name of the cantiere, as it is read, and by the cantiere, as two can
have one name; and then by its own name."
  (let ((key (pcase-lambda (`(,_ ,name ,cantiere ,_))
               (list (ponteggio-space-name cantiere) (or cantiere "") name))))
    (named-let before ((a (funcall key one)) (b (funcall key other)))
      (and a (or (string< (car a) (car b))
                 (and (equal (car a) (car b)) (before (cdr a) (cdr b))))))))

(cl-defun ponteggio-istantanea (&key tutti mostrati scelto)
  "The istantanea of TUTTI, MOSTRATI and SCELTO, given in any order."
  (ponteggio-istantanea--make :tutti (seq-sort #'ponteggio-istantanea--before-p tutti)
                              :mostrati mostrati
                              :scelto scelto))

(defun ponteggio-istantanea-read ()
  "Read the garzoni, and the windows of the selected frame, into an istantanea.
This is where the windows and the buffers are read, and only here."
  (let ((id (lambda (buffer) (and (buffer-local-value 'ponteggio-buffer-what buffer)
                                  (buffer-local-value 'ponteggio-garzone-id buffer)))))
    (ponteggio-istantanea
     :tutti (seq-keep (lambda (buffer)
                        (and (funcall id buffer)
                             (list (funcall id buffer)
                                   (buffer-name buffer)
                                   (ponteggio-space-of buffer)
                                   (buffer-local-value 'ponteggio-buffer-state buffer))))
                      (buffer-list))
     :mostrati (seq-keep (lambda (window) (funcall id (window-buffer window)))
                         (window-list nil 'no-minibuffer))
     :scelto (funcall id (window-buffer (selected-window))))))

(defun ponteggio-istantanea-garzoni (istantanea)
  "The garzoni of ISTANTANEA, in its order: those with a stato.
A terminal has none, and is not one."
  (seq-filter (pcase-lambda (`(,_ ,_ ,_ ,stato)) stato) (ponteggio-istantanea-tutti istantanea)))

(defun ponteggio-istantanea-attese (istantanea)
  "The ids of the garzoni of ISTANTANEA that wait for you.
In the one order, from the one after the one one is on, and around: so that
going to the first, again and again, goes to them all."
  (let* ((tutti (ponteggio-istantanea-tutti istantanea))
         (at (seq-position (seq-map #'car tutti) (ponteggio-istantanea-scelto istantanea)))
         (around (if at (append (seq-drop tutti (1+ at)) (seq-take tutti (1+ at))) tutti)))
    (seq-keep (pcase-lambda (`(,id ,_ ,_ ,stato)) (and (eq (car stato) 'waiting) id)) around)))

(defun ponteggio-istantanea-riga (istantanea)
  "How many garzoni of ISTANTANEA wait for you, as in \"! 2\"; empty if none does.
It is as short with twenty garzoni as with one, since what shares the line with
it, as the tabs, needs the room.  How each is, the elenco says."
  (pcase (length (ponteggio-istantanea-attese istantanea))
    (0 "")
    (count (propertize (format "! %d" count) 'face 'ponteggio-waiting))))

(defun ponteggio-istantanea-elenco (istantanea)
  "The voci of the elenco of ISTANTANEA, as `tabulated-list-entries' wants them.
One for each garzone, in the one order, each with its id: its cantiere, its
name, its stato in words, and what it asks, if it waits.  A voce is a line,
whatever is asked."
  (seq-map (pcase-lambda (`(,id ,name ,cantiere ,stato))
             (list id
                   (vector (ponteggio-brief (ponteggio-space-name cantiere))
                           (ponteggio-brief name)
                           (pcase stato
                             (`(working) "* lavora")
                             (`(waiting ,_) (propertize "! aspetta" 'face 'ponteggio-waiting))
                             (`(gone) "~ uscito")
                             (_ "fermo"))
                           (pcase stato
                             (`(waiting ,(and tool (pred stringp))) (ponteggio-brief tool))
                             (_ "")))))
           (ponteggio-istantanea-garzoni istantanea)))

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
  "Go to the garzone, or the terminal, named NAME, as `ponteggio-go' does.
Interactively it asks which: the ones no window shows come first."
  (interactive
   (let* ((istantanea (ponteggio-istantanea-read))
          (tutti (ponteggio-istantanea-tutti istantanea))
          (shown-p (lambda (one) (member (car one) (ponteggio-istantanea-mostrati istantanea))))
          (names (seq-map #'cadr (append (seq-remove shown-p tutti) (seq-filter shown-p tutti)))))
     (unless names
       (user-error "No agent: C-c p g opens one"))
     (list (completing-read (format-prompt "Agent" (car names))
                            (ponteggio--names-table names)
                            nil t nil nil (car names)))))
  (ponteggio-go (or (get-buffer name) (user-error "No agent is named %s" name))))

;;;###autoload
(defun ponteggio-next ()
  "Go to the next agent that waits for you, in any space, and say so if none does.
One goes to it as `ponteggio-go' does."
  (interactive)
  (let ((istantanea (ponteggio-istantanea-read)))
    (pcase (ponteggio-istantanea-attese istantanea)
      ('nil (message "Nobody waits for you"))
      ;; The only one that waits is the one one is on: nothing would move, so it is said.
      ((and `(,id) (guard (equal id (ponteggio-istantanea-scelto istantanea))))
       (message "Only this one waits for you"))
      (`(,id . ,_) (ponteggio-go (ponteggio-garzone-of-id id))))))

;;;; The elenco
;;
;; It is a buffer, `*Ponteggio*', and says what the istantanea does.  While a window shows it,
;; it hears two things: that a stato changes, and that the buffers do, which Emacs says when one
;; is opened, closed or renamed.  It hears them from when it is opened to when it is closed:
;; without it, nothing of Ponteggio listens to the buffers.

(defvar-local ponteggio-elenco--written nil
  "The voci the elenco has: if they are the same, nothing is written.")

(defun ponteggio-elenco--place (point)
  "Where POINT is in the elenco: the id of its garzone, its line, its column."
  (save-excursion
    (goto-char point)
    (list (tabulated-list-get-id) (line-number-at-pos) (current-column))))

(defun ponteggio-elenco--line (line)
  "The beginning of LINE of the elenco, or of its last voce if it is shorter."
  (save-excursion
    (goto-char (point-min))
    (forward-line (1- line))
    (when (and (eobp) (not (bobp)))
      (forward-line -1))
    (point)))

(defun ponteggio-elenco--find (place)
  "The point that is at PLACE, as `ponteggio-elenco--place' gave it.
On its garzone, wherever it is now; if it is closed, on the line where it was."
  (pcase-let ((`(,id ,line ,column) place))
    (save-excursion
      (goto-char (or (and id
                          (named-let next ((at (point-min)))
                            (cond ((equal (tabulated-list-get-id at) id) at)
                                  ((< at (point-max))
                                   (next (save-excursion (goto-char at) (forward-line) (point)))))))
                     (ponteggio-elenco--line line)))
      (move-to-column column)
      (point))))

(defun ponteggio-elenco--write (voci)
  "Write VOCI in the elenco one is on; each window stays on its garzone."
  (let ((here (ponteggio-elenco--place (point)))
        (there (seq-map (lambda (window)
                          (list window
                                (ponteggio-elenco--place (window-point window))
                                (line-number-at-pos (window-start window))))
                        (get-buffer-window-list nil nil t))))
    (setq-local ponteggio-elenco--written voci)
    ;; A copy: sorted by a column, the list is changed in place.
    (setq-local tabulated-list-entries (copy-sequence voci))
    (tabulated-list-print)
    (goto-char (ponteggio-elenco--find here))
    (seq-do (pcase-lambda (`(,window ,place ,top))
              (set-window-start window (ponteggio-elenco--line top) t)
              (set-window-point window (ponteggio-elenco--find place)))
            there)))

(defun ponteggio-elenco--revert (&rest _)
  "Read the garzoni again into the elenco one is on."
  (ponteggio-elenco--write (ponteggio-istantanea-elenco (ponteggio-istantanea-read))))

(defun ponteggio-elenco-follow (&rest _)
  "Write the elenco again, if a window shows it and it is not as it says.
For `ponteggio-state-functions' and `buffer-list-update-hook'."
  (when-let* ((elenco (get-buffer "*Ponteggio*"))
              ((eq (buffer-local-value 'major-mode elenco) 'ponteggio-elenco-mode))
              ((get-buffer-window elenco t)))
    (let ((voci (ponteggio-istantanea-elenco (ponteggio-istantanea-read))))
      (unless (equal voci (buffer-local-value 'ponteggio-elenco--written elenco))
        (with-current-buffer elenco (ponteggio-elenco--write voci))))))

(defun ponteggio-elenco--deaf ()
  "Hear nothing more: the elenco is closed."
  (remove-hook 'ponteggio-state-functions #'ponteggio-elenco-follow)
  (remove-hook 'buffer-list-update-hook #'ponteggio-elenco-follow))

(defun ponteggio-elenco-go ()
  "Go to the garzone of the voce one is on, as `ponteggio-go' does."
  (interactive)
  (ponteggio-go (or (ponteggio-garzone-of-id (or (tabulated-list-get-id)
                                                 (user-error "No garzone on this line")))
                    (user-error "It is closed: g reads the garzoni again"))))

(defvar-keymap ponteggio-elenco-mode-map
  :doc "The keys of the elenco: RET goes to a garzone, g reads them again, q closes."
  "RET" #'ponteggio-elenco-go)

(define-derived-mode ponteggio-elenco-mode tabulated-list-mode "Ponteggio"
  "The garzoni, one for each line: where they work, how they are, what they ask.
\\<ponteggio-elenco-mode-map>\\[ponteggio-elenco-go] goes to one, \\[revert-buffer] reads them again,
\\[quit-window] closes."
  (setq-local tabulated-list-format
              [("Cantiere" 12 t) ("Garzone" 28 t) ("Stato" 11 t) ("Chiede" 0 nil)])
  (setq-local tabulated-list-padding 1)
  (setq-local revert-buffer-function #'ponteggio-elenco--revert)
  (tabulated-list-init-header)
  (add-hook 'ponteggio-state-functions #'ponteggio-elenco-follow)
  (add-hook 'buffer-list-update-hook #'ponteggio-elenco-follow)
  (add-hook 'kill-buffer-hook #'ponteggio-elenco--deaf nil t))

;;;###autoload
(defun ponteggio-elenco ()
  "Show the elenco of the garzoni, `*Ponteggio*', where Emacs shows a buffer."
  (interactive)
  (let ((buffer (get-buffer-create "*Ponteggio*")))
    (with-current-buffer buffer
      ;; Already there, it keeps how it is sorted, and the garzone one was on.
      (unless (derived-mode-p 'ponteggio-elenco-mode)
        (ponteggio-elenco-mode))
      (revert-buffer))
    (pop-to-buffer buffer)))

(defvar-keymap ponteggio-command-map
  :doc "The commands of Ponteggio, to bind to a prefix."
  "n" #'ponteggio-next
  "s" #'ponteggio-show
  "e" #'ponteggio-elenco)

(defconst ponteggio--line '(:eval (ponteggio-istantanea-riga (ponteggio-istantanea-read)))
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
