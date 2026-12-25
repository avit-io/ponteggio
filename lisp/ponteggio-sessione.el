;;; ponteggio-sessione.el --- An agent in a buffer: events instead of a terminal  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;; Package-Requires: ((emacs "31.1") (sinopia "0.1.0"))

;;; Commentary:
;; A garzone is a terminal: what one sees there is drawn by the agent, and Emacs does not know
;; what it says.  A session is the same agent without its terminal.  It tells what happens, and
;; takes what one says; the buffer is Emacs's, and what is in it is text one can search and move
;; in.
;;
;; What happens in it is events, a sum, `mestiere-told', and from there it is values.  Where they
;; come from is the channel of the session: an agent that speaks ACP, `ponteggio-acp', or a model
;; with Ponteggio's harness, `ponteggio-harness'.  What one reads of an event is a string,
;; `ponteggio-sessione-show', and the buffer is the events shown one after the other: nothing
;; else is kept.  The state after an event is of any garzone, and is in `ponteggio-events'.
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

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-sum)
(require 'sinopia-edit)
(require 'ponteggio-pontata)
(require 'ponteggio-events)
(require 'ponteggio-garzone)

(declare-function project-root "project")
(defvar diff-default-read-only)

;;;; Channels

;; Who is on the other side of a session is its channel: the last part of its agent, a list whose
;; tag says which, as (session COMMAND TELLS) or (model URL NAME HARNESS).  A session asks it
;; these, and hears of it only events, by `ponteggio-sessione-event'.  Each channel is a file
;; that says how it does them; what holds for all of them is in the commands, below.

(cl-defgeneric ponteggio-canale-tells (channel)
  "The tags of `mestiere-told' that CHANNEL can tell.")

(cl-defgeneric ponteggio-canale-run (channel buffer)
  "Begin, or take up again, with CHANNEL the session that BUFFER is.")

(cl-defgeneric ponteggio-canale-say (channel buffer text)
  "Say TEXT to CHANNEL, for the session in BUFFER, and tell that it is said.
TEXT says something, and no turn is at work.")

(cl-defgeneric ponteggio-canale-answer (channel buffer ask yes)
  "Answer CHANNEL on ASK, an event of the session in BUFFER, and tell it.
YES is t, nil for no, or `always'.")

(cl-defgeneric ponteggio-canale-stop (channel buffer)
  "Have CHANNEL stop the turn at work in the session in BUFFER.")

(cl-defgeneric ponteggio-canale-mode (_channel _buffer id _then)
  "Have the agent of CHANNEL in its mode ID, for BUFFER, and then call THEN.
If it cannot be, THEN is not called, and a note says why."
  (user-error "The agent has no modes, and no %s" id))

(defun ponteggio-sessione-channel (what)
  "The channel of the agent of WHAT, a session; an error if it has none."
  (pcase (ponteggio-garzone--agent what)
    ('nil (user-error "No agent named %s in `ponteggio-agents'" (nth 2 what)))
    (`(agent ,_ ,_ ,_ ,(and channel (pred consp))) channel)
    (_ (user-error "The agent %s has no sessions: a garzone has it" (nth 2 what)))))

;;;; What one reads

(defun ponteggio-sessione--shown (event)
  "What one reads of EVENT, a `mestiere-told', whatever came before it."
  (pcase-exhaustive event
    (`(ready . ,_) "")
    (`(mode ,id) (format "  # the mode is %s\n" id))
    (`(said ,text) (format "\n> %s\n" (string-replace "\n" "\n> " text)))
    (`(reply ,text) (concat "\n" text))
    (`(use ,tool ,input)
     (if (string-empty-p input)
         (format "\n[%s]\n" tool)
       (format "\n[%s] %s\n" tool (mestiere-brief input))))
    (`(result ,ok ,text)
     (let ((brief (mestiere-brief text)))
       (if (string-empty-p brief) "" (format "  %s %s\n" (if ok "=" "!") brief))))
    (`(note ,text) (format "  # %s\n" text))
    (`(ask ,_ ,tool ,_)
     (format "  ? %s asks leave: r shows it, to answer\n" tool))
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
     (format "  %s helper: %s\n" (if ok "=" "!") (mestiere-brief text)))
    (`(goal ,text) (format "\n[goal] %s\n" text))
    (`(reached ,_ ,text) (format "  = goal reached: %s\n" text))))

(defun ponteggio-sessione-show (event &optional before)
  "What one reads of EVENT, a `mestiere-told', after BEFORE: a string.
The buffer of a session is its events, shown one after the other.  A reply
comes in pieces: a piece after a piece goes on the same line, and what follows
the last piece begins a line of its own.  BEFORE is what
`ponteggio-sessione-after' gives."
  (pcase (list (car-safe before) event)
    (`(reply (reply ,text)) text)
    ((and `(,_ (aside . ,_)) (guard (string-empty-p (ponteggio-sessione--shown event)))) "")
    (`(reply ,_) (concat "\n" (ponteggio-sessione--shown event)))
    (_ (ponteggio-sessione--shown event))))

(defun ponteggio-sessione-after (event before)
  "What the event after EVENT is shown after, EVENT being shown after BEFORE.
It is EVENT; but what a helper does and is not shown is passed over: it comes in
the middle of a reply, which goes on."
  (pcase event
    ((and `(aside . ,_) (guard (string-empty-p (ponteggio-sessione--shown event)))) before)
    (_ event)))

(defun ponteggio-sessione-goals-line (goals)
  "What the header of a session says of its GOALS, or nil if it has none."
  (and goals
       (concat "Goals: "
               (mapconcat (pcase-lambda (`(,text . ,reached))
                            (format "%s %s" (if reached "[x]" "[ ]") text))
                          goals " · "))))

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
  "The tags of `mestiere-told' the agent of WHAT can tell, a session.
Nil for what is no session, or whose agent does not say."
  (pcase (and (ponteggio-text-p what) (ponteggio-garzone--agent what))
    (`(agent ,_ ,_ ,_ ,(and channel (pred consp))) (ponteggio-canale-tells channel))))

;;;; The way in

(defvar-local ponteggio-sessione-modes nil
  "The modes the agent gives this session, as it gives them: each has its id.")

(defvar-local ponteggio-sessione-last nil
  "The event the next one of this session is shown after.
See `ponteggio-sessione-after'.")

(defun ponteggio-sessione-text (event before)
  "The text EVENT adds to its session, after BEFORE: what is shown of it.
A change keeps its patch on its text, and what you say is marked: the review
reads there the changes, and where a turn begins, and \\<ponteggio-sessione-mode-map>\\[ponteggio-sessione-next] goes there."
  (let ((text (ponteggio-sessione-show event before)))
    (pcase event
      ((or `(change ,_ ,patch) `(aside ,_ (change ,_ ,patch)))
       (propertize text 'ponteggio-change patch))
      ;; A mark of its own: two things said one after the other are two.
      (`(said ,what) (propertize text 'ponteggio-said (list what)))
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

(defvar-local ponteggio-sessione-first nil
  "What the session is told as soon as it has begun, once; nil for nothing.")

(defvar-local ponteggio-sessione-first-mode nil
  "The mode the agent must be in before it is told the first; nil for any.")

(defun ponteggio-sessione-event (buffer event)
  "Take EVENT, a `mestiere-told', for the session in BUFFER.
This is where the buffer of a session changes, and only here: its state, and
what is known of it; the id and the modes the agent gives it; its header, which
says its goals; and its text, to which what the event shows is added."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (ponteggio-state-tell buffer (list event))
      (pcase event
        (`(ready ,id ,modes)
         (pcase-let ((`(garzone ,who ,agent ,space ,_ ,worktree) ponteggio-buffer-what))
           (setq-local ponteggio-buffer-what
                       (ponteggio-what-garzone who agent space (ponteggio-channel-text id) worktree))
           (setq-local ponteggio-sessione-modes modes))
         ;; What it was opened to be told, it is told as soon as it can hear, and in the mode
         ;; it was opened to be in: if it cannot be, it is not told.
         (let ((first ponteggio-sessione-first))
           (setq-local ponteggio-sessione-first nil)
           (ponteggio-sessione--in-mode buffer ponteggio-sessione-first-mode
                                        (lambda ()
                                          (when first
                                            (with-current-buffer buffer
                                              (ponteggio-sessione-say first))))))))
      ;; To Emacs a % in a header says something else, if there are not two.
      (setq-local header-line-format
                  (when-let* ((line (ponteggio-sessione-goals-line (ponteggio-known 'goals))))
                    (string-replace "%" "%%" line)))
      (ponteggio-sessione--keeping-the-end
       buffer
       (lambda ()
         (let ((inhibit-read-only t))
           (sinopia-edit-apply
            (sinopia-edit (point-max) (point-max)
                          (ponteggio-sessione-text event ponteggio-sessione-last))))))
      (setq-local ponteggio-sessione-last
                  (ponteggio-sessione-after event ponteggio-sessione-last)))
    (force-mode-line-update t)))

(defun ponteggio-sessione-run (buffer)
  "Begin the session that BUFFER is, in BUFFER, and give BUFFER.
If it has an id it is taken up again, and what was read stays; otherwise it is
new, and the agent gives it its id.  It is a new run: what an old one still
tells is not heard."
  (with-current-buffer buffer
    (when (assq 'said ponteggio-buffer-pending)
      (user-error "The agent is in a turn: C-c C-c stops it"))
    (let ((channel (ponteggio-sessione-channel ponteggio-buffer-what)))
      (setq-local ponteggio-garzone-token (ponteggio-garzone-new-token))
      (ponteggio-canale-run channel buffer)))
  buffer)

;;;; The effect

(defvar-keymap ponteggio-sessione-mode-map
  :doc "The keys of a session: RET writes something to say, s says a line; r shows what
is asked, to answer it; n and p go to the next thing one said, and to the one
before; = shows what it has changed, a brings it to your folder, D takes the
garzone and its worktree away; + adds a goal; m chooses the mode of the agent;
C-c C-c stops the turn."
  "RET" #'ponteggio-sessione-write
  "s" #'ponteggio-sessione-say
  "n" #'ponteggio-sessione-next
  "p" #'ponteggio-sessione-previous
  "+" #'ponteggio-sessione-goal
  "m" #'ponteggio-sessione-set-mode
  "C-c C-c" #'ponteggio-sessione-stop
  ;; It reads a file again, and here there is none: what the agent said is not read twice.
  "g" #'undefined)

(define-derived-mode ponteggio-sessione-mode special-mode "Sessione"
  "The mode of a session: what the agent and you have said, to read.
One does not write in it: its keys are commands.

\\{ponteggio-sessione-mode-map}"
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

(defun ponteggio-sessione-open (name what &optional first mode)
  "Open WHAT, a session, in a buffer named NAME, and give the buffer.
The buffer says what it is, as `ponteggio-snapshot-read' reads it.  FIRST, if
given, is said as soon as the session has begun, and in MODE, if given: if the
agent cannot be in it, FIRST is not said."
  (let ((buffer (generate-new-buffer name)))
    (with-current-buffer buffer
      ;; Its directory before its mode: what turns on with the mode is of that directory.
      (setq-local default-directory (ponteggio-folder what))
      (ponteggio-sessione-mode)
      (ponteggio-pontata-mark what)
      (setq-local ponteggio-sessione-first first)
      (setq-local ponteggio-sessione-first-mode mode))
    (condition-case failure
        (ponteggio-sessione-run buffer)
      ;; Nobody is asked about a program that did not begin well.
      (error (when-let* ((process (get-buffer-process buffer))) (delete-process process))
             (kill-buffer buffer)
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
there is there again.  What was written and not said is still there: it is of
this session, whatever it is called now, and of no other that takes its name."
  (interactive nil ponteggio-sessione-mode)
  (let* ((session (current-buffer))
         (name (format "*say: %s*" (buffer-name)))
         (buffer (or (seq-find (lambda (buffer)
                                 (eq (buffer-local-value 'ponteggio-sessione-to buffer) session))
                               (buffer-list))
                     (generate-new-buffer name))))
    (with-current-buffer buffer
      ;; It says who it is for, by the name of now.
      (rename-buffer name t)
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
  (when (string-blank-p text) (user-error "Nothing to say"))
  (when-let* ((why (ponteggio-deaf (current-buffer)))) (user-error "%s" why))
  (ponteggio-canale-say (ponteggio-sessione-channel ponteggio-buffer-what) (current-buffer) text))

(defun ponteggio-sessione-answer (buffer ask yes)
  "Answer the agent of the session in BUFFER on ASK, what it asks: YES, or no.
YES is `always' for leave the agent keeps, if it gives that.  If ASK is asked no
more, nothing is answered: an answer is to what one has read."
  (unless (and (buffer-live-p buffer) (member ask (buffer-local-value 'ponteggio-buffer-pending buffer)))
    (user-error "It asks this no more"))
  (ponteggio-canale-answer
   (ponteggio-sessione-channel (buffer-local-value 'ponteggio-buffer-what buffer)) buffer ask yes))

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

(defun ponteggio-review-show (name directory patch)
  "Show PATCH, of the files of DIRECTORY, that the garzone NAME has made.
It is in `diff-mode': one moves among the files and goes to them as in any diff.
It is shown where Emacs shows what a command makes: Ponteggio says nothing of
where."
  (let ((review (get-buffer-create (format "*review: %s*" name))))
    (with-current-buffer review
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert patch))
      ;; Read-only as Emacs makes a diff so, and not with `read-only-mode': for who has
      ;; `view-read-only' that turns View mode on, which takes the keys of the diff.
      (let ((diff-default-read-only t))
        (diff-mode))
      (setq-local default-directory directory)
      (goto-char (point-min)))
    (pop-to-buffer review)))

(defun ponteggio-sessione-review (buffer &optional all)
  "Show the changes the session in BUFFER tells of its last turn, as a diff.
With ALL, those of the whole session."
  (pcase (ponteggio-sessione-changes buffer all)
    ('nil (user-error "No change in %s" (if all "this session" "the last turn")))
    (patches (ponteggio-review-show (buffer-name buffer) (buffer-local-value 'default-directory buffer)
                                    (apply #'concat patches)))))

(defun ponteggio-sessione--said ()
  "Where the things one said begin in this session, in order."
  (named-let collect ((at (point-min)) (found nil))
    (if (>= at (point-max))
        (reverse found)
      (collect (next-single-property-change at 'ponteggio-said nil (point-max))
               (if (get-text-property at 'ponteggio-said)
                   ;; An empty line is before it, or two after a reply.
                   (cons (save-excursion (goto-char at) (skip-chars-forward "\n") (point)) found)
                 found)))))

(defun ponteggio-sessione-next (&optional n)
  "Go to the next thing one said in this session, or to the one N after.
A negative N goes back."
  (interactive "p" ponteggio-sessione-mode)
  (let* ((n (or n 1))
         (here (point))
         (said (if (> n 0)
                   (seq-filter (lambda (at) (> at here)) (ponteggio-sessione--said))
                 (reverse (seq-filter (lambda (at) (< at here)) (ponteggio-sessione--said))))))
    (unless (zerop n)
      (goto-char (or (nth (1- (abs n)) said)
                     (user-error "You said nothing more %s here" (if (> n 0) "after" "before")))))))

(defun ponteggio-sessione-previous (&optional n)
  "Go to the thing one said before in this session, or to the one N before."
  (interactive "p" ponteggio-sessione-mode)
  (ponteggio-sessione-next (- (or n 1))))

(defun ponteggio-sessione-goal (text)
  "Set TEXT as a goal of the session one is on.
The header says the goals, and the agent reads them, and says when one is
reached, with the tools it is given: goals and goal-reached."
  (interactive (list (read-string "Goal: ")) ponteggio-sessione-mode)
  (when (string-blank-p text) (user-error "No goal"))
  (ponteggio-sessione-event (current-buffer) (mestiere-told-goal (string-trim text))))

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
                (nth (1- n) (ponteggio-known 'goals buffer)))
      ('nil (sinopia-err (format "No goal %s: the tool goals gives those there are" number)))
      (`(,text . ,_)
       (ponteggio-sessione-event buffer (mestiere-told-reached n text))
       (sinopia-ok (format "Goal %s is reached: %s" number text))))))

(defun ponteggio-sessione-stop ()
  "Stop the turn of the agent of the session one is on.
What it asks is answered that the turn is stopped; the agent ends the turn, and
says so."
  (interactive nil ponteggio-sessione-mode)
  (unless (memq (car ponteggio-buffer-state) '(working waiting))
    (user-error "No turn to stop here"))
  (ponteggio-canale-stop (ponteggio-sessione-channel ponteggio-buffer-what) (current-buffer)))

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
  (ponteggio-sessione--in-mode (current-buffer) id (lambda () (message "The mode is %s" id))))

(defun ponteggio-sessione--in-mode (buffer id then)
  "Have the agent of the session in BUFFER in its mode ID, and then call THEN.
A nil ID is the mode it is in.  If the agent cannot be in ID, or puts itself
in another, THEN is not called, and a note says why."
  (if (or (null id) (equal id (ponteggio-known 'mode buffer)))
      (funcall then)
    (ponteggio-canale-mode
     (ponteggio-sessione-channel (buffer-local-value 'ponteggio-buffer-what buffer))
     buffer id then)))

(defun ponteggio-sessione-start (directory &optional agent first mode)
  "Open a session in DIRECTORY with AGENT, and give its buffer; show it nowhere.
AGENT is a name of `ponteggio-agents', and `ponteggio-garzone-agent' when it is
not said.  FIRST, if given, is said to the agent as soon as the session has
begun, as one would write it, and in the mode MODE, if given."
  (let ((what (ponteggio-garzone-new (or agent ponteggio-garzone-agent) directory
                                     (ponteggio-channel-text nil))))
    (ponteggio-sessione-open (ponteggio-garzone-name what) what first mode)))

;;;###autoload
(defun ponteggio-sessione (directory &optional agent)
  "Open a session in DIRECTORY: AGENT without its terminal; go to it.
AGENT is a name of `ponteggio-agents', and `ponteggio-garzone-agent' when it is
not said.  Interactively it asks where, and the project one is in is proposed;
with a prefix argument it asks which agent too."
  (interactive
   (list (ponteggio-read-directory) (ponteggio-read-agent)))
  (ponteggio-go (ponteggio-sessione-start directory agent)))

(keymap-set ponteggio-command-map "S" #'ponteggio-sessione)

(provide 'ponteggio-sessione)
;;; ponteggio-sessione.el ends here
