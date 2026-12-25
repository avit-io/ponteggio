;;; ponteggio-acts.el --- What one does to a garzone from the list  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;; Package-Requires: ((emacs "31.1") (sinopia "0.1.0"))

;;; Commentary:
;; The list `*Ponteggio*' is where one works from: what one does there is done to the garzone at
;; point.  Each act is the command of the garzone's own buffer, said from the list: the same
;; checks, the same effect, and the list stays where it is.
;;
;; r answers what it asks, s says a line to it, G starts it again, k closes it, + opens another
;; in the space, and w is the prefix of who opens one on a worktree of its own; = shows what it has
;; changed, from the disk if it has a worktree, a brings that to your folder, and D takes garzone and
;; worktree away.  An answer is a key of neither the list nor a garzone's buffer, where one reads and
;; n is what comes next: r shows the whole question, with the patch if it is to change a file, and there y, ! and n answer it.
;; What a channel does not do, is not done: in a terminal the agent asks by itself, and r goes there.

;;; Code:

(require 'diff-mode)
(require 'seq)
(require 'ponteggio-pontata)
(require 'ponteggio-garzone)
(require 'ponteggio-sessione)
(require 'ponteggio-acp)
(require 'ponteggio-worktree)

;;;; The question

(defun ponteggio-question--field (name value)
  "How one reads that a tool is given VALUE as NAME: on a line, or under its name."
  (let ((text (if (stringp value) value (json-serialize value))))
    (format "%s:%s%s\n" name (if (string-search "\n" text) "\n" " ") text)))

(defun ponteggio-question--diff (diff)
  "The patch of DIFF, what a tool is to change as ACP has it, in its colours."
  (replace-regexp-in-string
   "^[-+@].*"
   (lambda (line)
     (propertize line 'face (pcase (aref line 0) (?+ 'diff-added) (?- 'diff-removed) (_ 'diff-hunk-header))))
   (mestiere-acp-patch diff) t t))

(defun ponteggio-question (ask space)
  "The whole of ASK, a request of a garzone in SPACE, as one reads it to answer.
First what counts most, as everywhere; then what it is to change, as a patch;
then all else that the tool is given, and that the patch does not have."
  (pcase-let* ((`(ask ,_ ,_ ,request) ask)
               (call (alist-get 'toolCall request))
               (input (alist-get 'rawInput call))
               (input (and (listp input) input))
               (diffs (seq-filter (lambda (part) (equal (alist-get 'type part) "diff"))
                                  (alist-get 'content call)))
               (said (cons (mestiere-tool-what input)
                           (seq-mapcat (lambda (diff) (list (alist-get 'path diff) (alist-get 'oldText diff)
                                                            (alist-get 'newText diff)))
                                       diffs)))
               (more (seq-remove (pcase-lambda (`(,_ . ,value)) (member value said)) input)))
    (string-join
     (append (list (concat (ponteggio-ask-words ask space) "\n"))
             (seq-map #'ponteggio-question--diff diffs)
             (seq-map (pcase-lambda (`(,name . ,value)) (ponteggio-question--field name value)) more)
             ;; Leave given to who knows what is not leave one would give.
             (and (null input) (null diffs)
                  (list "It says no more of it here: its buffer has what came before.\n")))
     "\n")))

(defvar-local ponteggio-question--of nil
  "What is asked here: (BUFFER TOKEN ASK), the garzone, its run, and the request.")

(defun ponteggio-question--answer (yes)
  "Answer YES, `always' or no to what is asked here, and close it.
Only if it is asked still, by the same run of the garzone."
  (pcase-let ((`(,buffer ,token ,ask) ponteggio-question--of)
              (here (current-buffer)))
    ;; Closed first: what one answers can show something else, or be refused.
    (ponteggio-question-leave)
    (when (buffer-live-p here) (kill-buffer here))
    (unless (eq buffer (ponteggio-garzone-of-token token))
      (user-error "It asks this no more"))
    (ponteggio-sessione-answer buffer ask yes)))

(defun ponteggio-question-yes ()
  "Give the leave that is asked here, for this once."
  (interactive nil ponteggio-question-mode)
  (ponteggio-question--answer t))

(defun ponteggio-question-always ()
  "Give the leave that is asked here, for always.
How long always is, and for what, is the agent's: Claude Code keeps it for the
session."
  (interactive nil ponteggio-question-mode)
  (ponteggio-question--answer 'always))

(defun ponteggio-question-no ()
  "Deny the leave that is asked here."
  (interactive nil ponteggio-question-mode)
  (ponteggio-question--answer nil))

(defun ponteggio-question-leave ()
  "Close what is asked here, with no answer: it is asked still."
  (interactive nil ponteggio-question-mode)
  (if-let* ((window (get-buffer-window)))
      (quit-window t window)
    (kill-buffer)))

(defvar-keymap ponteggio-question-mode-map
  :doc "The keys of a question, those with which Emacs asks: y is yes, ! is yes and
not to be asked again, n is no; q leaves it as it is."
  "y" #'ponteggio-question-yes
  "!" #'ponteggio-question-always
  "n" #'ponteggio-question-no
  "q" #'ponteggio-question-leave
  ;; It reads a file again, and here there is none: the question is whole already.
  "g" #'undefined)

(define-derived-mode ponteggio-question-mode special-mode "Question"
  "The mode of what a garzone asks: all of it, to read before one answers.

\\{ponteggio-question-mode-map}"
  (setq-local truncate-lines nil)
  (setq-local word-wrap t))

(defun ponteggio-question-show (buffer ask)
  "Show ASK, what the garzone in BUFFER asks, whole, to be answered."
  (pcase-let ((`(ask ,_ ,_ ,request) ask)
              (question (get-buffer-create (format "*asks: %s*" (buffer-name buffer)))))
    (with-current-buffer question
      (ponteggio-question-mode)
      (setq-local ponteggio-question--of
                  (list buffer (buffer-local-value 'ponteggio-garzone-token buffer) ask))
      (setq-local header-line-format
                  (format "%s asks leave: y yes, %sn no, q leaves it"
                          (string-replace "%" "%%" (buffer-name buffer))
                          (if (ponteggio-sessione-option request 'always) "! always, " "")))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (ponteggio-question ask (ponteggio-folder-of buffer))))
      (goto-char (point-min)))
    (pop-to-buffer question)))

;;;; The acts

(defun ponteggio-acts--garzone ()
  "The garzone one acts on: at point in the list, or that of the buffer one is on."
  (if (derived-mode-p 'ponteggio-list-mode) (ponteggio-list-garzone) (current-buffer)))

(defun ponteggio-acts--on-worktree ()
  "As `ponteggio-acts--garzone', for what is done on a worktree only."
  (let ((buffer (ponteggio-acts--garzone)))
    (pcase (buffer-local-value 'ponteggio-buffer-what buffer)
      (`(garzone ,_ ,_ ,_ ,_ ,(pred stringp)) buffer)
      (_ (user-error "It has no worktree: it works in your folder")))))

(defun ponteggio-answer ()
  "Answer what a garzone asks: show all of it, and there y, ! or n.
It is the one at point in the list, or that of the buffer one is on.  In a
terminal the agent asks by itself: go to it."
  (interactive nil ponteggio-list-mode ponteggio-sessione-mode)
  (let ((buffer (ponteggio-acts--garzone)))
    (unless (eq (car (buffer-local-value 'ponteggio-buffer-state buffer)) 'waiting)
      (user-error "It asks nothing"))
    (if (ponteggio-text-p (buffer-local-value 'ponteggio-buffer-what buffer))
        (ponteggio-question-show
         buffer (assq 'ask (buffer-local-value 'ponteggio-buffer-pending buffer)))
      (ponteggio-go buffer))))

(defun ponteggio-review (&optional all)
  "Show what a garzone has changed, as a diff.
It is the one at point in the list, or that of the buffer one is on.  On a
worktree of its own it is what is there and not in your folder, read from the
disk.  With no worktree it is what it tells, if one speaks to it in text: the
changes of its last turn, or with a prefix argument, ALL, of the whole session."
  (interactive "P" ponteggio-list-mode ponteggio-sessione-mode)
  (let ((buffer (ponteggio-acts--garzone)))
    (pcase (buffer-local-value 'ponteggio-buffer-what buffer)
      (`(garzone ,_ ,_ ,_ ,_ ,(pred stringp)) (ponteggio-worktree-review buffer))
      ((pred ponteggio-text-p) (ponteggio-sessione-review buffer all))
      (_ (user-error "It has no worktree, and in a terminal it does not tell what it changes")))))

(defun ponteggio-bring ()
  "Bring to your folder what a garzone has done on its worktree, if you say so.
It is the one at point in the list, or that of the buffer one is on.  It is what
\\[ponteggio-review] shows, and what you have changed stays.  If one file cannot
be brought none is, and it is said why.  The commit is yours to make."
  (interactive nil ponteggio-list-mode ponteggio-sessione-mode)
  (ponteggio-worktree-take (ponteggio-acts--on-worktree)))

(defun ponteggio-clean ()
  "Take away a garzone and its worktree, if you say so: folder, branch and buffer.
It is the one at point in the list, or that of the buffer one is on.  It says
first what is only there, commits and files, and would be lost."
  (interactive nil ponteggio-list-mode ponteggio-sessione-mode)
  (ponteggio-worktree-put-away (ponteggio-acts--on-worktree)))

(defun ponteggio-list-say ()
  "Say a line to the garzone at point, as one writes to it.
If it cannot hear now it is said before one writes."
  (interactive nil ponteggio-list-mode)
  (let ((buffer (ponteggio-list-garzone)))
    (when-let* ((why (ponteggio-deaf buffer))) (user-error "%s" why))
    (let ((text (read-string (format "Say to %s: " (buffer-name buffer)))))
      (when (string-blank-p text) (user-error "Nothing to say"))
      (unless (buffer-live-p buffer) (user-error "It is closed"))
      (if (ponteggio-text-p (buffer-local-value 'ponteggio-buffer-what buffer))
          (with-current-buffer buffer (ponteggio-sessione-say text))
        (ponteggio-send text buffer)))))

(defun ponteggio-list-again ()
  "Start again the garzone at point, when it has ended."
  (interactive nil ponteggio-list-mode)
  (with-current-buffer (ponteggio-list-garzone) (ponteggio-garzone-again)))

(defun ponteggio-list-close ()
  "Close the garzone at point, as \\[kill-buffer] does: if its program runs, Emacs asks."
  (interactive nil ponteggio-list-mode)
  (kill-buffer (ponteggio-list-garzone)))

(defun ponteggio-list-open (&optional agent)
  "Open another garzone in the space one is in on the list, and go to it.
It is \\[ponteggio-garzone] there, and asks nothing; one that has no terminal is
in text.  AGENT is a name of `ponteggio-agents'; interactively, with a prefix
argument, it asks which."
  (interactive (list (ponteggio-read-agent)) ponteggio-list-mode)
  (let ((agent (or agent ponteggio-garzone-agent)))
    (funcall (pcase (alist-get agent ponteggio-agents)
               ('nil (user-error "No agent named %s in `ponteggio-agents'" agent))
               (`(agent ,_ nil . ,_) #'ponteggio-sessione)
               (_ #'ponteggio-garzone))
             ;; Nobody is there yet: one says where.
             (or (ponteggio-list-space) (ponteggio-read-directory))
             agent)))

(keymap-set ponteggio-list-mode-map "r" #'ponteggio-answer)
(keymap-set ponteggio-sessione-mode-map "r" #'ponteggio-answer)
(keymap-set ponteggio-list-mode-map "=" #'ponteggio-review)
(keymap-set ponteggio-sessione-mode-map "=" #'ponteggio-review)
(keymap-set ponteggio-list-mode-map "a" #'ponteggio-bring)
(keymap-set ponteggio-sessione-mode-map "a" #'ponteggio-bring)
(keymap-set ponteggio-list-mode-map "D" #'ponteggio-clean)
(keymap-set ponteggio-sessione-mode-map "D" #'ponteggio-clean)
(keymap-set ponteggio-list-mode-map "s" #'ponteggio-list-say)
(keymap-set ponteggio-list-mode-map "G" #'ponteggio-list-again)
(keymap-set ponteggio-list-mode-map "k" #'ponteggio-list-close)
(keymap-set ponteggio-list-mode-map "+" #'ponteggio-list-open)
(keymap-set ponteggio-list-mode-map "w" ponteggio-worktree-map)

(provide 'ponteggio-acts)
;;; ponteggio-acts.el ends here
