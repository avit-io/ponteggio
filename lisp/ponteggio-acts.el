;;; ponteggio-acts.el --- What one does to a garzone from the list  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; The list `*Ponteggio*' is where one works from: what one does there is done to the garzone at
;; point.  Each act is the command of the garzone's own buffer, said from the list: the same
;; checks, the same effect, and the list stays where it is.
;;
;; r answers what it asks, s says a line to it, G starts it again, k closes it, + opens another
;; in the space, and w one on a worktree of its own.  An answer is not a key of the list, where n is the next line: r shows the whole
;; question, with the patch if it is to change a file, and there y, a and n are what they are in a garzone's.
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
   (ponteggio-acp-patch diff) t t))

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
               (said (cons (ponteggio-tool-what input)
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
  "Give the leave that is asked here, for always, as long as the agent keeps it."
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
  :doc "The keys of a question: y, a and n answer it, as in the buffer of a garzone;
q leaves it as it is."
  "y" #'ponteggio-question-yes
  "a" #'ponteggio-question-always
  "n" #'ponteggio-question-no
  "q" #'ponteggio-question-leave)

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
                          (if (ponteggio-sessione-option request 'always) "a always, " "")))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (ponteggio-question ask (ponteggio-folder-of buffer))))
      (goto-char (point-min)))
    (pop-to-buffer question)))

;;;; The acts

(defun ponteggio-list-answer ()
  "Answer what the garzone at point asks: show all of it, and there y, a or n.
In a terminal the agent asks by itself: go to it."
  (interactive nil ponteggio-list-mode)
  (let ((buffer (ponteggio-list-garzone)))
    (unless (eq (car (buffer-local-value 'ponteggio-buffer-state buffer)) 'waiting)
      (user-error "It asks nothing"))
    (if (ponteggio-text-p (buffer-local-value 'ponteggio-buffer-what buffer))
        (ponteggio-question-show
         buffer (assq 'ask (buffer-local-value 'ponteggio-buffer-pending buffer)))
      (ponteggio-go buffer))))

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

(defun ponteggio-list--read-agent ()
  "The agent one asks for with a prefix argument; nil with none, for the usual one."
  (and current-prefix-arg
       (intern (completing-read "Agent: " (seq-map #'car ponteggio-agents) nil t))))

(defun ponteggio-list--space ()
  "The space one is in on the list; if nobody is there yet, one says where."
  (or (get-text-property (pos-bol) 'ponteggio-space)
      (ponteggio-list--space-of (ponteggio-list--at))
      (read-directory-name "Garzone in: ")))

(defun ponteggio-list-open (&optional agent)
  "Open another garzone in the space one is in on the list, and go to it.
It asks how to speak to it, if its agent can be spoken to in both ways.  AGENT
is a name of `ponteggio-agents'; interactively, with a prefix argument, it asks
which."
  (interactive (list (ponteggio-list--read-agent)) ponteggio-list-mode)
  (let ((space (ponteggio-list--space))
        (agent (or agent ponteggio-garzone-agent)))
    (funcall (pcase (ponteggio-ask-channel agent (ponteggio-space-name space))
               (`(terminal) #'ponteggio-garzone)
               (_ #'ponteggio-sessione))
             space agent)))

(defun ponteggio-list-worktree (&optional agent)
  "Open a garzone on a worktree of its own, for the space one is in on the list.
It asks the name of the work, as `ponteggio-worktree' does.  AGENT is as in
`ponteggio-list-open'."
  (interactive (list (ponteggio-list--read-agent)) ponteggio-list-mode)
  (let ((space (ponteggio-list--space)))
    (ponteggio-worktree space
                        (ponteggio-worktree--read-name space (or agent ponteggio-garzone-agent))
                        agent)))

(keymap-set ponteggio-list-mode-map "r" #'ponteggio-list-answer)
(keymap-set ponteggio-list-mode-map "s" #'ponteggio-list-say)
(keymap-set ponteggio-list-mode-map "G" #'ponteggio-list-again)
(keymap-set ponteggio-list-mode-map "k" #'ponteggio-list-close)
(keymap-set ponteggio-list-mode-map "+" #'ponteggio-list-open)
(keymap-set ponteggio-list-mode-map "w" #'ponteggio-list-worktree)

(provide 'ponteggio-acts)
;;; ponteggio-acts.el ends here
