;;; ponteggio-about.el --- What Ponteggio is, what it stands on, how it is set  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;; Package-Requires: ((emacs "31.1") (sinopia "0.1.0") (spolvero "0.1.0"))

;;; Commentary:
;; A page, `*Su Ponteggio*', as Emacs has one of itself (`about-emacs').  It says what Ponteggio
;; is and how to begin; and what it stands on, and whether each thing is there: its version,
;; those of the libraries, the agents it knows and whether their programs are found, what it
;; wants of Emacs.  It is the page one opens the first time, and the one one opens when
;; something does not go.
;;
;; It is an application of Spolvero.  Its model is what was read: the facts, the versions the
;; agents gave, the garzoni there are now.  Its view gives a lucido, a function of the model
;; (`ponteggio-about-view').  What comes is a message (`ponteggio-about-update'): what was read,
;; a version, what there is now, a gesture.
;;
;; By itself it only reads.  The facts are read of Emacs; the version of an agent is asked of
;; its program, with --version, by a plan of Sinopia that reads.  What changes something is
;; what one does: a button is a command of Emacs one would give oneself.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'find-func)
(require 'lisp-mnt)
(require 'server)
(require 'sinopia-plan)
(require 'sinopia-steps)
(require 'lucido)
(require 'spolvero-app)
(require 'spolvero-shell)
(require 'ponteggio-pontata)
(require 'ponteggio-garzone)

(defconst ponteggio-about-guide "https://avit-io.github.io/ponteggio/"
  "Where the guide is.")

(defconst ponteggio-about-repository "https://github.com/avit-io/ponteggio"
  "Where the repository is.")

(defconst ponteggio-about-libraries
  '(("Sinopia" "sinopia" "valori, leggi, effetti")
    ("Mestiere" "mestiere" "gli eventi e i lettori")
    ("Spolvero" "spolvero" "le pagine")
    ("mcp-server-lib" "mcp-server-lib" "gli strumenti dei garzoni")
    ("eat" "eat" "un terminale")
    ("vterm" "vterm" "un terminale"))
  "What Ponteggio stands on, besides Emacs: (NAME LIBRARY WHAT-FOR) each.")

;;;; What is read: a value

(defun ponteggio-about-facts (version libraries agents checks)
  "What is read of Emacs for the page: (facts VERSION LIBRARIES AGENTS CHECKS).
VERSION is that of Ponteggio.  LIBRARIES are (NAME STATE WHAT-FOR) each: STATE
is its version, t if it is there and says none, nil if it is not there.  AGENTS
are (NAME PROGRAM FOUND SESSION-PROGRAM SESSION-FOUND) each: the program of the
agent in a terminal and whether it is found, and the same of the one that
speaks ACP, nil if it has none.  CHECKS is an alist of what Ponteggio wants of
Emacs: `server', `mode', `prefix', the key the commands are under, `git', `rg'."
  (list 'facts version libraries agents checks))

;;;; The view: a lucido of the model

(defun ponteggio-about--do (label name &rest gesture)
  "A button LABEL that does GESTURE; NAME says what, to a person."
  (lucido-button label name (cons 'do gesture)))

(defun ponteggio-about--now-line (now)
  "The line that says NOW, (GARZONI SPACES LINE): how many, where, who waits."
  (pcase-let ((`(,garzoni ,spaces ,line) now))
    (lucido-line
     (if (= garzoni 0)
         "Nessun garzone"
       (format "%d %s in %d %s" garzoni (if (= garzoni 1) "garzone" "garzoni")
               spaces (if (= spaces 1) "cantiere" "cantieri")))
     (and (not (string-empty-p line)) (list " · " (lucido-span :class 'warning line))))))

(defun ponteggio-about--library (library)
  "The row of LIBRARY, (NAME STATE WHAT-FOR): its version, or that it is not there."
  (pcase-let ((`(,name ,state ,what-for) library))
    (lucido-row name
                (cond ((stringp state) state)
                      (state "c'è")
                      (t (lucido-span :class 'shadow "—")))
                (and (not (string-empty-p what-for)) what-for))))

(defun ponteggio-about--agent (agent versions)
  "The row of AGENT, as the facts have it: its version, and its channels.
The version is what VERSIONS has of it.  And what is missing, if a program of
it is not found."
  (pcase-let* ((`(,name ,program ,found ,session ,session-found) agent)
               (channels (seq-filter #'identity (list (and found "terminale")
                                                      (and session-found "testo"))))
               (missing (seq-uniq (seq-filter #'identity
                                              (list (and (not found) program)
                                                    (and session (not session-found) session))))))
    (lucido-row (symbol-name name)
                (pcase (alist-get name versions)
                  ((guard (not found)) (lucido-span :class 'shadow "—"))
                  (`(ok ,text) (car (split-string (string-trim text) "\n")))
                  (`(err . ,_) "?")
                  (_ "…"))
                (if channels (string-join channels " · ") (lucido-span :class 'shadow "—"))
                (and missing (lucido-span :class 'warning (concat "manca " (string-join missing ", ")))))))

(defconst ponteggio-about--checks
  '((server "Emacs è un server" "Emacs non è un server"
            "Un agente nel terminale racconta a Emacs ciò che fa, e non lo trova."
            "M-x server-start")
    (mode "ponteggio-mode è acceso" "ponteggio-mode è spento"
          "La riga di modo non dice chi ti aspetta."
          "M-x ponteggio-mode")
    (prefix "i comandi sono sotto %s" "nessun tasto per i comandi"
            "I comandi ci sono, con M-x: un prefisso li mette sotto un tasto."
            "(keymap-set ponteggio-mode-map \"C-c p\" ponteggio-command-map)")
    (git "git, per i worktree" "manca git"
         "Un garzone su un worktree suo lo fa git.")
    (rg "rg, per cercare" "manca rg (ripgrep)"
        "Un garzone che legge soltanto cerca con quello."))
  "What Ponteggio wants of Emacs: (TAG WELL BADLY . WHAT-TO-DO) each.
WELL is said when it is there, and may have a %s for what was found; BADLY when
it is not, and WHAT-TO-DO are the lines under it then.")

(defun ponteggio-about--check (check)
  "The node of CHECK, (TAG . VALUE): a row that says it is well, or is not.
If it is not, what to do is under it, and open."
  (pcase-let* ((`(,tag . ,value) check)
               (`(,well ,badly . ,what-to-do) (alist-get tag ponteggio-about--checks)))
    (if value
        (lucido-row (lucido-span :class 'success "✓")
                    (if (stringp value) (format well value) well))
      (lucido-fold :id tag
                   (lucido-row (lucido-span :class 'warning "!") badly)
                   (seq-map #'lucido-line what-to-do)))))

(defun ponteggio-about-view (model)
  "The page of MODEL, (FACTS VERSIONS NOW): a lucido.
FACTS are what was read, nil before; VERSIONS an alist from the name of an agent
to what its program answered, (ok TEXT) or (err REASON); NOW what there is,
\(GARZONI SPACES LINE)."
  (pcase-let* ((`(,facts ,versions ,now) model)
               (`(,_ ,version ,libraries ,agents ,checks) facts))
    (lucido-stack
     (lucido-line :class 'heading "Ponteggio" (and version (list " " version)))
     (lucido-line "Garzoni e terminali nei buffer di Emacs,")
     (lucido-line "e una riga che dice chi ti aspetta.")
     (lucido-line)
     (lucido-line (ponteggio-about--do "Apri l'elenco" "apri l'elenco dei garzoni" 'list)
                  "  "
                  (ponteggio-about--do "Apri un garzone qui" "apri un garzone dove sei" 'open)
                  "  "
                  (ponteggio-about--do "La guida" "apri la guida" 'browse ponteggio-about-guide))
     (lucido-line)
     (if (null facts)
         (lucido-line :class 'shadow "Leggo…")
       (list
        (lucido-section 'now "Ora" (and now (ponteggio-about--now-line now)))
        (lucido-line)
        (lucido-section 'libraries "Su che cosa sta"
                        (lucido-table (seq-map #'ponteggio-about--library libraries)))
        (lucido-line)
        (lucido-section 'agents "Gli agenti"
                        (lucido-table :columns '("Agente" ("Versione" :max-width 24) "Canali")
                                      (seq-map (lambda (agent) (ponteggio-about--agent agent versions))
                                               agents)))
        (lucido-line)
        (lucido-section 'checks "Com'è messo"
                        (lucido-table (seq-map #'ponteggio-about--check checks)))
        (lucido-line)
        (lucido-section
         'read "Dove leggere"
         (lucido-line (ponteggio-about--do "La guida" "apri la guida" 'browse ponteggio-about-guide)
                      "  "
                      (ponteggio-about--do "Il disegno" "apri il disegno" 'browse
                                           (concat ponteggio-about-repository
                                                   "/blob/main/docs/design.org"))
                      "  "
                      (ponteggio-about--do "Il repository" "apri il repository" 'browse
                                           ponteggio-about-repository)))
        (lucido-line)
        (lucido-line (ponteggio-about--do "Copia queste informazioni"
                                          "copia il testo della pagina" 'copy)))))))

;;;; The update: what comes, and what follows

(defun ponteggio-about--version (name program)
  "The steps that ask PROGRAM its version, for the agent NAME: they only read.
They give the message (version NAME RESULT)."
  (sinopia-steps-use (sinopia-steps-effect #'sinopia-effect-ask (list program "--version"))
                     (lambda (result) (sinopia-steps-done (list 'version name result)))))

(defun ponteggio-about--copy ()
  "Put the text of the page one is on where Emacs keeps what was copied."
  (kill-new (buffer-substring-no-properties (point-min) (point-max)))
  (message "Copiato: ora lo puoi incollare"))

(defun ponteggio-about-update (message model)
  "The step of the page from MODEL when MESSAGE comes.
\(read FACTS NOW): Emacs was read; the agents whose program is found are asked
their version.  (version NAME RESULT): one answered.  (now NOW): the garzoni
changed.  (keep): they changed, and no one was looking.  (refresh): one asked
to read again.  (do . GESTURE): one pressed a button: `list', `open', `copy',
or `browse' and where."
  (pcase-let ((`(,facts ,versions ,now) model))
    (pcase-exhaustive message
      (`(read ,(and read `(facts ,_ ,_ ,agents ,_)) ,now)
       (apply #'spolvero-step (list read versions now)
              (seq-map (pcase-lambda (`(,name ,program . ,_))
                         (spolvero-order-perform (ponteggio-about--version name program)))
                       (seq-filter (lambda (agent) (nth 2 agent)) agents))))
      (`(version ,name ,result)
       (spolvero-step (list facts
                            (cons (cons name result)
                                  (seq-remove (lambda (one) (eq (car one) name)) versions))
                            now)))
      (`(now ,now) (spolvero-step (list facts versions now)))
      ('(keep) (spolvero-step model))
      ('(refresh) (spolvero-step model (spolvero-order-ask #'ponteggio-about--read)))
      ('(do list) (spolvero-step model (spolvero-order-do #'ponteggio-list)))
      ('(do open) (spolvero-step model (spolvero-order-do #'ponteggio-about--open)))
      ('(do copy) (spolvero-step model (spolvero-order-do #'ponteggio-about--copy)))
      (`(do browse ,url) (spolvero-step model (spolvero-order-do (lambda () (browse-url url))))))))

;;;; Reading: what Emacs knows

(defun ponteggio-about--state (library)
  "Whether LIBRARY is there: its version, t if it says none, nil if it is not."
  (let ((file (ignore-errors (find-library-name library))))
    (cond (file (or (ignore-errors (lm-version file)) t))
          ((locate-library library) t))))

(defun ponteggio-about--found (program)
  "Whether PROGRAM is found, as Emacs would find it to run it."
  (and program (executable-find program) t))

(defun ponteggio-about--now ()
  "What there is now: (GARZONI SPACES LINE), as the list and the mode line say."
  (let ((snapshot (ponteggio-snapshot-read)))
    (list (length (ponteggio-snapshot-garzoni snapshot))
          (length (ponteggio-snapshot-sections snapshot))
          (substring-no-properties (ponteggio-snapshot-line snapshot)))))

(defun ponteggio-about--read ()
  "Read Emacs, and give the message that says it: (read FACTS NOW)."
  (list 'read
        (ponteggio-about-facts
         (let ((version (ponteggio-about--state "ponteggio"))) (and (stringp version) version))
         (cons (list "Emacs" emacs-version "")
               (seq-map (pcase-lambda (`(,name ,library ,what-for))
                          (list name (ponteggio-about--state library) what-for))
                        ponteggio-about-libraries))
         (seq-map (pcase-lambda (`(,name . (agent ,command ,_ ,_ ,session)))
                    (let ((program (car command))
                          (session-program (car (nth 1 session))))
                      (list name program (ponteggio-about--found program)
                            session-program (ponteggio-about--found session-program))))
                  ponteggio-agents)
         (list (cons 'server (and server-process t))
               (cons 'mode (bound-and-true-p ponteggio-mode))
               ;; Among the keys that hold now, or in the map of the mode, where the
               ;; guide says to put it.
               (cons 'prefix (let ((key (or (where-is-internal ponteggio-command-map nil t)
                                            (where-is-internal ponteggio-command-map
                                                               (list ponteggio-mode-map) t))))
                               (and key (key-description key))))
               (cons 'git (ponteggio-about--found "git"))
               (cons 'rg (ponteggio-about--found "rg"))))
        (ponteggio-about--now)))

(defun ponteggio-about--heard (&rest _)
  "The message of what a hook said, in the buffer of the page.
What there is now, if a window shows the page; if none does, it is not read."
  (if (get-buffer-window (current-buffer) t)
      (list 'now (ponteggio-about--now))
    '(keep)))

(defun ponteggio-about--open ()
  "Open a garzone where one is, as `ponteggio-garzone' does when one gives it."
  (call-interactively #'ponteggio-garzone))

(defun ponteggio-about--app ()
  "The page as an application of Spolvero: it starts with nothing, and reads."
  (spolvero-app :init (spolvero-step (list nil nil nil) (spolvero-order-ask #'ponteggio-about--read))
                :update #'ponteggio-about-update
                :view #'ponteggio-about-view
                :subscriptions
                (lambda (_model)
                  (seq-map (lambda (hook) (spolvero-sub (spolvero-hook hook) #'ponteggio-about--heard))
                           '(ponteggio-state-functions buffer-list-update-hook)))))

;;;; The command

(define-derived-mode ponteggio-about-mode spolvero-shell-mode "Su Ponteggio"
  "What Ponteggio is, what it stands on, and how it is set.
RET on a button does what it says, \\[lucido-toggle] opens and closes a part,
\\[revert-buffer] reads again, \\[quit-window] leaves."
  ;; g, in a buffer one only looks at, reads again: here what is read is Emacs.
  (setq-local revert-buffer-function
              (lambda (&rest _) (spolvero-shell-send (current-buffer) '(refresh)))))

;;;###autoload
(defun ponteggio-about ()
  "Show what Ponteggio is, what it stands on, and how it is set: `*Su Ponteggio*'.
As `about-emacs' does of Emacs.  One goes to it as `ponteggio-go' does."
  (interactive)
  (ponteggio-go (spolvero-shell-start "*Su Ponteggio*" (ponteggio-about--app) #'ponteggio-about-mode)))

(keymap-set ponteggio-command-map "a" #'ponteggio-about)

(provide 'ponteggio-about)
;;; ponteggio-about.el ends here
