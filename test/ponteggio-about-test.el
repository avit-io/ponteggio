;;; ponteggio-about-test.el --- The page that says what Ponteggio is, and how it is set  -*- lexical-binding: t; -*-

;;; Commentary:
;; The page is an application of Spolvero: what it shows is a function of what was read, and
;; what it does is said by its update.  So most of this is on values; the last tests open the
;; buffer.

;;; Code:

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'cl-lib)
(require 'sinopia-law)
(require 'sinopia-plan)
(require 'lucido)
(require 'spolvero)
(require 'ponteggio)

(defconst ponteggio-about-test--facts
  (ponteggio-about-facts
   "0.1.0"
   '(("Emacs" "31.1" "") ("Sinopia" "0.1.0" "valori, leggi, effetti")
     ("Mestiere" "0.1.0" "gli eventi e i lettori") ("Spolvero" "0.1.0" "le pagine")
     ("acp" "0.18" "il canale testo") ("mcp-server-lib" "0.4" "gli strumenti dei garzoni")
     ("eat" t "un terminale") ("vterm" nil "un terminale"))
   '((claude "claude" t "claude-agent-acp" nil) (qwen "qwen" nil "qwen" nil) (shell "/bin/sh" t nil nil))
   '((server . t) (mode . nil) (prefix . "C-c p") (git . t) (rg . nil)))
  "What was read, once: an agent that is there, one that is not, a shell.")

(defun ponteggio-about-test--orders (step tag)
  "The orders of STEP that are of TAG."
  (seq-filter (lambda (order) (eq (car order) tag)) (spolvero-step-orders step)))

;;;; The page, as it is read

(ert-deftest ponteggio-about-page-is-read ()
  "A page, as one reads it: the laws say what holds of all of them."
  (should (equal (lucido-seen
                  (ponteggio-about-view
                   (list ponteggio-about-test--facts
                         '((claude ok "2.0.14 (Claude Code)\n") (shell err "exit 2"))
                         '(3 2 "! 1 • 1"))))
                 (string-join
                  '("Ponteggio 0.1.0"
                    "Garzoni e terminali nei buffer di Emacs,"
                    "e una riga che dice chi ti aspetta."
                    ""
                    "[Apri l'elenco]  [Apri un garzone qui]  [La guida]"
                    ""
                    "Ora"
                    "  3 garzoni in 2 cantieri · ! 1 • 1"
                    ""
                    "Su che cosa sta"
                    "  Emacs           31.1"
                    "  Sinopia         0.1.0  valori, leggi, effetti"
                    "  Mestiere        0.1.0  gli eventi e i lettori"
                    "  Spolvero        0.1.0  le pagine"
                    "  acp             0.18   il canale testo"
                    "  mcp-server-lib  0.4    gli strumenti dei garzoni"
                    "  eat             c'è    un terminale"
                    "  vterm           —      un terminale"
                    ""
                    "Gli agenti"
                    "  Agente  Versione              Canali"
                    "  claude  2.0.14 (Claude Code)  terminale  manca claude-agent-acp"
                    "  qwen    —                     —          manca qwen"
                    "  shell   ?                     terminale"
                    ""
                    "Com'è messo"
                    "  ✓  Emacs è un server"
                    "  !  ponteggio-mode è spento"
                    "    La riga di modo non dice chi ti aspetta."
                    "    M-x ponteggio-mode"
                    "  ✓  i comandi sono sotto C-c p"
                    "  ✓  git, per i worktree"
                    "  !  manca rg (ripgrep)"
                    "    Un garzone che legge soltanto cerca con quello."
                    ""
                    "Dove leggere"
                    "  [La guida]  [Il disegno]  [Il repository]"
                    ""
                    "[Copia queste informazioni]")
                  "\n")))
  ;; Before anything is read there is the page all the same, and it says it is reading.
  (should (string-search "Leggo…" (lucido-seen (ponteggio-about-view (list nil nil nil)))))
  ;; An agent that is there and has not answered yet.
  (should (string-match-p "claude +… +terminale"
                          (lucido-seen (ponteggio-about-view (list ponteggio-about-test--facts nil nil)))))
  ;; No garzone, and one.
  (should (string-search "Nessun garzone"
                         (lucido-seen (ponteggio-about-view
                                       (list ponteggio-about-test--facts nil '(0 0 ""))))))
  (should (string-search "1 garzone in 1 cantiere\n"
                         (lucido-seen (ponteggio-about-view
                                       (list ponteggio-about-test--facts nil '(1 1 "")))))))

;;;; The update

(ert-deftest ponteggio-about-update-examples ()
  "What comes is taken in: what was read, a version, what there is now, a gesture."
  (let* ((app (ponteggio-about--app))
         (start (spolvero-app-init app))
         (read (ponteggio-about-update (list 'read ponteggio-about-test--facts '(1 1 ""))
                                       (spolvero-step-model start))))
    ;; It starts with nothing, and asks Emacs.
    (should (equal (spolvero-step-model start) '(nil nil nil)))
    (should (equal (seq-map #'car (spolvero-step-orders start)) '(ask)))
    ;; What was read is the model; the agents that are there are asked their version.
    (should (equal (spolvero-step-model read) (list ponteggio-about-test--facts nil '(1 1 ""))))
    (should (equal (length (ponteggio-about-test--orders read 'perform)) 2))
    ;; A version that comes is of its agent; one that comes again takes its place.
    (let ((model (spolvero-step-model
                  (spolvero-app-run app '((version claude (ok "1\n")) (version claude (ok "2\n")))
                                    read))))
      (should (equal (nth 1 model) '((claude ok "2\n")))))
    (should (equal (nth 2 (spolvero-step-model
                           (ponteggio-about-update '(now (2 1 "! 1")) (spolvero-step-model read))))
                   '(2 1 "! 1")))
    (should (equal (ponteggio-about-update '(keep) (spolvero-step-model read))
                   (spolvero-step (spolvero-step-model read))))
    ;; g reads again.
    (should (equal (seq-map #'car (spolvero-step-orders
                                   (ponteggio-about-update '(refresh) (spolvero-step-model read))))
                   '(ask)))
    ;; A gesture is a command of Emacs, done as it is.
    (should (equal (spolvero-step-orders (ponteggio-about-update '(do list) (spolvero-step-model read)))
                   (list (spolvero-order-do #'ponteggio-list))))
    (should (equal (seq-map #'car (spolvero-step-orders
                                   (ponteggio-about-update '(do copy) (spolvero-step-model read))))
                   '(do)))))

;;;; The laws

(defun ponteggio-about-test--gen-facts ()
  "A generator of what can be read: each thing there, or not."
  (let ((there (sinopia-gen-element '(t nil))))
    (sinopia-gen-map
     (pcase-lambda (`(,eat ,claude ,claude-acp ,qwen ,server ,mode ,prefix ,git ,rg))
       (ponteggio-about-facts
        "0.1.0"
        (list '("Emacs" "31.1" "") (list "eat" eat "un terminale"))
        (list (list 'claude "claude" claude "claude-agent-acp" claude-acp)
              (list 'qwen "qwen" qwen "qwen" qwen)
              '(shell "/bin/sh" t nil nil))
        (list (cons 'server server) (cons 'mode mode) (cons 'prefix (and prefix "C-c p"))
              (cons 'git git) (cons 'rg rg))))
     (sinopia-gen-tuple (make-list 9 there)))))

(defun ponteggio-about-test--read (facts)
  "The step of the page that had nothing, when FACTS are read."
  (ponteggio-about-update (list 'read facts '(0 0 "")) '(nil nil nil)))

(defconst ponteggio-about-test-laws
  (list
   (sinopia-law
    'about-says-what-is-missing
    "Each thing Ponteggio wants and is not there has a line that says so, and under it what to do."
    (list (ponteggio-about-test--gen-facts))
    (lambda (facts)
      (let* ((lucido (ponteggio-about-view (list facts nil '(0 0 ""))))
             (lines (split-string (lucido-seen lucido) "\n"))
             (missing (seq-filter (lambda (check) (null (cdr check))) (nth 4 facts)))
             (marked (seq-positions lines "! " (lambda (line mark) (string-prefix-p mark (string-trim-left line))))))
        (and (equal (length marked) (length missing))
             ;; Under each, further in, what to do: it is open.
             (seq-every-p (lambda (place)
                            (string-prefix-p "    " (or (nth (1+ place) lines) "")))
                          marked)
             ;; An agent of which nothing is found says what is missing.
             (seq-every-p (pcase-lambda (`(,name ,program ,found ,_ ,session-found))
                            (or found session-found
                                (seq-some (lambda (line)
                                            (and (string-prefix-p (symbol-name name) (string-trim-left line))
                                                 (string-search (concat "manca " program) line)))
                                          lines)))
                          (nth 3 facts))))))
   (sinopia-law
    'about-asks-only-who-is-there
    "The version is asked of the agents whose program is found, and of no other."
    (list (ponteggio-about-test--gen-facts))
    (lambda (facts)
      (equal (length (ponteggio-about-test--orders (ponteggio-about-test--read facts) 'perform))
             (seq-count (lambda (agent) (nth 2 agent)) (nth 3 facts)))))
   (sinopia-law
    'about-reads-and-changes-nothing
    "What the page does by itself only reads: no plan of it has an effect that changes, says or leaves."
    (list (ponteggio-about-test--gen-facts))
    (lambda (facts)
      (seq-every-p (lambda (order)
                     (seq-every-p (lambda (effect) (eq (sinopia-effect-kind effect) 'reads))
                                  (spolvero-command-plan (nth 1 order) #'ignore)))
                   (ponteggio-about-test--orders (ponteggio-about-test--read facts) 'perform)))))
  "The laws of the page.")

(seq-do #'sinopia-law-ert ponteggio-about-test-laws)

;;;; Reading, for true

(ert-deftest ponteggio-about-reads-what-there-is ()
  "What is read of this Emacs has the shape the page shows, and knows Ponteggio."
  (pcase-let ((`(read (facts ,version ,libraries ,agents ,checks) (,garzoni ,spaces ,line))
               (ponteggio-about--read)))
    (should (equal version "0.1.0"))
    (should (equal (seq-map #'car libraries)
                   '("Emacs" "Sinopia" "Mestiere" "Spolvero" "acp" "mcp-server-lib" "eat" "vterm")))
    (should (equal (nth 1 (car libraries)) emacs-version))
    (should (seq-every-p (lambda (library) (nth 1 library)) (seq-take libraries 5)))
    (should (equal (seq-map #'car agents) (seq-map #'car ponteggio-agents)))
    (should (equal (seq-map #'car checks) '(server mode prefix git rg)))
    (should (natnump garzoni))
    (should (natnump spaces))
    (should (stringp line))
    (should (null (text-properties-at 0 (concat line " "))))))

(ert-deftest ponteggio-about-sees-the-prefix ()
  "The check of the prefix says the key the commands are under, when there is one."
  (let ((ponteggio-mode-map (make-sparse-keymap)))
    (should (equal (alist-get 'prefix (nth 4 (nth 1 (ponteggio-about--read)))) nil))
    (keymap-set ponteggio-mode-map "C-c p" ponteggio-command-map)
    (should (equal (alist-get 'prefix (nth 4 (nth 1 (ponteggio-about--read)))) "C-c p"))))

;;;; The buffer

(defun ponteggio-about-test--with (then)
  "Call THEN in the page, opened on what `ponteggio-about-test--facts' says."
  (let ((read 0) (now '(1 1 "")))
    (cl-letf (((symbol-function 'ponteggio-about--read)
               (lambda ()
                 (setq read (1+ read))
                 ;; No agent is there: no program is run by a test.
                 (list 'read
                       (pcase-let ((`(facts ,version ,libraries ,agents ,checks) ponteggio-about-test--facts))
                         (ponteggio-about-facts
                          version libraries
                          (seq-map (pcase-lambda (`(,name ,program ,_ ,session ,_))
                                     (list name program nil session nil))
                                   agents)
                          checks))
                       now)))
              ((symbol-function 'ponteggio-about--now) (lambda () (list 5 3 "! 2"))))
      (save-window-excursion
        (let ((inhibit-message t))
          (ponteggio-about)
          (unwind-protect
              (funcall then (lambda () read))
            (kill-buffer "*Su Ponteggio*")))))))

(ert-deftest ponteggio-about-opens-the-page ()
  "The command opens the page, where Emacs shows a buffer, and one is in it."
  (ponteggio-about-test--with
   (lambda (_read)
     (should (equal (buffer-name) "*Su Ponteggio*"))
     (should (derived-mode-p 'ponteggio-about-mode))
     (should (derived-mode-p 'spolvero-shell-mode))
     (should (string-prefix-p "Ponteggio 0.1.0\n" (buffer-string)))
     (should (string-search "1 garzone in 1 cantiere" (buffer-string)))
     (should (eq (keymap-lookup ponteggio-command-map "a") 'ponteggio-about)))))

(ert-deftest ponteggio-about-gestures-are-commands-of-emacs ()
  "RET on a button does its command; g reads again; what changes is heard."
  (ponteggio-about-test--with
   (lambda (read)
     (let ((done nil))
       (cl-letf (((symbol-function 'ponteggio-list) (lambda () (interactive) (setq done (cons 'list done))))
                 ((symbol-function 'browse-url) (lambda (url &rest _) (setq done (cons url done)))))
         (goto-char (point-min))
         (search-forward "[Apri l'elenco")
         (should (button-at (point)))
         (execute-kbd-macro (kbd "RET"))
         (search-forward "[La guida")
         (execute-kbd-macro (kbd "RET"))
         (should (equal done '("https://avit-io.github.io/ponteggio/" list))))
       ;; Copying takes the text, what is closed too.
       (goto-char (point-min))
       (search-forward "[Copia")
       (execute-kbd-macro (kbd "RET"))
       (should (equal (current-kill 0) (buffer-substring-no-properties (point-min) (point-max))))
       (should (equal (funcall read) 1))
       (revert-buffer)
       (should (equal (funcall read) 2))
       ;; A garzone changes: the page hears it, and says what there is now.
       (spolvero-shell-hear (current-buffer) '(hook ponteggio-state-functions nil) nil)
       (should (string-search "5 garzoni in 3 cantieri · ! 2" (buffer-string)))
       (should (equal (seq-sort #'string< (seq-map #'symbol-name (seq-map #'cadr (spolvero-shell-listening (current-buffer)))))
                      '("buffer-list-update-hook" "ponteggio-state-functions")))))))

(provide 'ponteggio-about-test)
;;; ponteggio-about-test.el ends here
