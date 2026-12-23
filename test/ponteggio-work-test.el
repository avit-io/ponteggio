;;; ponteggio-work-test.el --- The laws of working from the list  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws of docs/design.org, « Agire dall'elenco ».  The garzoni are those of
;; ponteggio-garzone-test.el, and the keys are pressed in `*Ponteggio*'.  No program runs in
;; them: whether one does, and what is typed to it, is said here.
;;
;; `make test' loads the files by their names, and this one needs two others: its own is after.

;;; Code:

(require 'cl-lib)
(require 'comint)
(require 'diff-mode)
(require 'dired)
(require 'ert)
(require 'project)
(require 'seq)
(require 'sinopia-law)
(require 'ponteggio)
(let ((here (file-name-directory (or load-file-name buffer-file-name))))
  (require 'ponteggio-garzone-test (expand-file-name "ponteggio-garzone-test" here))
  (require 'ponteggio-snapshot-test (expand-file-name "ponteggio-snapshot-test" here)))

(defvar ponteggio-work-test--typed nil
  "What was typed in the terminals, the last first: (BUFFER TEXT).")

(defun ponteggio-work-test--try (thunk)
  "Call THUNK where the program of each garzone in a terminal runs until it is gone.
Give `done', or `refused' if it says that it cannot be.  A line one is asked for is
\"go on\"."
  (cl-letf (((symbol-function 'get-buffer-process)
             (lambda (buffer)
               (let ((buffer (get-buffer buffer)))
                 (and (equal (nth 4 (buffer-local-value 'ponteggio-buffer-what buffer)) '(terminal))
                      (not (equal (buffer-local-value 'ponteggio-buffer-state buffer) '(gone)))
                      buffer))))
            ((symbol-function 'process-send-string)
             (lambda (process text) (push (list process text) ponteggio-work-test--typed)))
            ((symbol-function 'read-string) (lambda (&rest _) "go on"))
            ;; What Emacs asks, before it closes one that runs, is Emacs's.
            (kill-buffer-query-functions nil))
    (condition-case nil (progn (funcall thunk) 'done)
      (user-error 'refused))))

(defun ponteggio-work-test--press (&rest keys)
  "Press KEYS, one after the other, where one is: the first in `*Ponteggio*'."
  (select-window (get-buffer-window "*Ponteggio*"))
  (ponteggio-work-test--try
   (lambda () (seq-do (lambda (key) (call-interactively (key-binding (kbd key)))) keys))))

(defconst ponteggio-work-test--acts '(say yes always no again close)
  "What one does to a garzone.")

(defun ponteggio-work-test--by-list (id act)
  "Do ACT to the garzone ID from its row in the list."
  (ponteggio-snapshot-test--on id)
  (pcase-exhaustive act
    ('say (ponteggio-work-test--press "s"))
    ('yes (ponteggio-work-test--press "r" "y"))
    ('always (ponteggio-work-test--press "r" "!"))
    ('no (ponteggio-work-test--press "r" "n"))
    ('again (ponteggio-work-test--press "G"))
    ('close (ponteggio-work-test--press "k"))))

(defun ponteggio-work-test--there (id act)
  "Do ACT to the garzone ID in its buffer."
  (let ((buffer (ponteggio-garzone-test--get id)))
    (with-current-buffer buffer
      (ponteggio-work-test--try
       (lambda ()
         (pcase-exhaustive act
           ('say (if (ponteggio-text-p ponteggio-buffer-what)
                     (call-interactively (key-binding (kbd "s")))
                   (ponteggio-send "go on" buffer)))
           ((or 'yes 'always 'no)
            (unless (ponteggio-text-p ponteggio-buffer-what) (user-error "It asks by itself"))
            (switch-to-buffer buffer)
            (seq-do (lambda (key) (call-interactively (key-binding (kbd key))))
                    (list "r" (pcase act ('yes "y") ('always "!") (_ "n")))))
           ('again (ponteggio-garzone-again))
           ('close (kill-buffer buffer))))))))

(defun ponteggio-work-test--after (steps n then)
  "What THEN gives, called with the ids of the garzoni STEPS opened and one of them.
It is the one of N among those that are there; t if none is."
  (let ((ponteggio-garzone-test--heard nil)
        (ponteggio-work-test--typed nil))
    (ponteggio-snapshot-test--with-list
     (lambda ()
       (let ((ids (seq-reduce #'ponteggio-garzone-test--step steps nil)))
         (pcase (seq-filter #'ponteggio-garzone-test--get ids)
           ('nil t)
           (open (funcall then ids (nth (% n (length open)) open)))))))))

(defun ponteggio-work-test--gen-act ()
  "A generator of what one does."
  (sinopia-gen-element ponteggio-work-test--acts))

(defun ponteggio-work-test--in-text-p (id)
  "Whether one speaks in text to the garzone ID."
  (ponteggio-text-p (buffer-local-value 'ponteggio-buffer-what (ponteggio-garzone-test--get id))))

(defconst ponteggio-work-test-laws
  (list
   (sinopia-law
    'act-is-on-the-garzone-one-is-on
    "What one does is done to the garzone at point, though it was renamed since: to no other.
And the list is where it was, with its windows: one does it from there."
    (list (ponteggio-garzone-test--gen-steps) (sinopia-gen-nat) (ponteggio-work-test--gen-act))
    (lambda (steps n act)
      (ponteggio-work-test--after
       steps n
       (lambda (ids id)
         (let* ((others (remove id ids))
                (before (seq-map #'ponteggio-garzone-test--see others))
                (goes (and (memq act '(yes always no)) (not (ponteggio-work-test--in-text-p id)))))
           ;; The list does not hear that the names go around.
           (let* ((buffer-list-update-hook nil)
                  (there (seq-filter #'ponteggio-garzone-test--get ids))
                  (names (seq-map (lambda (one) (buffer-name (ponteggio-garzone-test--get one))) there))
                  (named (progn
                           (seq-mapn (lambda (one name)
                                       (with-current-buffer (ponteggio-garzone-test--get one)
                                         (rename-buffer (concat "was " name))))
                                     there names)
                           (seq-mapn (lambda (one name)
                                       (with-current-buffer (ponteggio-garzone-test--get one)
                                         (rename-buffer name)))
                                     there (reverse names))
                           (seq-map #'ponteggio-garzone-test--see others))))
             (ponteggio-work-test--by-list id act)
             (and (equal (seq-map #'cdr named) (seq-map #'cdr before))
                  (equal (seq-map #'ponteggio-garzone-test--see others) named)
                  (seq-every-p (lambda (heard) (equal (car heard) id)) ponteggio-garzone-test--heard)
                  (seq-every-p (lambda (typed) (equal (ponteggio-garzone-id (car typed)) id))
                               ponteggio-work-test--typed)
                  (or goes
                      (equal (seq-map (lambda (window) (buffer-name (window-buffer window)))
                                      (window-list nil 'no-minibuffer (frame-first-window)))
                             '("*scratch*" "*Ponteggio*"))))))))))
   (sinopia-law
    'act-does-what-its-buffer-does
    "Done from the list or in the buffer of the garzone, it leaves the same, or is refused."
    (list (ponteggio-garzone-test--gen-steps) (sinopia-gen-nat) (ponteggio-work-test--gen-act))
    (lambda (steps n act)
      (let ((after (lambda (do)
                     (ponteggio-work-test--after
                      steps n
                      (lambda (ids id)
                        ;; In a terminal there is no answer to give: the law below says what is.
                        (if (and (memq act '(yes always no)) (not (ponteggio-work-test--in-text-p id)))
                            t
                          (let ((said (funcall do id act)))
                            (cl-sublis (seq-map-indexed #'cons ids)
                                       (list said
                                             (seq-map #'ponteggio-garzone-test--see ids)
                                             ponteggio-garzone-test--heard
                                             (seq-map #'cadr ponteggio-work-test--typed))
                                       :test #'equal))))))))
        (equal (funcall after #'ponteggio-work-test--by-list)
               (funcall after #'ponteggio-work-test--there)))))
   (sinopia-law
    'act-answers-what-was-read
    "The answer is to the question one read, whole, or to none if it is asked no more."
    ;; The second that is opened, in text, asks; and then something happens, or nothing.
    (list (ponteggio-garzone-test--gen-steps)
          (sinopia-gen-one-of
           (list (sinopia-gen-element
                  '(nil
                    ((tell 1 (nil . (answered 1 t))) (tell 1 (nil . (ask 2 "Edit" nil))))
                    ((tell 1 (nil . (ask 2 "Edit" nil))))
                    ((tell 1 (nil . (done t))) (again 1) (tell 1 (nil . (ask 1 "Bash" nil))))
                    ((close 1))))
                 (sinopia-gen-map (lambda (steps) (seq-drop steps 2)) (ponteggio-garzone-test--gen-steps))))
          (sinopia-gen-element '(("y" . t) ("!" . always) ("n" . nil))))
    (lambda (before after answer)
      (ponteggio-work-test--after
       (append before '((tell 1 (nil . (ready "s-1" nil))) (tell 1 (nil . (ask 1 "Bash" nil))))) 0
       (lambda (ids _)
         (let* ((id (nth 1 ids))
                (buffer (or (ponteggio-garzone-test--get id) (current-buffer)))
                (ask (assq 'ask (buffer-local-value 'ponteggio-buffer-pending buffer)))
                (token (buffer-local-value 'ponteggio-garzone-token buffer)))
           (ponteggio-snapshot-test--on id)
           (if (not ask)
               t
             (ponteggio-work-test--press "r")
             (let ((asking (current-buffer))
                   (read (string-search (nth 2 ask) (buffer-string))))
               (seq-reduce #'ponteggio-garzone-test--step after ids)
               (setq ponteggio-garzone-test--heard nil)
               (let* ((there (ponteggio-garzone-test--get id))
                      (asks (and there
                                 (equal (buffer-local-value 'ponteggio-garzone-token there) token)
                                 (member ask (buffer-local-value 'ponteggio-buffer-pending there))))
                      (said (ponteggio-work-test--try
                             (lambda ()
                               (with-current-buffer asking
                                 (call-interactively (key-binding (kbd (car answer)))))))))
                 (and read
                      (equal said (if asks 'done 'refused))
                      (equal ponteggio-garzone-test--heard
                             (and asks (list (list id 'answer ask (cdr answer))))))))))))))
   (sinopia-law
    'act-only-what-the-channel-can
    "What a garzone cannot take now is not done, and nothing of it is.
In a terminal the answer is given there: r goes to it.  And no line is typed to one
that waits, which would take it for the answer; nor to one in text in its turn."
    (list (ponteggio-garzone-test--gen-steps) (sinopia-gen-nat)
          (sinopia-gen-element '("r" "s")))
    (lambda (steps n key)
      (ponteggio-work-test--after
       steps n
       (lambda (_ids id)
         (let* ((buffer (ponteggio-garzone-test--get id))
                (text (ponteggio-work-test--in-text-p id))
                (state (car (buffer-local-value 'ponteggio-buffer-state buffer)))
                (turn (assq 'said (buffer-local-value 'ponteggio-buffer-pending buffer)))
                (before (ponteggio-garzone-test--see id)))
           (ponteggio-snapshot-test--on id)
           (let ((said (ponteggio-work-test--press key))
                 (took (or ponteggio-garzone-test--heard ponteggio-work-test--typed)))
             (if (equal key "r")
                 (and (equal said (if (eq state 'waiting) 'done 'refused))
                      (null took)
                      (equal (ponteggio-garzone-test--see id) before)
                      (equal (eq (window-buffer) buffer) (and (eq state 'waiting) (not text))))
               (let ((can (if text (not (or turn (eq state 'gone))) (not (memq state '(waiting gone))))))
                 (and (equal said (if can 'done 'refused))
                      (equal (and took t) can)
                      (or can (equal (ponteggio-garzone-test--see id) before))))))))))))
  "The laws of what one does from the list.")

(seq-do #'sinopia-law-ert ponteggio-work-test-laws)

(ert-deftest keys-say-look-answer-agree ()
  "The keys s, r and = are one thing each, wherever they are: to say, to answer, to look.
That they do it is of the laws of the acts, which press them here and there."
  (seq-do
   (pcase-lambda (`(,key . ,commands))
     (let ((bound (seq-map (lambda (map) (keymap-lookup map key))
                           (list ponteggio-command-map ponteggio-list-mode-map
                                 ponteggio-sessione-mode-map))))
       (should (equal (list key bound) (list key commands)))))
   '(("s" ponteggio-send ponteggio-list-say ponteggio-sessione-say)
     ("r" nil ponteggio-answer ponteggio-answer)
     ("=" nil nil ponteggio-sessione-review))))

(ert-deftest keys-are-of-emacs ()
  "Where Emacs has a key for what one does, it is that key: Emacs itself is the judge."
  (seq-do
   (pcase-lambda (`(,map ,key ,command ,theirs ,their-command))
     (should (equal (list key (keymap-lookup map key)) (list key command)))
     (should (equal (list key (keymap-lookup theirs key)) (list key their-command))))
   `((,ponteggio-command-map "b" ponteggio-show ,project-prefix-map project-switch-to-buffer)
     (,ponteggio-command-map "n" ponteggio-next ,goto-map next-error)
     (,ponteggio-question-mode-map "y" ponteggio-question-yes ,query-replace-map act)
     (,ponteggio-question-mode-map "n" ponteggio-question-no ,query-replace-map skip)
     (,ponteggio-question-mode-map "!" ponteggio-question-always ,query-replace-map automatic)
     (,ponteggio-sessione-mode-map "=" ponteggio-sessione-review ,dired-mode-map dired-diff)
     (,ponteggio-sessione-mode-map "+" ponteggio-sessione-goal ,dired-mode-map dired-create-directory)
     (,ponteggio-sessione-mode-map "n" ponteggio-sessione-next ,diff-mode-shared-map diff-hunk-next)
     (,ponteggio-sessione-mode-map "p" ponteggio-sessione-previous
                                   ,diff-mode-shared-map diff-hunk-prev)
     (,ponteggio-sessione-mode-map "C-c C-c" ponteggio-sessione-stop
                                   ,comint-mode-map comint-interrupt-subjob)
     (,ponteggio-list-mode-map "+" ponteggio-list-open ,dired-mode-map dired-create-directory)
     (,ponteggio-list-mode-map "<mouse-2>" ponteggio-list-go-mouse
                               ,dired-mode-map dired-mouse-find-file-other-window))))

(ert-deftest keys-follow-a-click ()
  "A click on the name of a garzone goes to it, and one on the title of a space to its directory.
Elsewhere on the row it is a click, and no more: one can put point there."
  (ponteggio-work-test--after
   '((open 0 testo "/w/api/")) 0
   (lambda (_ids id)
     (ponteggio-snapshot-test--on id)
     (let* ((window (get-buffer-window "*Ponteggio*"))
            (row (window-point window))
            (follows (lambda (where)
                       (eq (get-text-property where 'mouse-face (window-buffer window)) 'highlight)))
            (click (lambda (where)
                     (select-window window)
                     (let ((there (list window where '(0 . 0) 0 nil where)))
                       (funcall (key-binding [mouse-2]) (list 'mouse-2 there))))))
       (should (eq (keymap-lookup ponteggio-list-mode-map "<follow-link>") 'mouse-face))
       (with-current-buffer "*Ponteggio*"
         (let ((name (save-excursion (goto-char row) (re-search-forward "[^ ]") (match-beginning 0))))
           (should (funcall follows name))
           (should-not (funcall follows (save-excursion (goto-char row) (1- (pos-eol)))))
           (should (funcall follows (point-min)))
           (goto-char (point-max))
           (save-window-excursion
             (funcall click name)
             (should (eq (window-buffer) (ponteggio-garzone-test--get id))))
           (cl-letf (((symbol-function 'find-file) (lambda (file &rest _) (throw 'went file))))
             (should (equal (catch 'went (funcall click (point-min))) "/w/api/")))))))))

(ert-deftest keys-answer-only-a-question ()
  "No key gives leave, or denies it, but in the question, where one has it before one's eyes.
Each key of a garzone in text that asks, and each of the list on its row, is pressed."
  (seq-do
   (pcase-lambda (`(,map ,where))
     (let ((keys nil))
       (map-keymap (lambda (event _) (push (key-description (vector event)) keys))
                   (let ((own (copy-keymap map))) (set-keymap-parent own nil) own))
       (should (member "r" keys))
       (seq-do
        (lambda (key)
          (ponteggio-work-test--after
           '((open 0 testo "/w/api/") (tell 0 (nil . (ask 1 "Bash" nil)))) 0
           (lambda (_ids id)
             (ponteggio-snapshot-test--on id)
             (select-window (get-buffer-window "*Ponteggio*"))
             (when (eq where 'there) (switch-to-buffer (ponteggio-garzone-test--get id)))
             (when-let* ((command (key-binding (kbd key))) ((commandp command)))
               (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) "/w/api/"))
                         ((symbol-function 'completing-read) (lambda (&rest _) (user-error "No"))))
                 (condition-case nil
                     (ponteggio-work-test--try (lambda () (call-interactively command)))
                   (error nil))))
             (should-not (seq-some (lambda (heard) (eq (nth 1 heard) 'answer))
                                   ponteggio-garzone-test--heard)))))
        keys)))
   (list (list ponteggio-list-mode-map 'list) (list ponteggio-sessione-mode-map 'there))))

(ert-deftest ponteggio-acts-laws-see-what-counts ()
  "The cases have garzoni of each channel that wait, are in a turn, idle and gone."
  (let* ((gens (sinopia-law-gens (car ponteggio-work-test-laws)))
         (seen (seq-map
                (lambda (k)
                  (pcase-let ((`(,steps ,n ,act)
                               (sinopia-gen-run (sinopia-gen-tuple gens) (* k 7919) (/ k 6))))
                    (ponteggio-work-test--after
                     steps n
                     (lambda (_ids id)
                       (let ((buffer (ponteggio-garzone-test--get id)))
                         (list (if (ponteggio-work-test--in-text-p id) 'text 'terminal)
                               (car (buffer-local-value 'ponteggio-buffer-state buffer))
                               act))))))
                (number-sequence 1 120))))
    (seq-do (lambda (channel)
              (seq-do (lambda (state)
                        (should (>= (seq-count (lambda (one) (equal (list (car-safe one) (car-safe (cdr-safe one)))
                                                                    (list channel state)))
                                               seen)
                                    3)))
                      '(idle working waiting gone)))
            '(text terminal))))

(defun ponteggio-work-test--asked (command prefix)
  "What COMMAND asks one, with PREFIX or not, and what it opens: (PROMPTS WHAT).
One accepts what is proposed; and a menu of keys, which proposes nothing, is an error."
  (let* ((asked nil)
         (say (lambda (prompt given) (push prompt asked) given)))
    (cl-letf (((symbol-function 'read-directory-name)
               (lambda (prompt &optional directory &rest _) (funcall say prompt directory)))
              ((symbol-function 'completing-read)
               (lambda (prompt _names _p _r _i _h &optional default &rest _) (funcall say prompt default)))
              ((symbol-function 'read-string)
               (lambda (prompt _i _h &optional default &rest _) (funcall say prompt default)))
              ((symbol-function 'read-multiple-choice) (lambda (&rest _) (ert-fail "A menu")))
              ((symbol-function 'ponteggio-worktree-with)
               (lambda (_space name open) (funcall open (format "/w/api.ponteggio/%s/" name)))))
      (let ((current-prefix-arg (and prefix '(4))))
        (call-interactively command))
      (list (reverse asked) (cddr (buffer-local-value 'ponteggio-buffer-what (window-buffer)))))))

(ert-deftest ponteggio-openings-ask-the-same ()
  "The four commands that open a garzone ask where, and those of a worktree the name too.
A prefix argument asks which agent, in each.  On the list the space at point is proposed,
and + takes it, without asking."
  (ponteggio-snapshot-test--with-list
   (lambda ()
     (seq-reduce #'ponteggio-garzone-test--step
                 '((open 0 testo "/w/api/") (open 0 testo "/w/web/")) nil)
     (cl-letf (((symbol-function 'ponteggio-worktree--top) (lambda (_) '(ok "/w/api/")))
               ((symbol-function 'ponteggio-worktree--taken) #'ignore)
               ((symbol-function 'ponteggio-worktree--ask) #'ignore))
       (let ((ponteggio-garzone-agent 'quiet)
             (where "Garzone in: ") (agent "Agent (default quiet): ")
             (name "Name of the work (default quiet-1): ")
             (there "/w/api.ponteggio/quiet-1/"))
         (seq-do
          (pcase-lambda (`(,key ,prompts ,what))
            (seq-do
             (lambda (prefix)
               (ponteggio-snapshot-test--on "/w/api/")
               (select-window (get-buffer-window "*Ponteggio*"))
               (let ((command (or (keymap-lookup ponteggio-command-map key)
                                  (key-binding (kbd key)))))
                 (should (equal (ponteggio-work-test--asked command prefix)
                                (list (if prefix
                                          (append (seq-intersection prompts (list where)) (list agent)
                                                  (seq-intersection prompts (list name)))
                                        prompts)
                                      what))))
               (set-window-buffer nil "*Ponteggio*"))
             '(nil t)))
          `(("+" () (quiet "/w/api/" (terminal) nil))
            ("S" (,where) (quiet "/w/api/" (text "s-1") nil))
            ("w g" (,where ,name) (quiet "/w/api/" (terminal) ,there))
            ("w S" (,where ,name) (quiet "/w/api/" (text "s-1") ,there)))))
       ;; Under the prefix they are the same commands as in the list.
       (seq-do (lambda (key)
                 (should (eq (keymap-lookup ponteggio-command-map key)
                             (keymap-lookup ponteggio-list-mode-map key))))
               '("w g" "w S"))))))

(ert-deftest opening-is-in-the-project-you-chose ()
  "After C-x p p, who opens a garzone or a terminal proposes the project one chose there.
Wherever one was: on the list, on a garzone or on a title, in the worktree of a
garzone, in a file."
  (let* ((top (file-name-as-directory (make-temp-file "chosen" t)))
         (chosen (file-name-as-directory (expand-file-name "dagger" top)))
         (work (get-buffer-create " in the worktree"))
         (project-list-file (expand-file-name "projects" top))
         (project--list 'unset)
         ;; Where COMMAND would open, or asks if it should.  Emacs can write it with a ~.
         (proposed (lambda (command)
                     (catch 'proposed
                       (cl-letf (((symbol-function 'read-directory-name)
                                  (lambda (_ &optional directory &rest _)
                                    (throw 'proposed (expand-file-name (or directory default-directory)))))
                                 ((symbol-function 'ponteggio-garzone)
                                  (if (eq command 'ponteggio-terminal)
                                      (lambda (directory _) (throw 'proposed (expand-file-name directory)))
                                    (symbol-function 'ponteggio-garzone)))
                                 (project-switch-commands command))
                         (project-switch-project chosen))))))
    (unwind-protect
        (ponteggio-snapshot-test--with-list
         (lambda ()
           (make-directory (expand-file-name ".git" chosen) t)
           (with-current-buffer work
             (setq-local default-directory "/w/api.ponteggio/one/lib/")
             (setq-local ponteggio-buffer-what
                         (ponteggio-garzone-new 'quiet "/w/api/" '(terminal) "/w/api.ponteggio/one/")))
           (let* ((id (car (ponteggio-garzone-test--step nil '(open 0 testo "/w/api/"))))
                  (row (lambda (at)
                         (ponteggio-snapshot-test--on at)
                         (select-window (get-buffer-window "*Ponteggio*")))))
             (seq-do
              (pcase-lambda (`(,name ,go))
                (seq-do (lambda (command)
                          (save-window-excursion
                            (funcall go)
                            (should (equal (list name command (funcall proposed command))
                                           (list name command chosen)))))
                        '(ponteggio-garzone ponteggio-sessione ponteggio-worktree-garzone
                                            ponteggio-worktree-sessione ponteggio-terminal)))
              `((row ,(lambda () (funcall row id)))
                (title ,(lambda () (funcall row "/w/api/")))
                (worktree ,(lambda () (switch-to-buffer work)))
                (file ,(lambda () (switch-to-buffer "*scratch*"))))))))
      (kill-buffer work)
      (delete-directory top t))))

(ert-deftest ponteggio-acts-open-one-that-has-no-terminal ()
  "+ opens in text who can be spoken to in no other way."
  (ponteggio-snapshot-test--with-list
   (lambda ()
     (ponteggio-garzone-test--step nil '(open 0 testo "/w/api/"))
     (let ((ponteggio-garzone-agent 'quiet)
           (ponteggio-agents (list (cons 'quiet (ponteggio-agent nil nil nil '(quiet))))))
       (ponteggio-snapshot-test--on "/w/api/")
       (should (equal (ponteggio-work-test--press "+") 'done))
       (should (equal (nth 4 (buffer-local-value 'ponteggio-buffer-what (window-buffer))) '(text "s-1")))))))

(ert-deftest ponteggio-acts-show-the-whole-question ()
  "r shows all that the tool is given, and not only what counts most."
  (ponteggio-snapshot-test--with-list
   (lambda ()
     (let* ((id (car (ponteggio-garzone-test--step nil '(open 0 testo "/w/api/"))))
            (buffer (ponteggio-garzone-test--get id)))
       (ponteggio-sessione-event
        buffer (ponteggio-told-ask
                7 "Write" '((toolCall (rawInput (file_path . "/w/api/a.el") (content . "one\ntwo")
                                                (mode . 420))))))
       (ponteggio-snapshot-test--on id)
       (ponteggio-work-test--press "r")
       (should (equal (buffer-string)
                      "Write: a.el\n\ncontent:\none\ntwo\n\nmode: 420\n"))
       (should (string-search "y" header-line-format))
       ;; It gives no leave for always, and none is offered.
       (should-not (string-search "always" header-line-format))
       ;; Left, it is asked still.
       (let ((asking (current-buffer)))
         (ponteggio-work-test--try (lambda () (call-interactively (key-binding (kbd "q")))))
         (should-not (buffer-live-p asking)))
       (should (assq 'ask (buffer-local-value 'ponteggio-buffer-pending buffer))))))
  ;; What is to change is read as a patch, and not twice; and what is not said is said not to be.
  (let ((diff '((type . "diff") (path . "/w/api/a.el") (oldText . "one\n") (newText . "two\n"))))
    (should (equal (substring-no-properties
                    (ponteggio-question
                     `(ask 7 "Edit" ((toolCall (rawInput (file_path . "/w/api/a.el") (old_string . "one\n")
                                                         (new_string . "two\n") (replace_all . t))
                                               (content . [,diff]))))
                     "/w/api/"))
                   (concat "Edit: a.el\n\n" (ponteggio-acp-patch diff) "\nreplace_all: true\n"))))
  (should (string-prefix-p "Write\n\nIt says no more" (ponteggio-question '(ask 7 "Write" nil) "/w/"))))

(provide 'ponteggio-work-test)
;;; ponteggio-work-test.el ends here
