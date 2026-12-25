;;; ponteggio-test.el --- The laws of Ponteggio, as tests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; The laws of the events and of the state are checked on values, without a frame and without
;; an agent.  The tests of the commands want a frame that can be split: `ponteggio-test--frame'
;; gives the one of the batch a size, and on a frame that is too small those tests are skipped,
;; not passed.
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l ../sinopia/tools/good-parts.el \
;;     -l test/ponteggio-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'server)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'ponteggio)

(defconst ponteggio-test--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The repository: this file is in its test/.")

;;;; The commands

(defconst ponteggio-test--frame-size '(160 48)
  "The size the tests ask of the frame of a batch: columns and lines.")

(defun ponteggio-test--answer (yes)
  "Answer YES to the first thing the garzone of this buffer asks, or fail if none."
  (ponteggio-sessione-answer (current-buffer) (assq 'ask ponteggio-buffer-pending) yes))

(defun ponteggio-test--frame ()
  "Say whether the frame can be split, after giving the one of a batch a size.
In a batch the frame is of a few cells, and takes the size it is asked.  A
frame someone is looking at is left as it is; if it is too small, the tests of
the effect are skipped."
  (when noninteractive
    (apply #'set-frame-size (selected-frame) ponteggio-test--frame-size))
  (and (>= (window-total-width (frame-root-window)) 80)
       (>= (window-total-height (frame-root-window)) 24)))

(defun ponteggio-test--on-frame (names thunk)
  "Call THUNK on a frame of one window, with a buffer for each of NAMES.
The windows are put back as they were, and the buffers are killed."
  (let ((before (current-window-configuration))
        (buffers (seq-map #'get-buffer-create names)))
    (unwind-protect
        (progn (delete-other-windows)
               (funcall thunk))
      (set-window-configuration before)
      (seq-do #'kill-buffer buffers))))

(defun ponteggio-test--windows ()
  "The names of the buffers the windows show, from the top left."
  (seq-map (lambda (window) (buffer-name (window-buffer window)))
           (window-list nil 'no-minibuffer (frame-first-window))))

(defun ponteggio-test--agent (name &optional state)
  "Make the buffer NAME an agent of the space one is in, with STATE."
  (with-current-buffer name
    (ponteggio-pontata-mark (ponteggio-garzone-new 'shell default-directory '(terminal)))
    (setq-local ponteggio-buffer-state state)))

(defun ponteggio-test--names ()
  "The names of who works, in the order of Ponteggio."
  (seq-map #'cadr (ponteggio-snapshot-all (ponteggio-snapshot-read))))

(defun ponteggio-test--on ()
  "The name of the garzone, or the terminal, one is on; nil on another buffer."
  (let ((snapshot (ponteggio-snapshot-read)))
    (seq-some (pcase-lambda (`((garzone ,id . ,_) ,name ,_))
                (and (equal id (ponteggio-snapshot-selected snapshot)) name))
              (ponteggio-snapshot-all snapshot))))

(defun ponteggio-test--waiting ()
  "The names of the garzoni that wait, from the one after the one one is on."
  (seq-filter (lambda (name) (eq (car (buffer-local-value 'ponteggio-buffer-state (get-buffer name))) 'waiting))
              (seq-map (lambda (id) (buffer-name (ponteggio-garzone-of-id id)))
                       (ponteggio-snapshot-calling (ponteggio-snapshot-read)))))

(defun ponteggio-test--line ()
  "The line, now."
  (ponteggio-snapshot-line (ponteggio-snapshot-read)))

(defconst ponteggio-test--busy
  (ponteggio-snapshot
   :all '(((garzone "4" claude "/work/web/src/" (terminal) nil) "e" (waiting nil))
          ((garzone "1" claude "/work/api/" (terminal) nil) "b" (working)
           ((said "fix it\n\nand test it") (helper 1 "read the docs") (helper 2 "run the tests"))
           ((said . "fix it\n\nand test it") (did "Edit" . "/work/api/src/a.el")))
          ((garzone "5" shell "/work/api/" (terminal) nil) "shell" nil)
          ((garzone "3" qwen "/work/web/" (text "s-1") nil) "qwen: web" (gone) nil
           ((reply . "Fixed.\n") (goals ("a" . t) ("b")) (mode . "auto")))
          ((garzone "2" claude "/work/api/" (text "s-2") nil) "claude: api<2>" (waiting "Bash")
           ((ask 1 "Bash" ((toolCall (rawInput (command . "make test\nmake lint")))))))))
  "Four garzoni in three spaces and a terminal: one works, two wait, one is gone.")

(ert-deftest ponteggio-line-says-how-many-wait ()
  "The line is in the face of who waits, and each state has its mark."
  (let ((line (ponteggio-snapshot-line ponteggio-test--busy)))
    (should (equal line "! 2"))
    (should (equal (get-text-property 0 'face line) 'ponteggio-waiting)))
  (should (equal (seq-map #'ponteggio-state-mark '((idle) (working) (waiting nil) (gone) nil))
                 '("" "*" "!" "~" "")))
  (should (equal (get-text-property 0 'face (ponteggio-state-mark '(waiting "Bash")))
                 'ponteggio-waiting)))

(ert-deftest ponteggio-list-is-read ()
  "A list, as one reads it: the laws say what holds of all of them."
  (should (equal (seq-map (pcase-lambda (`(,_ ,title ,rows))
                            (cons (substring-no-properties title)
                                  (seq-map (pcase-lambda (`(,id ,row ,_)) (cons id (append row nil))) rows)))
                          (ponteggio-snapshot-sections ponteggio-test--busy))
                 '(("api  /work/api/  ! 1"
                    ("1" "b" "claude" "terminale" "" "* lavora" "2 aiutanti · Edit: src/a.el")
                    ("2" "claude<2>" "claude" "testo" "" "! aspetta" "Bash: make test"))
                   ("src  /work/web/src/  ! 1" ("4" "e" "claude" "terminale" "" "! aspetta" ""))
                   ("web  /work/web/" ("3" "qwen" "qwen" "testo" "" "~ uscito" "obiettivi 1/2 · Fixed.")))))
  (should (equal (seq-mapcat (pcase-lambda (`(,_ ,_ ,rows)) (seq-map (lambda (row) (nth 2 row)) rows))
                             (ponteggio-snapshot-sections ponteggio-test--busy))
                 '((("detto" "fix it" "and test it") ("fa" "Edit: src/a.el")
                    ("aiutanti" "read the docs" "run the tests"))
                   (("chiede" "Bash: make test" "make lint"))
                   nil
                   (("risposta" "Fixed.") ("obiettivi" "[x] a" "[ ] b") ("modalità" "auto"))))))

(ert-deftest ponteggio-list-is-opened-and-closed ()
  "Opened again what one closed is closed, and once it is gone nothing listens for it."
  (skip-unless (ponteggio-test--frame))
  (let ((hooks (lambda () (list (default-value 'buffer-list-update-hook) ponteggio-state-functions)))
        (names '("l-a" "l-b" "l-c")))
    (let ((before (funcall hooks)))
      (ponteggio-test--on-frame
       names
       (lambda ()
         (seq-do (lambda (name) (ponteggio-test--agent name (mestiere-state-idle))) names)
         (ponteggio-list)
         (should (equal (seq-map #'key-binding (list (kbd "RET") (kbd "TAB") "n" "p" "g" "q" "S"))
                        '(ponteggio-list-go ponteggio-list-toggle next-line previous-line
                                            revert-buffer quit-window undefined)))
         ;; Closed, one is on the title, and the rows are not seen; opened again it is so.
         ;; Of who has told nothing there is no more to open, and it is said.
         (goto-char (point-min))
         (search-forward "l-a")
         (should-error (ponteggio-list-toggle) :type 'user-error)
         (goto-char (point-min))
         (let ((seen (lambda () (seq-count (lambda (name) (string-search name (buffer-string))) names))))
           (should (equal (funcall seen) 3))
           (ponteggio-list-toggle)
           (should (equal (get-text-property (point) 'ponteggio-space)
                          (expand-file-name default-directory)))
           (should (equal (funcall seen) 0))
           (quit-window)
           (ponteggio-list)
           (should (equal (funcall seen) 0))
           (ponteggio-list-toggle)
           (should (equal (funcall seen) 3)))
         ;; RET on the title goes to the directory.
         (goto-char (point-min))
         (save-window-excursion
           (ponteggio-list-go)
           (should (equal (list major-mode (expand-file-name default-directory))
                          (list 'dired-mode (expand-file-name default-directory))))
           (kill-buffer))
         (goto-char (point-min))
         (search-forward "l-b")
         ;; The garzone one is on is closed: one stays on the line, on the one after it.
         (let ((after (save-excursion (forward-line) (tabulated-list-get-id))))
           (kill-buffer "l-b")
           (should (equal (tabulated-list-get-id) after)))
         ;; None is left: there is nothing to go to, and it is said.
         (seq-do #'kill-buffer '("l-a" "l-c"))
         (should (equal (buffer-string) ""))
         (should-error (ponteggio-list-go) :type 'user-error)
         (seq-do #'get-buffer-create names)
         (kill-buffer "*Ponteggio*")))
      (should (equal (funcall hooks) before)))))

(ert-deftest ponteggio-is-emacs-for-a-file ()
  "With Ponteggio on, opening a file is as in Emacs without it.
The same windows, the same modes, the same hooks, the same keys; and the line
says nothing while no agent is there.  Ponteggio begins where an agent does."
  (let* ((file (make-temp-file "plain" nil ".txt" "a file\n"))
         (look (lambda ()
                 (let ((buffer (find-file-noselect file)))
                   (unwind-protect
                       (with-current-buffer buffer
                         (list (length (window-list))
                               major-mode
                               local-minor-modes
                               (default-value 'find-file-hook)
                               (default-value 'after-change-functions)
                               after-change-functions
                               (default-value 'window-configuration-change-hook)
                               (default-value 'kill-buffer-hook)
                               (seq-map #'key-binding
                                        (list (kbd "C-x C-f") (kbd "C-x b") (kbd "C-c p")
                                              (kbd "C-x 1") (kbd "RET")))))
                     (kill-buffer buffer)))))
         (mode ponteggio-mode)
         (line (progn (ponteggio-mode -1) global-mode-string))
         (agents (seq-filter (lambda (buffer) (buffer-local-value 'ponteggio-buffer-what buffer))
                             (buffer-list))))
    (skip-unless (null agents))
    (unwind-protect
        (let ((without (progn (ponteggio-mode -1) (funcall look)))
              (with (progn (ponteggio-mode 1) (funcall look))))
          (should (equal with without))
          (should (equal (ponteggio-test--line) ""))
          ;; Turned off, nothing of it is left in the mode line.
          (ponteggio-mode -1)
          (should (equal global-mode-string line)))
      (ponteggio-mode (if mode 1 -1))
      (delete-file file))))

(ert-deftest ponteggio-windows-are-yours ()
  "Nothing of Ponteggio is in a window: split, close, C-x 1, and nothing is lost.
Ponteggio says which buffer, never where: what one opens is shown as `find-file'
shows a file, in the window one is in, and the other windows stay."
  (skip-unless (ponteggio-test--frame))
  (ponteggio-test--on-frame
   '("file" "other" "agent")
   (lambda ()
     (switch-to-buffer "file")
     (set-window-buffer (split-window-right) "other")
     (ponteggio-test--agent "agent" (mestiere-state-idle))
     (ponteggio-go (get-buffer "agent"))
     (should (equal (ponteggio-test--windows) '("agent" "other")))
     (should (equal (ponteggio-test--on) "agent"))
     ;; The buffer of before is one C-x b away, as after any C-x b.
     (should (equal (buffer-name (other-buffer (current-buffer) t)) "file"))
     (switch-to-buffer "file")
     ;; C-x 1: the agent is hidden, not gone, and comes back as a buffer does.
     (switch-to-buffer "file")
     (delete-other-windows)
     (should (equal (ponteggio-test--names) '("agent")))
     (should (equal (get-buffer-window "agent" t) nil))
     (ponteggio-show "agent")
     (should (equal (ponteggio-test--windows) '("agent")))
     ;; A name that nobody has is refused, and no buffer is made for it.
     (should-error (ponteggio-show "nobody") :type 'user-error)
     (should (equal (get-buffer "nobody") nil))
     ;; A window split by hand is Emacs's, and the commands leave it.
     (set-window-buffer (split-window-right) "file")
     (ponteggio-show "agent")
     (should (equal (ponteggio-test--windows) '("agent" "file"))))))

(ert-deftest ponteggio-buffers-are-of-a-category ()
  "What Ponteggio shows is of the category `ponteggio': a rule of the user says where."
  (skip-unless (ponteggio-test--frame))
  (let ((display-buffer-alist
         (list (list (lambda (_name action) (eq (alist-get 'category (cdr action)) 'ponteggio))
                     #'display-buffer-in-direction '(direction . below)))))
    (ponteggio-test--on-frame
     '("file" "agent")
     (lambda ()
       (switch-to-buffer "file")
       (ponteggio-test--agent "agent" (mestiere-state-idle))
       (ponteggio-go (get-buffer "agent"))
       ;; The rule comes first: the agent is below, and the file stays.
       (should (equal (ponteggio-test--windows) '("file" "agent")))
       (should (equal (ponteggio-test--on) "agent")))))
  ;; As Emacs 30 says it, with the category itself as the condition.
  (when (version<= "30" emacs-version)
    (let ((display-buffer-alist '(((category . ponteggio) (display-buffer-in-direction)
                                   (direction . below)))))
      (ponteggio-test--on-frame
       '("file" "agent")
       (lambda ()
         (switch-to-buffer "file")
         (ponteggio-go (get-buffer "agent"))
         (should (equal (ponteggio-test--windows) '("file" "agent"))))))))

(ert-deftest ponteggio-buffer-tells-its-state ()
  "The state changes in one place, and the buffer tells it to who listens.
Once for each change, with the state before and after, in the buffer of the agent."
  (with-temp-buffer
    (rename-buffer "p-agent" t)
    (let* ((heard nil)
           (listen (lambda (buffer before after)
                     (setq heard (append heard (list (list (buffer-name buffer) (buffer-name)
                                                           before after)))))))
      (let ((ponteggio-state-functions (list listen)))
        (ponteggio-pontata-mark (ponteggio-garzone-new 'shell default-directory '(terminal)))
        (should (equal ponteggio-agent-mode t))
        (ponteggio-state-set (current-buffer) (mestiere-state-idle))
        (ponteggio-state-set (current-buffer) (mestiere-state-working))
        (ponteggio-state-set (current-buffer) (mestiere-state-working))
        (ponteggio-state-set (current-buffer) (mestiere-state-waiting "Bash"))
        (should (equal heard (list (list (buffer-name) (buffer-name) nil '(idle))
                                   (list (buffer-name) (buffer-name) '(idle) '(working))
                                   (list (buffer-name) (buffer-name) '(working) '(waiting "Bash")))))
        ;; Its own mode line says the mark of its state.
        (should (equal (cadr (assq 'ponteggio-agent-mode minor-mode-alist))
                       '(:eval (ponteggio-agent-lighter))))
        (should (equal (ponteggio-agent-lighter) (concat " Agent" (ponteggio-state-mark '(waiting nil)))))))))

(ert-deftest ponteggio-says-who-begins-to-wait ()
  "The message is one who listens: it speaks when one begins to wait, and only then."
  (let ((said nil))
    (cl-letf (((symbol-function 'message)
               (lambda (format &rest args) (setq said (apply #'format format args)))))
      (with-temp-buffer
        (rename-buffer "p-says" t)
        (ponteggio-state-say (current-buffer) '(working) '(waiting "Bash"))
        (should (equal said (format "%s waits for you: Bash" (buffer-name))))
        (setq said nil)
        ;; Already waiting, or not waiting: nothing.
        (ponteggio-state-say (current-buffer) '(waiting "Bash") '(waiting "Edit"))
        (ponteggio-state-say (current-buffer) '(idle) '(working))
        (should (equal said nil))
        ;; What the agent asks, in words, if it says it; or nothing after the name.
        (setq-local ponteggio-buffer-pending
                    '((said "x") (ask 1 "Bash" ((toolCall (rawInput (command . "rm -rf build/\nls")))))))
        (ponteggio-state-say (current-buffer) nil '(waiting "Bash"))
        (should (equal said (format "%s waits for you: Bash: rm -rf build/" (buffer-name))))
        (setq-local ponteggio-buffer-pending nil)
        (ponteggio-state-say (current-buffer) nil '(waiting nil))
        (should (equal said (format "%s waits for you" (buffer-name))))))))

(ert-deftest ponteggio-mode-is-a-line-in-the-mode-line-and-then-is-not ()
  (let ((before global-mode-string))
    (unwind-protect
        (progn
          (ponteggio-mode 1)
          (ponteggio-mode 1)
          (should (equal (seq-count (lambda (part) (equal part ponteggio--line)) global-mode-string)
                         1))
          (ponteggio-mode -1)
          (should-not (member ponteggio--line global-mode-string)))
      (ponteggio-mode -1)
      (setq global-mode-string before))))

(ert-deftest ponteggio-line-leaves-room-for-what-is-after-it ()
  "Beside the clock it is « ! 1 08:47 », and not « ! 108:47 »; when it is empty it takes no room."
  (let ((say (lambda () (eval (cadr ponteggio--line) t))))
    (should (equal (funcall say) ""))
    (with-temp-buffer
      (ponteggio-pontata-mark (ponteggio-garzone-new 'claude "/w/" '(terminal)))
      (ponteggio-state-set (current-buffer) '(waiting "Bash"))
      (should (equal (funcall say) "! 1 ")))))

;;;; The garzone: events, and the state after them

(seq-do #'sinopia-law-ert (sinopia-codec-laws ponteggio-event-codec))

(ert-deftest ponteggio-event-reads-what-claude-code-says ()
  "The JSON is the one of its documentation: of all it says, the event is read."
  (let ((read (lambda (json) (sinopia-codec-read ponteggio-event-codec json))))
    (should (equal (funcall read "{\"session_id\": \"abc123\", \"cwd\": \"/Users/me\",
  \"permission_mode\": \"default\", \"hook_event_name\": \"PermissionRequest\",
  \"tool_name\": \"Bash\", \"tool_input\": {\"command\": \"rm -rf node_modules\"}}")
                   '(ok (permission "Bash" ((command . "rm -rf node_modules"))))))
    (should (equal (funcall read "{\"hook_event_name\": \"UserPromptSubmit\", \"prompt\": \"fix it\"}")
                   '(ok (prompt "fix it"))))
    (should (equal (funcall read "{\"hook_event_name\": \"PostToolUse\", \"tool_name\": \"Edit\",
  \"tool_input\": {\"file_path\": \"/w/a\"}, \"tool_response\": {\"success\": true}}")
                   '(ok (tool "Edit" ((file_path . "/w/a"))))))
    (should (equal (funcall read "{\"hook_event_name\": \"Notification\",
  \"message\": \"Claude needs your permission\", \"notification_type\": \"permission_prompt\"}")
                   '(ok (notice "permission_prompt"))))
    (should (equal (funcall read "{\"hook_event_name\": \"Stop\", \"stop_hook_active\": true}")
                   '(ok (stop ""))))
    (should (equal (funcall read "{\"hook_event_name\": \"Stop\", \"last_assistant_message\": \"Done.\"}")
                   '(ok (stop "Done."))))
    ;; What says more can lack: the event is the same.
    (should (equal (funcall read "{\"hook_event_name\": \"PostToolBatch\", \"tool_calls\": []}")
                   '(ok (tool "" nil))))
    (should (equal (funcall read "{\"hook_event_name\": \"Interrupt\"}") '(ok (stop ""))))
    ;; An event that is not listened to, one that lacks what says it, and what is not JSON.
    (should (equal (car (funcall read "{\"hook_event_name\": \"PreToolUse\"}")) 'err))
    (should (equal (car (funcall read "{\"hook_event_name\": \"PermissionRequest\"}")) 'err))
    (should (equal (car (funcall read "{\"tool_name\": \"Bash\"}")) 'err))
    (should (equal (car (funcall read "Stop")) 'err))))

(defun ponteggio-test--gen-event ()
  "A generator of events: the one of their codec."
  (sinopia-codec-gen ponteggio-event-codec))

(defun ponteggio-test--hook-says (state hook)
  "The state after HOOK of a garzone in STATE, as the table of design.org says it.
It is written here again, and not taken from the code, to be compared with it."
  (pcase-exhaustive hook
    ('(start) '(idle))
    ('(compact) state)
    (`(prompt ,_) '(working))
    ((guard (equal state '(gone))) state)
    (`(tool . ,_) '(working))
    (`(permission ,tool ,_) (list 'waiting tool))
    (`(notice ,kind)
     (if (and (member kind '("permission_prompt" "elicitation_dialog" "elicitation_url_dialog"
                             "agent_needs_input"))
              (not (eq (car state) 'waiting)))
         '(waiting nil)
       state))
    (`(stop ,_) '(idle))
    ('(end) '(gone))))

(defun ponteggio-test--after-hooks (hooks)
  "The state of a garzone after HOOKS, read into events."
  (car (ponteggio-test--after (seq-mapcat #'mestiere-hook-told hooks))))

(sinopia-law-ert
 (sinopia-law 'hook-tells-the-state
              "After any hooks, the state is the one the table of the design says."
              (list (sinopia-gen-list (ponteggio-test--gen-event)))
              (lambda (hooks)
                (equal (ponteggio-test--after-hooks hooks)
                       (seq-reduce #'ponteggio-test--hook-says hooks '(idle))))))

(ert-deftest ponteggio-hooks-follow-a-turn ()
  "A turn of Claude Code, a hook after the other, and the state after each."
  (let ((hooks '((start) (prompt "x") (permission "Bash" nil) (notice "permission_prompt") (tool "Bash" nil)
                 (notice "idle_prompt") (permission "Bash" nil) (permission "Edit" nil) (stop "ok") (end)
                 ;; What comes late, when it is gone; and then /clear, which begins again.
                 (stop "ok") (notice "permission_prompt") (start))))
    (should (equal (seq-map (lambda (n) (ponteggio-test--after-hooks (seq-take hooks n)))
                            (number-sequence 1 (length hooks)))
                   '((idle) (working) (waiting "Bash") (waiting "Bash") (working)
                     (working) (waiting "Bash") (waiting "Edit") (idle) (gone)
                     (gone) (gone) (idle))))))

(ert-deftest ponteggio-settings-give-every-event-the-one-command ()
  "The JSON of the settings, read again: a hook for each event, all the same."
  (let* ((events (seq-map #'car mestiere-hook-names))
         (hooks (alist-get 'hooks (json-parse-string (ponteggio-garzone-settings events)
                                                     :object-type 'alist :array-type 'list))))
    (should (equal (seq-map (lambda (entry) (symbol-name (car entry))) hooks)
                   (seq-map #'car mestiere-hook-names)))
    (should (seq-every-p (pcase-lambda (`(,_ . ,groups))
                           (equal groups `(((hooks ((type . "command")
                                                    (command . ,ponteggio-garzone-hook-command)
                                                    (timeout . 5)))))))
                         hooks))
    ;; Claude Code is given them as an argument, and nothing in its environment.
    (should (equal (ponteggio-agent-claude-launch '("claude" "-n" "api"))
                   (list (list "claude" "-n" "api" "--settings"
                               (ponteggio-garzone-settings events)))))
    ;; Qwen Code in a file its environment names, and its arguments are its own.
    (let ((user-emacs-directory (file-name-as-directory (make-temp-file "emacs" t))))
      (unwind-protect
          (pcase-let ((`(,arguments ,variable) (ponteggio-agent-qwen-launch '("qwen" "-m" "x"))))
            (should (equal arguments '("qwen" "-m" "x")))
            (should (equal (string-prefix-p "QWEN_CODE_SYSTEM_DEFAULTS_PATH=" variable) t))
            (should (equal (with-temp-buffer
                             (insert-file-contents (cadr (split-string variable "=")))
                             (buffer-string))
                           (ponteggio-garzone-settings (remove "Interrupt" events)))))
        (delete-directory user-emacs-directory t)))))

(ert-deftest ponteggio-agents-are-the-handles ()
  "Every agent has a command, a way to be started and a codec; the default is one of them."
  (should (equal (seq-map #'car ponteggio-agents) '(claude qwen shell)))
  (should (equal (seq-every-p (pcase-lambda (`(,_ agent ,command ,launch ,codec ,session))
                                (and (seq-every-p #'stringp command) (functionp launch)
                                     (member codec (list nil ponteggio-event-codec))
                                     (pcase session
                                       ('nil t)
                                       (`(session ,command ,tells)
                                        (and command (seq-every-p #'stringp command)
                                             (seq-every-p
                                              (lambda (tag)
                                                (fboundp (intern (format "mestiere-told-%s" tag))))
                                              tells))))))
                              ponteggio-agents)
                 t))
  (should (equal (car (ponteggio-garzone--agent (ponteggio-garzone-new ponteggio-garzone-agent "/w/" '(terminal))))
                 'agent))
  (should (equal (ponteggio-garzone--agent (ponteggio-garzone-new 'nobody "/w/" '(terminal))) nil))
  (should (equal (ponteggio-garzone--agent nil) nil))
  ;; The agent that is not there: a shell, started as it is, that tells nothing.
  (should (equal (alist-get 'shell ponteggio-agents)
                 (list 'agent (list shell-file-name) #'ponteggio-agent-plain-launch nil nil)))
  (should (equal (ponteggio-agent-plain-launch '("sh" "-l")) '(("sh" "-l")))))

(ert-deftest ponteggio-garzone-says-where-emacs-is-when-it-is-a-server ()
  (let ((process-environment nil)
        (ponteggio-garzone-environment '("ANTHROPIC_API_KEY"))
        (found (lambda () (seq-filter (lambda (entry) (string-prefix-p "EMACS_" entry))
                                      (ponteggio-garzone--environment "token-1" default-directory)))))
    (let ((server-process nil))
      (should (equal (funcall found) nil))
      (should (equal (seq-take (ponteggio-garzone--environment "token-1" default-directory) 2)
                     '("ANTHROPIC_API_KEY" "PONTEGGIO_TOKEN=token-1"))))
    (let ((server-process t) (server-use-tcp nil) (server-name "main") (server-socket-dir "/run/e"))
      (should (equal (funcall found) '("EMACS_SOCKET_NAME=/run/e/main"))))))

(ert-deftest ponteggio-terminal-is-the-garzone-of-nobody ()
  "A terminal is opened without a server, beside; one goes back to it, or opens another."
  (skip-unless (ponteggio-test--frame))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (server-process nil)
         (ponteggio-agents
          (list (cons 'shell (ponteggio-agent '("sh") #'ponteggio-agent-plain-launch nil))))
         (name (format "shell: %s" (file-name-nondirectory (directory-file-name directory))))
         (ours (lambda () (seq-filter (lambda (buffer) (string-prefix-p name (buffer-name buffer)))
                                      (buffer-list)))))
    (unwind-protect
        (ponteggio-test--on-frame
         '("p-a")
         (lambda ()
           (switch-to-buffer "p-a")
           (set-window-buffer (split-window-right) "p-a")
           (ponteggio-terminal directory)
           ;; A new one is where one is, as a file one finds; the other window stays.
           (should (equal (ponteggio-test--windows) (list name "p-a")))
           (delete-other-windows)
           (should (equal (ponteggio-test--names) (list name)))
           (should (equal (cddr (buffer-local-value 'ponteggio-buffer-what (get-buffer name)))
                          (list 'shell directory '(terminal) nil)))
           (should (equal (buffer-local-value 'ponteggio-buffer-state (get-buffer name)) nil))
           (should (equal (buffer-local-value 'ponteggio-agent-mode (get-buffer name)) t))
           (should (equal (and (process-live-p (get-buffer-process name)) t) t))
           ;; It is no garzone: not in the line, and what is handed for it is read by nobody.
           (should (equal (ponteggio-test--line) ""))
           (should (equal (ponteggio-garzone-event
                           (buffer-local-value 'ponteggio-garzone-token (get-buffer name))
                           (ponteggio-test--payload '(permission "Bash" nil)))
                          nil))
           (should (equal (buffer-local-value 'ponteggio-buffer-state (get-buffer name)) nil))
           ;; From elsewhere one goes back to it; with another, there are two.
           (switch-to-buffer "p-a")
           (should (equal (ponteggio-test--on) nil))
           (ponteggio-terminal directory)
           (should (equal (ponteggio-test--on) name))
           (should (equal (length (funcall ours)) 1))
           (ponteggio-terminal directory t)
           (should (equal (length (funcall ours)) 2))))
      (seq-do (lambda (buffer)
                (when-let* ((process (get-buffer-process buffer)))
                  (set-process-query-on-exit-flag process nil))
                (kill-buffer buffer))
              (funcall ours))
      (delete-directory directory t))))

(ert-deftest ponteggio-send-types-in-the-terminal-of-the-project ()
  "What is sent is run by the shell of the terminal, a line after the other."
  (should (equal (ponteggio-terminal-input "make test") "make test\r"))
  (should (equal (ponteggio-terminal-input "one\ntwo\n\n") "one\rtwo\r"))
  (should (equal (ponteggio-terminal-input "") "\r"))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (default-directory directory)
         (server-process nil)
         (ponteggio-agents
          (list (cons 'shell (ponteggio-agent '("sh") #'ponteggio-agent-plain-launch nil))))
         (written (lambda (file)
                    (ponteggio-test--until
                     (lambda () (file-exists-p (expand-file-name file directory)))))))
    (unwind-protect
        (progn
          ;; No terminal: nothing is sent, and it is said.
          (should-error (ponteggio-send "echo no") :type 'user-error)
          (let ((terminal (ponteggio-garzone-open
                           "send-tile" (ponteggio-garzone-new 'shell directory '(terminal)))))
            ;; Lines, to the terminal of where one is.
            (ponteggio-send "echo one > out-1\necho two > out-2\n")
            (should (equal (funcall written "out-1") t))
            (should (equal (funcall written "out-2") t))
            ;; The line one is on, as the command reads it; and to a garzone one names.
            (with-temp-buffer
              (insert "echo zero > out-0\necho three > out-3")
              (call-interactively #'ponteggio-send))
            (should (equal (funcall written "out-3") t))
            (should (equal (file-exists-p (expand-file-name "out-0" directory)) nil))
            (let ((default-directory temporary-file-directory))
              (ponteggio-send "echo four > out-4" (buffer-name terminal)))
            (should (equal (funcall written "out-4") t))
            ;; The ones it asks among, with a prefix argument.
            (should (equal (ponteggio-garzone--running) (list terminal)))))
      (when-let* ((buffer (get-buffer "send-tile")))
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest ponteggio-garzone-is-born-as-large-as-its-window ()
  "A terminal shown beside is born as wide as the window beside, not the one one was in.
Its size is taken once, as it starts: what the window does before is lost."
  (skip-unless (ponteggio-test--frame))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (server-process nil)
         (ponteggio-agents
          (list (cons 'shell (ponteggio-agent '("sh") #'ponteggio-agent-plain-launch nil))))
         (display-buffer-alist '(((category . ponteggio)
                                  (display-buffer-in-direction) (direction . right)))))
    (unwind-protect
        (ponteggio-test--on-frame
         '("file")
         (lambda ()
           (switch-to-buffer "file")
           (ponteggio-garzone directory 'shell)
           (let* ((buffer (get-buffer (format "shell: %s" (ponteggio-space-name directory))))
                  (window (get-buffer-window buffer)))
             (should (equal (ponteggio-test--windows) (list "file" (buffer-name buffer))))
             (should (< (window-total-width window) (frame-width)))
             (should (equal (buffer-local-value 'term-width buffer)
                            (with-selected-window window (window-max-chars-per-line)))))))
      (seq-do (lambda (buffer)
                (when (equal (buffer-local-value 'default-directory buffer) directory)
                  (when-let* ((process (get-buffer-process buffer)))
                    (set-process-query-on-exit-flag process nil))
                  (kill-buffer buffer)))
              (buffer-list))
      (delete-directory directory t))))

(ert-deftest ponteggio-garzone-opens-in-vterm ()
  "With the package vterm, a garzone is a vterm that stays when who works there has ended."
  (skip-unless (locate-library "vterm"))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (server-process nil)
         (ponteggio-garzone-terminal #'ponteggio-garzone-vterm)
         (ponteggio-agents
          (list (cons 'shell (ponteggio-agent '("sh" "-c" "echo 'it is \"here\"' > out; read line")
                                              #'ponteggio-agent-plain-launch nil))))
         (buffer (ponteggio-garzone-open "vterm-tile" (ponteggio-garzone-new 'shell directory '(terminal)))))
    (unwind-protect
        (progn
          (should (equal (buffer-local-value 'major-mode buffer) 'vterm-mode))
          (should (equal (ponteggio-test--until
                          (lambda () (file-exists-p (expand-file-name "out" directory))))
                         t))
          (process-send-string (get-buffer-process buffer) "\n")
          (should (equal (ponteggio-test--until (lambda () (not (get-buffer-process buffer)))) t))
          (should (equal (buffer-live-p buffer) t)))
      (when (buffer-live-p buffer)
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest ponteggio-garzone-opens-in-eat ()
  "With the package eat, a garzone is an eat that stays when who works there has ended."
  ;; eat runs what it is given with /usr/bin/env, which the sandbox of Nix has not.
  (skip-unless (and (locate-library "eat") (file-executable-p "/usr/bin/env")))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (server-process nil)
         (ponteggio-garzone-terminal #'ponteggio-garzone-eat)
         (ponteggio-agents
          (list (cons 'shell (ponteggio-agent '("sh" "-c" "echo 'it is \"here\"' > out; read line")
                                              #'ponteggio-agent-plain-launch nil))))
         (buffer (ponteggio-garzone-open "eat-tile" (ponteggio-garzone-new 'shell directory '(terminal)))))
    (unwind-protect
        (progn
          (should (equal (buffer-local-value 'major-mode buffer) 'eat-mode))
          (should (equal (buffer-local-value 'nobreak-char-display buffer) nil))
          (should (equal (ponteggio-test--until
                          (lambda () (file-exists-p (expand-file-name "out" directory))))
                         t))
          ;; A tab one comes back to has the point where it was: the window goes to the
          ;; cursor again, unless one is reading back.
          (with-current-buffer buffer
            (let ((inhibit-read-only t)
                  (window (selected-window))
                  (cursor (lambda () (marker-position (eat-term-display-cursor eat-terminal)))))
              (set-window-buffer window buffer)
              (eat-term-process-output eat-terminal "one\r\ntwo")
              (set-window-point window (point-min))
              (eat-emacs-mode)
              (ponteggio-garzone-eat-follow window)
              (should (equal (window-point window) (point-min)))
              (eat-semi-char-mode)
              (ponteggio-garzone-eat-follow window)
              (should (equal (window-point window) (funcall cursor)))
              (should (equal (> (funcall cursor) (point-min)) t))))
          (process-send-string (get-buffer-process buffer) "\n")
          (should (equal (ponteggio-test--until (lambda () (not (get-buffer-process buffer)))) t))
          (should (equal (buffer-live-p buffer) t)))
      (when (buffer-live-p buffer)
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest ponteggio-garzone-hears-the-keys-of-its-terminal ()
  "The keys as they come: a number answers, an arrow does not, nor a key when one reads back."
  (skip-unless (and (locate-library "eat") (file-executable-p "/usr/bin/env")))
  (let* ((server-process t)
         (ponteggio-garzone-terminal #'ponteggio-garzone-eat)
         (ponteggio-agents
          (list (cons 'claude (ponteggio-agent '("cat") #'ponteggio-agent-plain-launch
                                               ponteggio-event-codec))))
         (buffer (ponteggio-garzone-open
                  "eat-keys" (ponteggio-garzone-new 'claude temporary-file-directory '(terminal)))))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buffer)
          (let ((press (lambda (keys)
                         (ponteggio-state-tell buffer (mestiere-hook-told '(permission "Bash" nil)))
                         (execute-kbd-macro keys)
                         (car ponteggio-buffer-state))))
            (should (equal (funcall press [up]) 'waiting))
            (should (equal (funcall press "1") 'working))
            (should (equal (funcall press "\r") 'working))
            (eat-emacs-mode)
            (should (equal (funcall press [?\C-a]) 'waiting))))
      (when-let* ((process (get-buffer-process buffer)))
        (set-process-query-on-exit-flag process nil))
      (kill-buffer buffer))))

(ert-deftest ponteggio-garzone-that-is-killed-is-gone ()
  "An agent that ends without telling it is gone all the same."
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (server-process t)
         (server-use-tcp nil)
         (server-socket-dir directory)
         (ponteggio-agents
          (list (cons 'mute (ponteggio-agent '("sleep" "60") #'ponteggio-agent-plain-launch
                                             ponteggio-event-codec))))
         (buffer (ponteggio-garzone-open "killed" (ponteggio-garzone-new 'mute directory '(terminal)))))
    (unwind-protect
        (progn
          (ponteggio-state-set buffer (mestiere-state-working))
          (signal-process (get-buffer-process buffer) 'KILL)
          (should (ponteggio-test--until
                   (lambda () (equal (buffer-local-value 'ponteggio-buffer-state buffer)
                                     (mestiere-state-gone))))))
      (when-let* ((process (get-buffer-process buffer)))
        (set-process-query-on-exit-flag process nil))
      (kill-buffer buffer)
      (delete-directory directory t))))

(defun ponteggio-test--payload (event)
  "EVENT as a hook hands it over: its JSON, in base64."
  (base64-encode-string
   (encode-coding-string (sinopia-codec-show ponteggio-event-codec event) 'utf-8) t))

(ert-deftest ponteggio-garzone-event-is-where-the-state-changes ()
  (with-temp-buffer
    (setq-local ponteggio-garzone-token "token-1")
    (setq-local ponteggio-buffer-what (ponteggio-garzone-new 'claude "/w/" '(terminal)))
    (let ((tell (lambda (token event)
                  (should (equal (ponteggio-garzone-event token (ponteggio-test--payload event))
                                 nil))
                  ponteggio-buffer-state)))
      (should (equal (funcall tell "token-1" '(prompt "x")) '(working)))
      (should (equal (funcall tell "token-1" '(permission "Bash" nil)) '(waiting "Bash")))
      ;; Of a garzone that is not there, and what is not an event: nothing changes.
      (should (equal (funcall tell "token-2" '(stop "")) '(waiting "Bash")))
      (should (equal (ponteggio-garzone-event "token-1" "not base64, not JSON") nil))
      (should (equal (ponteggio-garzone-event "token-1" (base64-encode-string "{}" t)) nil))
      (should (equal ponteggio-buffer-state '(waiting "Bash")))
      (should (equal (funcall tell "token-1" '(stop "")) '(idle)))
      ;; What a buffer is and how it is doing are of the buffer, whatever its mode becomes.
      (text-mode)
      (should (equal (list (cddr ponteggio-buffer-what) ponteggio-buffer-state)
                     '((claude "/w/" (terminal) nil) (idle))))
      (should (equal (funcall tell "token-1" '(prompt "x")) '(working)))
      ;; A garzone of an agent that is not known, or that tells nothing: nobody reads what
      ;; is handed for it.
      (setq-local ponteggio-buffer-what (ponteggio-garzone-new 'nobody "/w/" '(terminal)))
      (should (equal (funcall tell "token-1" '(stop "")) '(working)))
      (setq-local ponteggio-buffer-what (ponteggio-garzone-new 'shell "/w/" '(terminal)))
      (should (equal (funcall tell "token-1" '(stop "")) '(working))))))

;;;; The spia: the state in the line, and the next that waits

(ert-deftest ponteggio-next-moves-what-waits-and-leaves-the-windows ()
  "On the frame: one goes to who waits as to a buffer, and the other windows stay."
  (skip-unless (ponteggio-test--frame))
  (ponteggio-test--on-frame
   '("p-a" "p-b" "p-c")
   (lambda ()
     (switch-to-buffer "p-a")
     (set-window-buffer (split-window-right) "p-b")
     (seq-do (lambda (name) (ponteggio-test--agent name (mestiere-state-idle))) '("p-b" "p-c"))
     ;; Nobody waits: it is said, and nothing moves.
     (should (equal (ponteggio-next) "Nobody waits for you"))
     (should (equal (ponteggio-test--windows) '("p-a" "p-b")))
     ;; One that is shown waits: one goes to its window.
     (ponteggio-test--agent "p-b" (mestiere-state-waiting "Bash"))
     (ponteggio-next)
     (should (equal (ponteggio-test--windows) '("p-a" "p-b")))
     (should (equal (ponteggio-test--on) "p-b"))
     ;; One is on the only one that waits: it is said.
     (should (equal (ponteggio-next) "Only this one waits for you"))
     ;; One that no window shows waits: it comes in the window one is on.
     (ponteggio-test--agent "p-b" (mestiere-state-working))
     (ponteggio-test--agent "p-c" (mestiere-state-waiting nil))
     (should (equal (ponteggio-test--line) "! 1"))
     (ponteggio-next)
     (should (equal (ponteggio-test--windows) '("p-a" "p-c")))
     (should (equal (ponteggio-test--on) "p-c")))))

;;;; Spaces: where an agent works, and its tools

(ert-deftest ponteggio-space-has-the-name-of-its-directory ()
  (should (equal (ponteggio-space-name "/work/api/") "api"))
  (should (equal (ponteggio-space-name "/work/api") "api"))
  (should (equal (ponteggio-space-name nil) "-")))

(ert-deftest ponteggio-space-is-the-agents ()
  "On the frame: an agent's space is the directory where it was opened, fixed then.
A file has none; who waits is counted, and next goes to it where
one is.  No tab, no project."
  (skip-unless (ponteggio-test--frame))
  (let* ((api (file-name-as-directory (make-temp-file "api" t)))
         (src (file-name-as-directory (expand-file-name "src" api)))
         (in (lambda (directory name)
               (with-current-buffer (get-buffer-create name)
                 (setq-local default-directory directory)
                 (ponteggio-pontata-mark (ponteggio-garzone-new 'shell directory '(terminal)))
                 (setq-local ponteggio-buffer-state (mestiere-state-idle))
                 (current-buffer)))))
    (make-directory src t)
    (unwind-protect
        (ponteggio-test--on-frame
         '("s-file" "s-a" "s-b")
         (lambda ()
           (funcall in api "s-a")
           (funcall in src "s-b")
           ;; Where it was opened: two agents, two spaces, one inside the other.
           (should (equal (ponteggio-space-of (get-buffer "s-a")) api))
           (should (equal (ponteggio-space-of (get-buffer "s-b")) src))
           ;; Fixed: what the buffer does after does not move it.
           (with-current-buffer "s-b" (setq-local default-directory api) (text-mode))
           (should (equal (ponteggio-space-of (get-buffer "s-b")) src))
           ;; A file is Emacs's: it has no space.
           (with-current-buffer "s-file" (setq-local default-directory src))
           (should (equal (ponteggio-space-of (get-buffer "s-file")) nil))
           ;; Who waits is counted; next goes to it, where one is.
           (switch-to-buffer "s-file")
           (should (equal (ponteggio-test--line) ""))
           (with-current-buffer "s-b" (setq-local ponteggio-buffer-state (mestiere-state-waiting "Bash")))
           (should (equal (ponteggio-test--line) "! 1"))
           (ponteggio-next)
           (should (equal (ponteggio-test--windows) '("s-b")))
           (should (equal (length (tab-bar-tabs)) 1))))
      (delete-directory api t))))

;;;; The garzone, from the hook to the line: with a server, and emacsclient

(defun ponteggio-test--until (done)
  "Let Emacs hear its processes until DONE gives non-nil, for ten seconds at most.
The answer is what DONE gave last."
  (named-let next ((tries 200))
    (or (funcall done)
        (and (> tries 0)
             (progn (accept-process-output nil 0.05)
                    (next (1- tries)))))))

(defun ponteggio-test--with-server (thunk)
  "Call THUNK while this Emacs is a server, with a socket of its own.
The answer is nil, without calling THUNK, if there is no emacsclient to reach it."
  (and (file-executable-p (ponteggio-garzone--client))
       (let* ((directory (make-temp-file "ponteggio" t))
              (server-socket-dir directory)
              (server-name "test")
              (server-use-tcp nil))
         (unwind-protect
             (progn (server-start)
                    (funcall thunk)
                    t)
           (server-start t)
           (delete-directory directory t)))))

(ert-deftest ponteggio-hook-hands-the-event-to-emacs ()
  "The command of the hooks, run as Claude Code runs it: the state of the garzone changes."
  (skip-unless (file-executable-p (ponteggio-garzone--client)))
  (ponteggio-test--with-server
   (lambda ()
     (with-temp-buffer
       (setq-local ponteggio-garzone-token "token-1")
       (setq-local ponteggio-buffer-what (ponteggio-garzone-new 'claude "/w/" '(terminal)))
       (let ((tell (lambda (environment json)
                     ;; The event is in a file, not written to the hook: outside a garzone the hook
                     ;; ends without reading, and Emacs, writing to one that has ended, calls
                     ;; it failed.
                     (let* ((process-environment environment)
                            (event (make-temp-file "event"))
                            (hook (progn
                                    (write-region json nil event nil 'silent)
                                    (make-process
                                     :name "hook" :connection-type 'pipe
                                     :command (list "sh" "-c"
                                                    (format "{ %s ; } < %s"
                                                            ponteggio-garzone-hook-command
                                                            (shell-quote-argument event)))))))
                       (ponteggio-test--until (lambda () (not (process-live-p hook))))
                       (delete-file event)
                       (process-exit-status hook)))))
         (should (equal (funcall tell (ponteggio-garzone--environment "token-1" default-directory)
                                 "{\"hook_event_name\": \"PermissionRequest\", \"tool_name\": \"Bash\",
  \"tool_input\": {\"command\": \"echo 'it is \\\"quoted\\\"' && true\"}}")
                        0))
         (should (equal ponteggio-buffer-state '(waiting "Bash")))
         ;; What a tool is to write can be large, more than an argument of a command can be.
         (should (equal (funcall tell (ponteggio-garzone--environment "token-1" default-directory)
                                 (json-serialize `((hook_event_name . "PermissionRequest")
                                                   (tool_name . "Write")
                                                   (tool_input (content . ,(make-string 1000000 ?a))))))
                        0))
         (should (equal ponteggio-buffer-state '(waiting "Write")))
         (ponteggio-state-set (current-buffer) '(waiting "Bash"))
         ;; Outside a garzone the hook does nothing, and ends well; and so if nobody answers.
         (should (equal (funcall tell process-environment "{\"hook_event_name\": \"Stop\"}") 0))
         (should (equal (funcall tell (cons "EMACS_SOCKET_NAME=/nowhere/at/all"
                                            (ponteggio-garzone--environment "token-1" default-directory))
                                 "{\"hook_event_name\": \"Stop\"}")
                        0))
         (should (equal ponteggio-buffer-state '(waiting "Bash"))))))))

(ert-deftest ponteggio-garzone-tells-from-its-terminal ()
  "A garzone is opened beside, and a stand-in for Claude Code tells a turn from there.
The stand-in is test/garzone/agent.el: it runs the hooks it is given as Claude
Code does.  So the environment, the settings, the command and the way in are
tried together."
  (skip-unless (and (ponteggio-test--frame) (file-executable-p (ponteggio-garzone--client))))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (ponteggio-agents
          (list (cons 'stand-in
                      (ponteggio-agent
                       (list (expand-file-name invocation-name invocation-directory) "--batch" "-Q" "-l"
                             (expand-file-name "test/garzone/agent.el" ponteggio-test--root))
                       #'ponteggio-agent-claude-launch ponteggio-event-codec))))
         (ponteggio-garzone-agent 'stand-in)
         (name (format "stand-in: %s" (file-name-nondirectory (directory-file-name directory))))
         (state (lambda () (buffer-local-value 'ponteggio-buffer-state (get-buffer name))))
         (answer (lambda () (process-send-string (get-buffer-process name) "\n"))))
    (unwind-protect
        (should
         (ponteggio-test--with-server
          (lambda ()
            (ponteggio-test--on-frame
             nil
             (lambda ()
               (ponteggio-garzone directory)
               ;; What is read of a garzone just opened is what it was opened with.
               (should (equal (ponteggio-test--names) (list name)))
               (should (equal (cddr (buffer-local-value 'ponteggio-buffer-what (get-buffer name)))
                              (list ponteggio-garzone-agent directory '(terminal) nil)))
               (should (equal (funcall state) '(idle)))
               ;; A message: it works, then it asks leave, and waits.
               (funcall answer)
               (should (equal (ponteggio-test--until
                               (lambda () (and (equal (funcall state) '(waiting "Bash")) t)))
                              t))
               (should (equal (ponteggio-test--line) "! 1"))
               (should (equal (ponteggio-test--waiting) (list name)))
               ;; Leave is given: the tool, and the end of the turn.
               (funcall answer)
               (should (equal (ponteggio-test--until (lambda () (and (equal (funcall state) '(idle)) t)))
                              t))
               ;; The session ends.
               (funcall answer)
               (should (equal (ponteggio-test--until (lambda () (and (equal (funcall state) '(gone)) t)))
                              t))
               (should (equal (ponteggio-test--line) ""))
               ;; It is started again: the same name, a new terminal, and it tells again.
               (should (equal (ponteggio-test--until (lambda () (not (get-buffer-process name))))
                              t))
               (with-current-buffer name (ponteggio-garzone-again))
               (should (equal (ponteggio-test--names) (list name)))
               (should (equal (cddr (buffer-local-value 'ponteggio-buffer-what (get-buffer name)))
                              (list ponteggio-garzone-agent directory '(terminal) nil)))
               (should (equal (funcall state) '(idle)))
               (funcall answer)
               (should (equal (ponteggio-test--until
                               (lambda () (and (equal (funcall state) '(waiting "Bash")) t)))
                              t))
               ;; One whose agent still runs is not started again.
               (should-error (with-current-buffer name (ponteggio-garzone-again))
                             :type 'user-error))))))
      ;; The terminal is the garzone's: it goes with its buffer, without asking.
      (when-let* ((buffer (get-buffer name)))
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(define-minor-mode ponteggio-test--envrc-local
  "A stand-in for envrc: a buffer has the environment of its directory, if it has an .envrc."
  :init-value nil
  (when (and ponteggio-test--envrc-local (file-exists-p (expand-file-name ".envrc" default-directory)))
    (setq-local process-environment
                (cons (concat "PONTEGGIO_TEST_DIR=" default-directory)
                      (default-value 'process-environment)))))

(define-globalized-minor-mode ponteggio-test--envrc-mode ponteggio-test--envrc-local
  (lambda () (ponteggio-test--envrc-local 1)))

(ert-deftest ponteggio-agents-have-the-environment-of-where-they-work ()
  "An agent has the environment Emacs gives a buffer where it works, and Ponteggio's.
Started from a buffer of another directory, which has an environment of its own,
as envrc gives one."
  (let* ((here (file-name-as-directory (make-temp-file "here" t)))
         (there (file-name-as-directory (make-temp-file "there" t)))
         (agent.sh (expand-file-name "test/sessione/agent.sh" ponteggio-test--root))
         (ponteggio-agents
          (list (cons 'probe (ponteggio-agent
                              '("sh" "-c" "env > env.out; sleep 5") #'ponteggio-agent-plain-launch nil
                              (ponteggio-session (list "sh" "-c" (concat "env > env.out; exec sh " agent.sh))
                                                 '(ready))))))
         (ponteggio-garzone-environment '("PONTEGGIO_EXTRA=1"))
         (out (expand-file-name "env.out" there))
         (env (lambda ()
                (ponteggio-test--until (lambda () (file-exists-p out)))
                (sleep-for 0.2)
                (prog1 (with-temp-buffer (insert-file-contents out) (split-string (buffer-string) "\n" t))
                  (delete-file out))))
         (from (generate-new-buffer "from")))
    (unwind-protect
        (progn
          (seq-do (lambda (directory)
                    (write-region "" nil (expand-file-name ".envrc" directory) nil 'silent))
                  (list here there))
          (ponteggio-test--envrc-mode 1)
          (with-current-buffer from
            (setq-local default-directory here)
            (fundamental-mode)
            (should (equal (car process-environment) (concat "PONTEGGIO_TEST_DIR=" here)))
            (ponteggio-garzone-open "probe-g" (ponteggio-garzone-new 'probe there '(terminal))))
          (let ((garzone (funcall env)))
            (should (member (concat "PONTEGGIO_TEST_DIR=" there) garzone))
            (should (seq-find (lambda (line) (string-prefix-p "PONTEGGIO_TOKEN=" line)) garzone))
            (should (member "PONTEGGIO_EXTRA=1" garzone)))
          (with-current-buffer from
            (ponteggio-sessione-open "probe-s" (ponteggio-garzone-new 'probe there '(text nil))))
          (let ((session (funcall env)))
            (should (member (concat "PONTEGGIO_TEST_DIR=" there) session))
            (should (member "PONTEGGIO_EXTRA=1" session)))
          ;; On a worktree it works there, with the programs of its space, in both channels:
          ;; there git has not brought the .envrc, as it does not know it.
          (delete-file (expand-file-name ".envrc" there))
          (ponteggio-garzone-open "probe-wg" (ponteggio-garzone-new 'probe here '(terminal) there))
          (should (member (concat "PONTEGGIO_TEST_DIR=" here) (funcall env)))
          (ponteggio-sessione-open "probe-ws" (ponteggio-garzone-new 'probe here '(text nil) there))
          (should (member (concat "PONTEGGIO_TEST_DIR=" here) (funcall env))))
      (ponteggio-test--envrc-mode -1)
      (seq-do (lambda (name)
                (when-let* ((buffer (get-buffer name)))
                  (when-let* ((process (get-buffer-process buffer)))
                    (set-process-query-on-exit-flag process nil))
                  (kill-buffer buffer)))
              '("from" "probe-g" "probe-s" "probe-wg" "probe-ws"))
      (delete-directory here t)
      (delete-directory there t))))

(ert-deftest ponteggio-garzone-wants-emacs-to-be-a-server ()
  (let ((server-process nil))
    (should-error (ponteggio-garzone-open "nobody" (ponteggio-garzone-new 'claude "/tmp/" '(terminal)))
                  :type 'user-error)))

;;;; The session: values


(defun ponteggio-test--acp (json)
  "JSON, a message of ACP, as the `acp' library reads it."
  (json-parse-string json :object-type 'alist :null-object nil :false-object nil))

(defun ponteggio-test--update (json)
  "The events of a session/update whose update is JSON."
  (mestiere-acp-read
   (ponteggio-test--acp
    (concat "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s-1\","
            "\"update\":" json "}}"))))

(ert-deftest ponteggio-sessione-reads-what-an-agent-says ()
  "Messages as Qwen Code 0.27.4 and claude-agent-acp 0.107.0 sent them, cut short."
  (let ((update #'ponteggio-test--update))
    ;; Text comes in pieces, and each is a reply; what the agent thinks is none.
    (should (equal (funcall update "{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Ho \"}}")
                   '((reply "Ho "))))
    (should (equal (funcall update "{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"\"}}")
                   nil))
    (should (equal (funcall update "{\"sessionUpdate\":\"agent_thought_chunk\",\"content\":{\"type\":\"text\",\"text\":\"hm\"}}")
                   nil))
    ;; A tool is called, and given its input; a call that is still pending says nothing more.
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"call_1\",\"status\":\"pending\",
\"title\":\"WriteFile\",\"content\":[],\"locations\":[],\"kind\":\"edit\",\"rawInput\":{\"file_path\":\"b.txt\"},
\"_meta\":{\"toolName\":\"write_file\"}}")
                   '((use "WriteFile" "{\"file_path\":\"b.txt\"}"))))
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"t\",\"title\":\"Read File\",\"rawInput\":{}}")
                   '((use "Read File" ""))))
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"call_1\",\"status\":\"in_progress\"}")
                   nil))
    ;; It has completed: what it gave, and the change it made, as a unified diff.
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"call_2\",\"status\":\"completed\",
\"content\":[{\"type\":\"diff\",\"path\":\"/p/calc.py\",\"oldText\":\"def add(a, b):\\n    return a - b\\n\",
\"newText\":\"def add(a, b):\\n    return a + b\\n\"}]}")
                   '((change "/p/calc.py" "--- /p/calc.py\n+++ /p/calc.py\n@@ -1,2 +1,2 @@\n def add(a, b):\n-    return a - b\n+    return a + b\n")
                     (result t ""))))
    ;; A file that was not there.
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"t\",\"status\":\"completed\",
\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"written\"}},
{\"type\":\"diff\",\"path\":\"/p/b.txt\",\"oldText\":null,\"newText\":\"hi\"}]}")
                   '((change "/p/b.txt" "--- /p/b.txt\n+++ /p/b.txt\n@@ -0,0 +1,1 @@\n+hi\n")
                     (result t "written"))))
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"t\",\"status\":\"failed\",
\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"one\"}},
{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"two\"}}]}")
                   '((result nil "one\ntwo"))))
    ;; Claude Code tells the diff of what it is to do, and then, with the answer of the tool,
    ;; of what it did: only that is a change.
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Edit\"}},\"toolCallId\":\"t\",
\"sessionUpdate\":\"tool_call_update\",\"content\":[{\"type\":\"diff\",\"path\":\"/p/a\",\"oldText\":\"x\",\"newText\":\"y\"}]}")
                   nil))
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Edit\",\"toolResponse\":{\"filePath\":\"/p/a\"}}},
\"toolCallId\":\"t\",\"sessionUpdate\":\"tool_call_update\",
\"content\":[{\"type\":\"diff\",\"path\":\"/p/a\",\"oldText\":\"x\",\"newText\":\"y\"}]}")
                   '((change "/p/a" "--- /p/a\n+++ /p/a\n@@ -1,1 +1,1 @@\n-x\n+y\n"))))
    ;; Its old text is only the lines around the change: the lines are those of its hunks.
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Edit\",\"toolResponse\":{\"filePath\":\"/p/n\",
\"structuredPatch\":[{\"oldStart\":5,\"oldLines\":3,\"newStart\":5,\"newLines\":3,\"lines\":[\" l5\",\"-l6\",\"+six\",\" l7\"]}]}}},
\"toolCallId\":\"t\",\"sessionUpdate\":\"tool_call_update\",
\"content\":[{\"type\":\"diff\",\"path\":\"/p/n\",\"oldText\":\"l5\\nl6\\nl7\",\"newText\":\"l5\\nsix\\nl7\"}]}")
                   '((change "/p/n" "--- /p/n\n+++ /p/n\n@@ -5,3 +5,3 @@\n l5\n-l6\n+six\n l7\n"))))
    ;; A plan, as Qwen Code tells its todos.
    (should (equal (funcall update "{\"sessionUpdate\":\"plan\",\"entries\":[
{\"content\":\"read calc.py\",\"priority\":\"medium\",\"status\":\"completed\",\"_meta\":{\"qwenTodo\":{\"id\":\"1\"}}},
{\"content\":\"fix calc.py\",\"priority\":\"medium\",\"status\":\"in_progress\"}]}")
                   '((plan (("completed" . "read calc.py") ("in_progress" . "fix calc.py"))))))
    ;; A helper of Claude Code: its call, what it does on the way, and its call completed.
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Agent\"}},\"toolCallId\":\"toolu_h\",
\"sessionUpdate\":\"tool_call\",\"rawInput\":{\"description\":\"Read calc.py\"},\"status\":\"pending\",\"title\":\"Task\",\"kind\":\"think\"}")
                   '((helper "toolu_h" "Read calc.py"))))
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Read\",\"parentToolUseId\":\"toolu_h\"}},
\"toolCallId\":\"toolu_r\",\"sessionUpdate\":\"tool_call\",\"rawInput\":{\"file_path\":\"calc.py\"},\"title\":\"Read calc.py\"}")
                   '((aside "toolu_h" (use "Read calc.py" "{\"file_path\":\"calc.py\"}")))))
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Agent\"}},\"toolCallId\":\"toolu_h\",
\"sessionUpdate\":\"tool_call_update\",\"status\":\"completed\",
\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"Line 2 subtracts.\"}}]}")
                   '((helped "toolu_h" t "Line 2 subtracts."))))
    ;; What is not an event is none, whatever it is.
    (should (equal (seq-mapcat update '("{\"sessionUpdate\":\"usage_update\",\"used\":1,\"size\":2}"
                                        "{\"sessionUpdate\":\"available_commands_update\",\"availableCommands\":[]}"
                                        "{\"sessionUpdate\":\"user_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"x\"}}"
                                        "{\"sessionUpdate\":\"plan\",\"entries\":\"no\"}"
                                        "{}" "42" "[1]"))
                   nil))
    (should (equal (mestiere-acp-read (ponteggio-test--acp "{\"jsonrpc\":\"2.0\",\"method\":\"_auth/status_update\",\"params\":{}}"))
                   nil))))

(ert-deftest ponteggio-sessione-reads-what-is-asked ()
  "Leave asked as Qwen Code asked it, and the answer chosen by its kind."
  (let* ((message (ponteggio-test--acp "{\"jsonrpc\":\"2.0\",\"id\":0,\"method\":\"session/request_permission\",
\"params\":{\"sessionId\":\"s\",\"options\":[{\"optionId\":\"proceed_always\",\"name\":\"Allow All Edits\",\"kind\":\"allow_always\"},
{\"optionId\":\"proceed_once\",\"name\":\"Allow\",\"kind\":\"allow_once\"},
{\"optionId\":\"cancel\",\"name\":\"Reject\",\"kind\":\"reject_once\"}],
\"toolCall\":{\"toolCallId\":\"call_p\",\"status\":\"pending\",\"title\":\"Writing to b.txt\",\"kind\":\"edit\"}}}"))
         (events (mestiere-acp-read message)))
    (pcase-let ((`((ask ,id ,tool ,request)) events))
      (should (equal (list id tool) '(0 "Writing to b.txt")))
      (should (equal (ponteggio-sessione-option request t) "proceed_once"))
      (should (equal (ponteggio-sessione-option request nil) "cancel"))
      (should (equal (ponteggio-sessione-option request 'always) "proceed_always"))
      (should (equal (ponteggio-sessione-show `(ask 0 "W" ,request)) "  ? W asks leave: r shows it, to answer\n"))
      (should (equal (ponteggio-sessione-show '(ask 0 "W" ((options . [])))) "  ? W asks leave: r shows it, to answer\n"))
      (should (equal (ponteggio-sessione-option '((options . [])) t) nil)))
    ;; Another request is no event: it is answered that it is not known.
    (should (equal (mestiere-acp-read (ponteggio-test--acp "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"craft/drainMidTurnQueue\",\"params\":{}}"))
                   nil))))

(ert-deftest ponteggio-sessione-tells-what-its-agent-can ()
  "What the agent of a session can tell: Claude Code no plan, Qwen Code no helpers."
  (let ((tells (lambda (agent) (ponteggio-sessione-tells (ponteggio-garzone-new agent "/p/" '(text nil))))))
    (should (equal (list (and (memq 'change (funcall tells 'claude)) t)
                         (memq 'plan (funcall tells 'claude))
                         (and (memq 'plan (funcall tells 'qwen)) t)
                         (memq 'helper (funcall tells 'qwen)))
                   '(t nil t nil)))
    (should (equal (ponteggio-sessione-tells (ponteggio-garzone-new 'claude "/p/" '(terminal))) nil))
    (should (equal (funcall tells 'shell) nil))))

(ert-deftest ponteggio-sessione-works-while-a-helper-does ()
  "The turn ends with a helper still at work: the session works until it is back."
  (let ((after (lambda (events)
                 (seq-reduce #'mestiere-state-after events (list (mestiere-state-idle))))))
    (should (equal (funcall after '((said "x") (helper "t-2" "read") (done t)))
                   '((working) (helper "t-2" "read"))))
    (should (equal (funcall after '((said "x") (helper "t-2" "read") (done t)
                                    (helped "t-2" t "ok") (reply "so") (done t)))
                   '((idle))))
    ;; A request while a helper works: it waits, and the answer leaves the helper.
    (should (equal (funcall after '((helper "t-2" "read") (ask 1 "Bash" nil)))
                   '((waiting "Bash") (helper "t-2" "read") (ask 1 "Bash" nil))))
    (should (equal (funcall after '((helper "t-2" "read") (ask 1 "Bash" nil) (answered 1 t)))
                   '((working) (helper "t-2" "read"))))
    (should (equal (funcall after '((helper "t-2" "read") (end))) '((gone))))))

(ert-deftest ponteggio-state-after-knows-what-is-asked ()
  "Two requests, answered the second first: it waits until both are."
  (let ((after (lambda (events)
                 (seq-reduce #'mestiere-state-after events (list (mestiere-state-idle))))))
    (should (equal (funcall after '((said "x") (ask 1 "Write" nil) (ask 2 "Bash" nil)))
                   '((waiting "Write") (said "x") (ask 1 "Write" nil) (ask 2 "Bash" nil))))
    ;; What you said is the turn: it is there until the turn ends.
    (should (equal (funcall after '((said "x") (reply "y"))) '((working) (said "x"))))
    (should (equal (funcall after '((said "x") (reply "y") (done t))) '((idle))))
    (should (equal (funcall after '((ask 1 "Write" nil) (ask 2 "Bash" nil) (reply "so")
                                    (answered 2 t)))
                   '((waiting "Write") (ask 1 "Write" nil))))
    (should (equal (funcall after '((ask 1 "Write" nil) (ask 2 "Bash" nil)
                                    (answered 2 t) (answered 1 nil)))
                   '((working))))
    ;; The end of the turn, and of the process, take what was asked with them.
    (should (equal (funcall after '((ask 1 "Write" nil) (done t))) '((idle))))
    (should (equal (funcall after '((ask 1 "Write" nil) (end))) '((gone))))))

(defconst ponteggio-test--told
  '((ready "s" nil) (mode "auto") (said "x") (reply "y") (reply "\nz") (use "Write" "{}") (result t "z")
    (result nil "no") (note "n") (ask 1 "Write" nil) (ask 2 "Bash" nil) (answered 1 t)
    (answered 2 nil) (answered 1 always) (done t) (done nil) (end) (change "a" "patch")
    (plan (("pending" . "a"))) (helper "h" "a") (helped "h" t "ok") (aside "h" (reply "z"))
    (aside "h" (change "b" "p")) (goal "g") (reached 1 "g") (reached 2 "h"))
  "Events of a session, few enough that they meet: answers find what they answer.")

(ert-deftest ponteggio-sessione-laws-see-every-event ()
  "The laws of a session are checked on every kind of event: one added is not left out."
  (should (equal (seq-difference (seq-map #'car (sinopia-card-intros mestiere-told))
                                 (seq-map #'car ponteggio-test--told))
                 nil)))

(defun ponteggio-test--gen-turns ()
  "A generator of what happens in a session: events, one after the other."
  (sinopia-gen-list (sinopia-gen-element ponteggio-test--told)))

(defun ponteggio-test--after (events)
  "The session after EVENTS, from idle: (STATE . PENDING)."
  (seq-reduce #'mestiere-state-after events (list (mestiere-state-idle))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-shows-every-event
              "Whatever came before it, an event is shown as text, and so is its text."
              (list (sinopia-gen-element ponteggio-test--told)
                    (sinopia-gen-element (cons nil ponteggio-test--told)))
              (lambda (event before)
                (and (stringp (ponteggio-sessione-show event before))
                     (stringp (ponteggio-sessione-text event before))))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-goals-are-yours
              "There are as many goals as you set, and no more reached than the agent said."
              (list (ponteggio-test--gen-turns))
              (lambda (events)
                (let ((goals (seq-reduce #'mestiere-goals-after events nil))
                      (count (lambda (tag) (seq-count (lambda (event) (eq (car event) tag)) events))))
                  (and (= (length goals) (funcall count 'goal))
                       (<= (seq-count #'cdr goals) (funcall count 'reached)))))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-brief-is-a-line
              "What a line shows of a text is one line, and fits."
              (list (sinopia-gen-string "ab\n`"))
              (lambda (text)
                (let ((brief (mestiere-brief text)))
                  (and (not (string-search "\n" brief)) (<= (string-width brief) 160))))))

(defun ponteggio-test--apply (old patch)
  "OLD, a list of lines, after PATCH, a unified diff of one hunk.
Nil if the lines the patch says were there are not."
  (pcase-let* ((`(,_ ,_ ,header . ,body) (split-string patch "\n" t))
               (`(,from ,count)
                (and (string-match "^@@ -\\([0-9]+\\),\\([0-9]+\\)" header)
                     (list (string-to-number (match-string 1 header))
                           (string-to-number (match-string 2 header)))))
               (start (if (zerop count) from (1- from)))
               (side (lambda (marks)
                       (seq-map (lambda (line) (substring line 1))
                                (seq-filter (lambda (line) (memq (aref line 0) marks)) body)))))
    (and (equal (seq-subseq old start (+ start count)) (funcall side '(?\s ?-)))
         (append (seq-take old start) (funcall side '(?\s ?+)) (seq-drop old (+ start count))))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-patch-gives-the-new-text
              "The patch of a change, applied to the old text, gives the new: no line lost or moved."
              (list (sinopia-gen-list (sinopia-gen-element '("a" "b" "c" "")))
                    (sinopia-gen-list (sinopia-gen-element '("a" "b" "c" ""))))
              (lambda (old new)
                (let ((text (lambda (lines) (and lines (concat (string-join lines "\n") "\n")))))
                  (equal (ponteggio-test--apply
                          old (mestiere-acp-patch
                               `((path . "f") (oldText . ,(funcall text old))
                                 (newText . ,(or (funcall text new) "")))))
                         new)))))

(defconst ponteggio-test--turn
  '((ready "s-1" nil) (said "write a.txt\nplease") (reply "I write") (reply " it.")
    (use "Write" "{\"file_path\":\"a.txt\"}") (result nil "not granted\nat all") (note "a warning")
    (result t "") (ask 1 "Bash" nil) (answered 1 t) (ask 2 "Bash" nil) (answered 2 nil)
    (change "a.txt" "diff") (plan (("completed" . "read") ("in_progress" . "fix") ("pending" . "test")))
    (reply "Done.") (done t) (done nil) (end))
  "A session, an event after the other.")

(defun ponteggio-test--shown (events)
  "What one reads of EVENTS, one after the other, as the buffer of a session has it."
  (car (seq-reduce (pcase-lambda (`(,text . ,before) event)
                     (cons (concat text (ponteggio-sessione-show event before))
                           (ponteggio-sessione-after event before)))
                   events '("" . nil))))

(ert-deftest ponteggio-state-follows-a-turn ()
  "The state after each event: it works from what one says to the end of the turn."
  (should (equal (seq-map (lambda (n) (car (ponteggio-test--after (seq-take ponteggio-test--turn n))))
                          (number-sequence 1 (length ponteggio-test--turn)))
                 '((idle) (working) (working) (working) (working) (working) (working)
                   (working) (waiting "Bash") (working) (waiting "Bash") (working)
                   (working) (working) (working) (idle) (idle) (gone)))))

(ert-deftest ponteggio-sessione-shows-what-one-reads ()
  (should (equal (ponteggio-test--shown ponteggio-test--turn)
                 (concat "\n> write a.txt\n> please\n"
                         "\nI write it.\n"
                         "\n[Write] {\"file_path\":\"a.txt\"}\n"
                         "  ! not granted\n"
                         "  # a warning\n"
                         "  ? Bash asks leave: r shows it, to answer\n" "  = yes\n"
                         "  ? Bash asks leave: r shows it, to answer\n" "  ! no\n"
                         "  + a.txt\n"
                         "\n[plan]\n  [x] read\n  [>] fix\n  [ ] test\n"
                         "\nDone.\n"
                         "\n! the turn failed\n"
                         "\n~ the session has ended\n")))
  ;; What a helper does is set aside, and what it replies comes back with it.
  (should (equal (ponteggio-test--shown '((helper "t-2" "Read calc.py")
                                          (aside "t-2" (use "Read" "")) (aside "t-2" (reply "so"))
                                          (aside "t-2" (ready "s" nil)) (helped "t-2" t "Line 2.")))
                 "\n[helper] Read calc.py\n  | [Read]\n  = helper: Line 2.\n"))
  ;; Of what a tool gave, the first line that says something.
  (should (equal (ponteggio-sessione-show '(result t "```console\n\n1\tdef add(a, b):\n```"))
                 "  = 1\tdef add(a, b):\n"))
  ;; What a tool is given is one line, and no longer than one reads.
  (should (equal (length (ponteggio-sessione-show `(use "Bash" ,(make-string 500 ?x))))
                 (length (concat "\n[Bash] " (make-string 160 ?x) "\n")))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-a-reply-is-its-pieces
              "However a reply is cut in pieces, one reads the same."
              (list (sinopia-gen-list (sinopia-gen-string "ab\n")))
              (lambda (pieces)
                (let ((whole (apply #'concat pieces)))
                  (or (string-empty-p whole)
                      (equal (ponteggio-test--shown
                              (append (seq-map #'mestiere-told-reply
                                               (seq-remove #'string-empty-p pieces))
                                      (list (mestiere-told-done t))))
                             (ponteggio-test--shown (list (mestiere-told-reply whole)
                                                          (mestiere-told-done t)))))))))

(ert-deftest ponteggio-sessione-a-turn-begins-where-you-speak ()
  "The changes of the last turn are from what you said last: a quote is not that."
  (with-temp-buffer
    (ponteggio-sessione-mode)
    (let ((tell (lambda (&rest events)
                  (seq-do (lambda (event) (ponteggio-sessione-event (current-buffer) event))
                          events))))
      (funcall tell '(said "x") '(change "a" "pa") '(reply "> a quote\n> of a reply\n")
               '(change "b" "pb") '(done t))
      (should (equal (ponteggio-sessione-changes (current-buffer)) '("pa" "pb")))
      (funcall tell '(said "y") '(change "c" "pc") '(done t))
      (should (equal (ponteggio-sessione-changes (current-buffer)) '("pc")))
      (should (equal (ponteggio-sessione-changes (current-buffer) t) '("pa" "pb" "pc"))))))

(sinopia-law-ert
 (sinopia-law
  'said-is-where-n-stops
  "In a session n stops at each thing one said, in order, and at nothing else; p goes back.
What is said is quoted as one says it, and a reply can quote so too: n does not stop there."
  (list (sinopia-gen-list
         (sinopia-gen-element '((said "x") (said "two\nlines") (reply "> x\n") (reply "y")
                                (use "Bash" "ls") (note "n") (done t)))))
  (lambda (events)
    (with-temp-buffer
      (ponteggio-sessione-mode)
      (seq-do (lambda (event) (ponteggio-sessione-event (current-buffer) event)) events)
      (let* ((said (seq-keep (pcase-lambda (`(,what ,text)) (and (eq what 'said) text)) events))
             (stops (lambda (go)
                      (named-let on ((found nil))
                        (if (condition-case nil (progn (funcall go) t) (user-error nil))
                            (on (cons (point) found))
                          found))))
             (first (lambda (text) (concat "> " (car (split-string text "\n")))))
             (forth (progn (goto-char (point-min)) (reverse (funcall stops #'ponteggio-sessione-next))))
             (back (progn (goto-char (point-max)) (funcall stops #'ponteggio-sessione-previous))))
        (and (equal forth back)
             (equal (seq-map (lambda (at) (goto-char at)
                               (buffer-substring-no-properties at (pos-eol)))
                             forth)
                    (seq-map first said))
             ;; A count goes that far, as everywhere.
             (or (null forth)
                 (progn (goto-char (point-min)) (ponteggio-sessione-next (length forth))
                        (= (point) (car (last forth)))))))))))

(ert-deftest ponteggio-sessione-patch-is-the-lines-that-changed ()
  "The diff of a change: the lines that changed, and three around them."
  (let ((patch (lambda (old new)
                 (mestiere-acp-patch `((path . "f") (oldText . ,old) (newText . ,new)))))
        (numbered (lambda (letter changed)
                    (mapconcat (lambda (n) (if (equal n changed) "b5" (format "%s%d" letter n)))
                               (number-sequence 1 10) "\n"))))
    ;; One line of ten: where it is, not from the first.
    (should (equal (funcall patch (funcall numbered "a" nil) (funcall numbered "a" 5))
                   "--- f\n+++ f\n@@ -2,7 +2,7 @@\n a2\n a3\n a4\n-a5\n+b5\n a6\n a7\n a8\n"))
    ;; A line added, with what is around it.
    (should (equal (funcall patch "a1\na2\na3\na4\n" "a1\na2\nX\na3\na4\n")
                   "--- f\n+++ f\n@@ -1,4 +1,5 @@\n a1\n a2\n+X\n a3\n a4\n"))
    ;; A line taken away at the end.
    (should (equal (funcall patch "a1\na2\n" "a1\n")
                   "--- f\n+++ f\n@@ -1,2 +1,1 @@\n a1\n-a2\n"))
    ;; A file that was not there.
    (should (equal (funcall patch nil "x\ny\n") "--- f\n+++ f\n@@ -0,0 +1,2 @@\n+x\n+y\n"))))

;;;; The session, from the agent to the buffer

(ert-deftest ponteggio-closing-a-garzone-that-runs-asks ()
  "Emacs asks before one closes a garzone whose program runs, in each channel: an example.
Who is asked and leaves keeps the garzone.  Who says yes is asked once, of that buffer, and
of nothing that Ponteggio keeps beside it."
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (ponteggio-agents
          (list (cons 'stand-in
                      (ponteggio-agent
                       '("sleep" "30") #'ponteggio-agent-plain-launch nil
                       (ponteggio-session
                        (list "sh" (expand-file-name "test/sessione/agent.sh" ponteggio-test--root))
                        '(ready mode said reply use result note ask answered done end change))))))
         (ponteggio-garzone-terminal #'ponteggio-garzone-term)
         (garzoni (list (cons 'terminal
                              (ponteggio-garzone-open
                               "stand-in" (ponteggio-garzone-new 'stand-in directory '(terminal))))
                        (cons 'text (ponteggio-sessione-start directory 'stand-in))))
         (asked (generate-new-buffer " *asked*"))
         ;; What Emacs asks is written down, a line each, and the answer is ANSWER's.
         (close (lambda (buffer answer)
                  (cl-letf (((symbol-function 'yes-or-no-p)
                             (lambda (prompt)
                               (with-current-buffer asked (insert prompt "\n"))
                               (funcall answer))))
                    (kill-buffer buffer)
                    ;; What ends after it, and what it closes, is heard here too.
                    (ponteggio-test--until
                     (lambda () (not (seq-some (lambda (process)
                                                 (eq (process-get process 'ponteggio-buffer) buffer))
                                               (process-list)))))
                    (accept-process-output nil 0.2)))))
    (unwind-protect
        (seq-do
         (pcase-lambda (`(,channel . ,buffer))
           (let ((name (buffer-name buffer)))
             (should (ponteggio-test--until (lambda () (process-live-p (get-buffer-process buffer)))))
             (should (equal (list channel
                                  (catch 'left (funcall close buffer (lambda () (throw 'left 'left))))
                                  (buffer-live-p buffer))
                            (list channel 'left t)))
             (with-current-buffer asked (erase-buffer))
             (funcall close buffer #'always)
             (should (equal (list channel (buffer-live-p buffer)
                                  (with-current-buffer asked (buffer-string)))
                            (list channel nil
                                  (format "Buffer \"%s\" has a running process; kill it? \n" name))))))
         garzoni)
      ;; An agent that is taken away, as D does, or ends: nobody is asked of what was beside it.
      (let* ((buffer (ponteggio-sessione-start directory 'stand-in))
             (process (get-buffer-process buffer)))
        (with-current-buffer asked (erase-buffer))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (with-current-buffer asked (insert prompt "\n")) t)))
          (delete-process process)
          (ponteggio-test--until
           (lambda () (not (buffer-live-p (process-get process 'ponteggio-errors)))))
          (accept-process-output nil 0.2))
        (should (equal (with-current-buffer asked (buffer-string)) ""))
        (kill-buffer buffer))
      ;; Nor of one that began badly: its buffer goes, and so does its program.
      (let ((before (process-list)))
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (prompt) (with-current-buffer asked (insert prompt "\n")) nil))
                  ((symbol-function 'ponteggio-state-begin) (lambda (&rest _) (error "It does not begin"))))
          (should-error (ponteggio-sessione-start directory 'stand-in)))
        (should (equal (list (with-current-buffer asked (buffer-string))
                             (seq-filter #'process-live-p (seq-difference (process-list) before)))
                       '("" nil))))
      (kill-buffer asked)
      (seq-do (pcase-lambda (`(,_ . ,buffer))
                (when (buffer-live-p buffer)
                  (when-let* ((process (get-buffer-process buffer)))
                    (set-process-query-on-exit-flag process nil))
                  (kill-buffer buffer)))
              garzoni)
      (delete-directory directory t))))

(ert-deftest ponteggio-review-keeps-the-keys-of-a-diff ()
  "What a garzone has changed is a diff one only reads, also for who has `view-read-only'.
View mode would take RET, which goes to the file, and n, which goes to the next piece."
  (let ((view-read-only t))
    (save-window-excursion
      (ponteggio-review-show "x" temporary-file-directory "--- a/f\n+++ b/f\n@@ -1 +1 @@\n-a\n+b\n")
      (unwind-protect
          (with-current-buffer "*review: x*"
            (should (equal (list major-mode buffer-read-only (bound-and-true-p view-mode)
                                 (key-binding (kbd "RET")) (key-binding "n"))
                           '(diff-mode t nil diff-goto-source diff-hunk-next))))
        (kill-buffer "*review: x*")))))

(ert-deftest ponteggio-sessione-tells-in-its-buffer ()
  "A session is opened beside, and a stand-in agent tells a turn in it.
The stand-in is test/sessione/agent.sh: it speaks ACP, and asks leave as an
agent asks it."
  (skip-unless (ponteggio-test--frame))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (stand-in (lambda (&rest more)
                     (list (cons 'stand-in
                                 (ponteggio-agent
                                  '("true") #'ponteggio-agent-plain-launch nil
                                  (ponteggio-session
                                   (append (list "sh" (expand-file-name "test/sessione/agent.sh"
                                                                        ponteggio-test--root))
                                           more)
                                   '(ready mode said reply use result note ask answered done end
                                           change)))))))
         (ponteggio-agents (funcall stand-in))
         (ponteggio-garzone-agent 'stand-in)
         (name (format "stand-in: %s" (file-name-nondirectory (directory-file-name directory))))
         (state (lambda () (buffer-local-value 'ponteggio-buffer-state (get-buffer name))))
         (id (lambda () (ponteggio-conversation (get-buffer name))))
         (text (lambda () (with-current-buffer name (buffer-string))))
         (is (lambda (wanted) (ponteggio-test--until (lambda () (equal (funcall state) wanted)))))
         ;; It is ready when it would take a line.
         (ready (lambda () (ponteggio-test--until
                            (lambda () (cdr (mestiere-after
                                             (buffer-local-value 'ponteggio-acp-source (get-buffer name))
                                             (mestiere-news-say "x")))))))
         (asked (concat "\n> write a.txt\n"
                        "\nI write it.\n"
                        "\n[Write] {\"file_path\":\"a.txt\",\"content\":\"hi\"}\n"
                        "  ? Write asks leave: r shows it, to answer\n"))
         (given (concat asked "  = yes\n" "  + a.txt\n" "  = written\n" "\nI wrote it.\n"))
         (denied (concat asked "  ! no\n" "  ! not granted\n" "\nI could not.\n")))
    (unwind-protect
        (ponteggio-test--on-frame
         nil
         (lambda ()
           (ponteggio-sessione directory)
           ;; What is read of a session just opened is what it was opened with, and it has
           ;; no id: the agent gives it one when the session begins.
           (pcase-let ((`(,opened) (ponteggio-test--names))
                       (`(garzone ,_ ,agent ,folder (text ,nothing) ,_)
                        (buffer-local-value 'ponteggio-buffer-what (get-buffer name))))
             (should (equal (list opened agent folder nothing) (list name 'stand-in directory nil)))
             (should (equal (funcall state) '(idle)))
             (should (equal (and (funcall ready) t) t))
             (should (equal (funcall id) "s-1"))
             (should (equal (process-command (get-buffer-process name))
                            (list "sh" (expand-file-name "test/sessione/agent.sh"
                                                         ponteggio-test--root))))
             ;; The agent gives its modes, and one is chosen; one it has not, it says so.
             (with-current-buffer name
               (should (equal (seq-map (lambda (mode) (alist-get 'id mode)) ponteggio-sessione-modes)
                              '("auto" "default")))
               (ponteggio-sessione-set-mode "none")
               (ponteggio-sessione-set-mode "default"))
             (should (equal (ponteggio-test--until
                             (lambda () (and (string-search "# the mode is default" (funcall text)) t)))
                            t))
             (should (string-prefix-p "  # the mode is auto\n  # No such mode\n" (funcall text)))
             (with-current-buffer name (let ((inhibit-read-only t)) (erase-buffer)))
             ;; One writes something, in a buffer of its own, and says it: it works, and
             ;; then it asks leave, and waits.  What cannot be said is not lost.
             (switch-to-buffer name)
             (should-error (ponteggio-test--answer t) :type 'user-error)
             (ponteggio-sessione-write)
             ;; It is shown where Emacs shows what a command makes: here, beside the session.
             (should (equal (buffer-name (window-buffer (selected-window))) (format "*say: %s*" name)))
             (should (get-buffer-window name))
             (with-current-buffer (format "*say: %s*" name)
               (insert "  \n ")
               (should-error (ponteggio-sessione-send) :type 'user-error)
               (should (equal (buffer-string) "  \n "))
               (erase-buffer)
               (insert "write a.txt\n")
               (ponteggio-sessione-send))
             (should-not (get-buffer (format "*say: %s*" name)))
             ;; Said, it goes, and the session is still shown.
             (should (get-buffer-window name))
             (should (equal (funcall state) '(working)))
             (with-current-buffer name
               (should-error (ponteggio-sessione-say "more") :type 'user-error))
             (should (equal (ponteggio-test--line) ""))
             (should (equal (funcall is '(waiting "Write")) t))
             (should (equal (ponteggio-test--line) "! 1"))
             (should (equal (ponteggio-test--waiting) (list name)))
             (should (equal (funcall text) asked))
             ;; Leave is given: it works, the tool changes the file, and the turn ends.
             (with-current-buffer name (ponteggio-test--answer t))
             (should (equal (funcall state) '(working)))
             (should (equal (funcall is '(idle)) t))
             (should (equal (funcall text) given))
             ;; The change of the turn is there to review, as a diff.
             (with-current-buffer name
               (should (equal (ponteggio-sessione-changes (current-buffer))
                              '("--- a.txt\n+++ a.txt\n@@ -0,0 +1,1 @@\n+hi\n")))
               (ponteggio-review))
             (with-current-buffer (format "*review: %s*" name)
               (should (equal (list major-mode buffer-read-only (buffer-string))
                              '(diff-mode t "--- a.txt\n+++ a.txt\n@@ -0,0 +1,1 @@\n+hi\n")))
               (kill-buffer))
             (with-current-buffer name
               (should-error (ponteggio-test--answer nil) :type 'user-error))
             ;; The process ends: the session is gone, and nothing is said to nobody.
             (delete-process (get-buffer-process name))
             (should (equal (funcall is '(gone)) t))
             (should (equal (ponteggio-test--line) ""))
             (with-current-buffer name
               (should-error (ponteggio-sessione-say "more") :type 'user-error))
             ;; It is taken up again, in its buffer: what was read is there, and what the agent
             ;; tells again of the old turns is not read twice.
             (with-current-buffer name (ponteggio-garzone-again))
             (should (equal (and (funcall ready) t) t))
             (should (equal (funcall state) '(idle)))
             (should (equal (funcall text) (concat given "\n~ the session has ended\n")))
             ;; Leave is denied: the tool fails, the agent says so, and the turn ends.
             (with-current-buffer name
               (should-error (ponteggio-garzone-again) :type 'user-error)
               (ponteggio-sessione-say "write a.txt"))
             (should (equal (funcall is '(waiting "Write")) t))
             (with-current-buffer name (ponteggio-test--answer nil))
             (should (equal (funcall is '(idle)) t))
             (should (equal (funcall text) (concat given "\n~ the session has ended\n" denied)))
             ;; A turn that changed nothing has nothing to review; the session has.
             (with-current-buffer name
               (should-error (ponteggio-review) :type 'user-error)
               (should (equal (length (ponteggio-sessione-changes (current-buffer) t)) 1)))
             ;; The turn is stopped while it asks: what it asks is answered so, and it ends.
             (with-current-buffer name
               (should-error (ponteggio-sessione-stop) :type 'user-error)
               (ponteggio-sessione-say "write a.txt"))
             (should (equal (funcall is '(waiting "Write")) t))
             (with-current-buffer name (ponteggio-sessione-stop))
             (should (equal (funcall is '(idle)) t))
             (should (equal (funcall text) (concat given "\n~ the session has ended\n" denied asked
                                                   "  ! no\n" "  # you stopped the turn\n")))
             ;; Leave for always: the agent is given its option for it.
             (with-current-buffer name (ponteggio-sessione-say "write a.txt"))
             (should (equal (funcall is '(waiting "Write")) t))
             (with-current-buffer name (ponteggio-test--answer 'always))
             (should (equal (funcall is '(idle)) t))
             (should (string-suffix-p (concat asked "  = yes, always\n" "  + a.txt\n" "  = written\n"
                                              "\nI wrote it.\n")
                                      (funcall text)))
             ;; The process ends while it asks: nothing is asked any more.
             (with-current-buffer name (ponteggio-sessione-say "write a.txt"))
             (should (equal (funcall is '(waiting "Write")) t))
             (delete-process (get-buffer-process name))
             (should (equal (funcall is '(gone)) t))
             (with-current-buffer name
               (should-error (ponteggio-test--answer t) :type 'user-error))
             ;; An agent that cannot start: one reads that it ended.
             (let ((ponteggio-agents (funcall stand-in "fail")))
               (with-current-buffer name (ponteggio-garzone-again))
               (should (equal (ponteggio-test--until
                               (lambda () (and (string-search "  # Agent process ended"
                                                              (funcall text))
                                               (equal (funcall state) '(gone)))))
                              t))))))
      (when-let* ((buffer (get-buffer name)))
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(defvar ponteggio-test--asked nil
  "What a session asked of the stand-in channel, the last first.")

(cl-defmethod ponteggio-canale-tells ((_channel (head stand-in))) '(ready said ask answered done))

(cl-defmethod ponteggio-canale-run ((_channel (head stand-in)) buffer)
  (setq ponteggio-test--asked (list 'run))
  (ponteggio-sessione-event buffer (mestiere-told-ready "s-1" nil)))

(cl-defmethod ponteggio-canale-say ((_channel (head stand-in)) buffer text)
  (setq ponteggio-test--asked (cons (list 'say text) ponteggio-test--asked))
  (ponteggio-sessione-event buffer (mestiere-told-said text))
  (ponteggio-sessione-event buffer (mestiere-told-ask 7 "Bash" nil)))

(cl-defmethod ponteggio-canale-answer ((_channel (head stand-in)) buffer ask yes)
  (setq ponteggio-test--asked (cons (list 'answer (nth 1 ask) yes) ponteggio-test--asked))
  (ponteggio-sessione-event buffer (mestiere-told-answered (nth 1 ask) yes)))

(cl-defmethod ponteggio-canale-stop ((_channel (head stand-in)) buffer)
  (setq ponteggio-test--asked (cons 'stop ponteggio-test--asked))
  (ponteggio-sessione-event buffer (mestiere-told-done t)))

(ert-deftest ponteggio-sessione-knows-no-channel ()
  "A channel made here, of methods only, is opened, told, answered and stopped.
What holds for every channel is said by the session, and does not reach it."
  (let* ((ponteggio-test--asked nil)
         (ponteggio-agents (list (cons 'other (ponteggio-agent nil nil nil '(stand-in)))))
         (buffer (ponteggio-sessione-start temporary-file-directory 'other)))
    (unwind-protect
        (with-current-buffer buffer
          (should (equal (ponteggio-sessione-tells ponteggio-buffer-what)
                         '(ready said ask answered done)))
          (should-error (ponteggio-sessione-stop) :type 'user-error)
          (should-error (ponteggio-test--answer t) :type 'user-error)
          (should-error (ponteggio-sessione-say " ") :type 'user-error)
          (should-error (ponteggio-sessione-set-mode "plan") :type 'user-error)
          (ponteggio-sessione-say "hello")
          (should (equal ponteggio-buffer-state (mestiere-state-waiting "Bash")))
          (should-error (ponteggio-sessione-say "again") :type 'user-error)
          (ponteggio-test--answer t)
          (should (equal ponteggio-buffer-state (mestiere-state-working)))
          (ponteggio-sessione-stop)
          (should (equal ponteggio-buffer-state (mestiere-state-idle)))
          (should (equal (reverse ponteggio-test--asked)
                         '(run (say "hello") (answer 7 t) stop))))
      (kill-buffer buffer))))

(ert-deftest ponteggio-sessione-wants-an-agent-that-has-sessions ()
  (let ((ponteggio-agents (list (cons 'mute (ponteggio-agent '("true") #'list ponteggio-event-codec)))))
    (should-error (ponteggio-sessione-open "nobody" (ponteggio-garzone-new 'mute "/tmp/" '(text nil)))
                  :type 'user-error)
    (should-error (ponteggio-sessione-open "nobody" (ponteggio-garzone-new 'nobody "/tmp/" '(text nil)))
                  :type 'user-error)
    (should (equal (get-buffer "nobody") nil))))

;;;; The tools an agent is given

(ert-deftest ponteggio-strumenti-do-not-go-to-another-machine ()
  "A directory that Tramp would go to is none: nobody was asked, and it is not looked at."
  (let ((project--list nil))
    (cl-letf (((symbol-function 'tramp-maybe-open-connection)
               (lambda (&rest _) (ert-fail "It went there"))))
      (seq-do (lambda (where) (should-not (ponteggio-strumenti--directory where)))
              '("/ssh:nowhere.invalid:/x" "/ssh:nowhere.invalid:~/x" "/sudo::/root"
                "/../ssh:nowhere.invalid:/x")))))

(ert-deftest ponteggio-strumenti-know-a-project-by-name-or-root ()
  (let ((roots '("/work/api/" "~/web/")))
    (should (equal (ponteggio-strumenti-root "api" roots) "/work/api/"))
    (should (equal (ponteggio-strumenti-root "/work/api" roots) "/work/api/"))
    (should (equal (ponteggio-strumenti-root "~/web" roots) "~/web/"))
    (should (equal (ponteggio-strumenti-root "work/api" roots) nil))
    (should (equal (ponteggio-strumenti-root "nobody" roots) nil))))

(ert-deftest ponteggio-strumenti-want-emacs-to-be-a-server ()
  (let ((server-process nil))
    (should (equal (ponteggio-strumenti-servers) []))))

(defun ponteggio-test--mcp (servers thunk)
  "Run the script of the one server of SERVERS as an agent does, and call THUNK.
THUNK is given TOOLS, the names of the tools served, and CALL: (CALL TOOL
ARGUMENTS) calls TOOL and gives the text it answers.  The script is ended after."
  (pcase-let* ((`[((name . "ponteggio") (command . ,command) (args . ,args)
                   (env . [((name . "PATH") (value . ,path))]))]
                servers)
               (output "")
               (process-environment (cons (concat "PATH=" path) process-environment))
               (script (make-process
                        :name "mcp" :connection-type 'pipe :noquery t
                        :command (append (list "bash" command) args nil)
                        :filter (lambda (_ chunk) (setq output (concat output chunk)))))
               (count 0)
               (send (lambda (method params)
                       (setq count (1+ count))
                       (process-send-string
                        script (concat (json-serialize `((jsonrpc . "2.0") (id . ,count)
                                                         (method . ,method) (params . ,params)))
                                       "\n"))
                       (ponteggio-test--until
                        (lambda () (string-search (format "\"id\":%d" count) output)))
                       (alist-get 'result
                                  (json-parse-string (car (last (split-string output "\n" t)))
                                                     :object-type 'alist)))))
    (unwind-protect
        (progn
          (funcall send "initialize" '((protocolVersion . "2025-06-18") (capabilities)
                                       (clientInfo (name . "t") (version . "0"))))
          (funcall thunk
                   (seq-map (lambda (tool) (alist-get 'name tool))
                            (alist-get 'tools (funcall send "tools/list" '())))
                   (lambda (tool arguments)
                     (alist-get 'text (aref (alist-get 'content
                                                       (funcall send "tools/call"
                                                                `((name . ,tool)
                                                                  (arguments . ,arguments))))
                                            0)))))
      (delete-process script))))

(ert-deftest ponteggio-sessione-opened-in-a-mode-is-in-it ()
  "A session opened in a mode is in that mode, told something first or not."
  (let* ((root (file-name-as-directory (make-temp-file "proj" t)))
         (ponteggio-agents
          (list (cons 'stand-in
                      (ponteggio-agent
                       '("true") #'ponteggio-agent-plain-launch nil
                       (ponteggio-session
                        (list "sh" (expand-file-name "test/sessione/agent.sh" ponteggio-test--root))
                        '(ready mode said reply use result note ask answered done end change))))))
         (buffer (ponteggio-sessione-start root 'stand-in nil "default")))
    (unwind-protect
        (should (equal (ponteggio-test--until
                        (lambda () (equal (ponteggio-known 'mode buffer)
                                          "default")))
                       t))
      (set-process-query-on-exit-flag (get-buffer-process buffer) nil)
      (kill-buffer buffer)
      (delete-directory root t))))

(ert-deftest ponteggio-strumenti-are-served-as-an-agent-calls-them ()
  "The script the agent runs, with what a session gives it: one's own gestures, and no more.
The projects; an agent opened in one and told what to do, shown nowhere, which
then tells the user itself that it waits; and told more, as one writes to it.
Through them an agent is let do no more than it is: what it opens is its agent,
in its mode before it is told anything; it tells only an agent as it is, and
never a terminal, which would run what it is sent."
  (skip-unless (ponteggio-test--frame))
  (let* ((root (file-name-as-directory (make-temp-file "proj" t)))
         (name (ponteggio-space-name root))
         (project--list (list (list root)))
         (ponteggio-agents
          (list (cons 'stand-in
                      (ponteggio-agent
                       '("true") #'ponteggio-agent-plain-launch nil
                       (ponteggio-session
                        (list "sh" (expand-file-name "test/sessione/agent.sh" ponteggio-test--root))
                        '(ready mode said reply use result note ask answered done end change))))
                (cons 'shell (ponteggio-agent '("sh") #'ponteggio-agent-plain-launch nil))))
         (ponteggio-garzone-agent 'shell)
         (agent (format "stand-in: %s" name))
         (terminal (format "shell: %s" name))
         (parent (generate-new-buffer " parent"))
         (opened nil)
         (mode (lambda (buffer) (ponteggio-known 'mode (get-buffer buffer))))
         (id (lambda (buffer) (ponteggio-garzone-id (get-buffer buffer))))
         (text (lambda (buffer) (with-current-buffer buffer (buffer-string)))))
    ;; Who calls the tools: a session of the stand-in, in its mode default.
    (with-current-buffer parent
      (ponteggio-sessione-mode)
      (setq-local ponteggio-buffer-what (ponteggio-garzone-new 'stand-in root '(text "s-0")))
      (setq-local ponteggio-acp-key "ponteggio-test-tools")
      (setq-local ponteggio-buffer-known '((mode . "default"))))
    (should
     (ponteggio-test--with-server
      (lambda ()
        (unwind-protect
            (ponteggio-test--on-frame
             '("file")
             (lambda ()
               (switch-to-buffer "file")
               (ponteggio-test--mcp
                (ponteggio-acp--servers parent)
                (lambda (tools call)
                  (should (equal tools '("projects" "open-agent" "tell" "goals" "goal-reached")))
                  (should (equal (funcall call "projects" nil) (format "%s %s" name root)))
                  ;; Opened in a project and told: shown nowhere, the user's windows stay.
                  (let ((answer (funcall call "open-agent"
                                         `((where . ,name) (message . "write a.txt")))))
                    (should (string-prefix-p (format "%s is open in %s" agent root) answer))
                    ;; It is told by the id that is given here.
                    (should (string-suffix-p (concat "Its id: " (funcall id agent)) answer)))
                  (setq opened (list agent))
                  (should (equal (ponteggio-test--windows) '("file")))
                  ;; It was told: it works, and asks leave; it waits for the user, not for the
                  ;; agent that opened it.
                  (should (equal (ponteggio-test--until
                                  (lambda () (equal (buffer-local-value 'ponteggio-buffer-state
                                                                        (get-buffer agent))
                                                    '(waiting "Write"))))
                                 t))
                  ;; Its agent began in auto: it was put in the mode of who opened it, and
                  ;; only then told.
                  (should (equal (funcall mode agent) "default"))
                  (should (string-search "  # the mode is auto\n  # the mode is default\n\n> write a.txt"
                                         (funcall text agent)))
                  ;; Told more while it is in a turn: what one is told, it is told.
                  (should (string-search "The agent is in a turn"
                                         (funcall call "tell" `((agent . ,(funcall id agent))
                                                                (message . "more")))))
                  ;; A terminal is not told: it would run what it is sent, and nobody asks.
                  (with-current-buffer "file" (setq-local default-directory root))
                  (ponteggio-terminal root)
                  (switch-to-buffer "file")
                  (should (string-search "a terminal is none"
                                         (funcall call "tell" `((agent . ,(funcall id terminal))
                                                                (message . "echo hi > out")))))
                  (sleep-for 0.2)
                  (should-not (file-exists-p (expand-file-name "out" root)))
                  ;; Who opens is in a mode its agent cannot be in: it opens, and is not told.
                  (with-current-buffer parent (setq-local ponteggio-buffer-known '((mode . "plan"))))
                  (let ((other (car (split-string (funcall call "open-agent"
                                                           `((where . ,name) (message . "write a.txt")))
                                                  " is open"))))
                    (setq opened (cons other opened))
                    (should (equal (ponteggio-test--until
                                    (lambda () (and (string-search "No such mode" (funcall text other)) t)))
                                   t))
                    (should (equal (funcall mode other) "auto"))
                    (should-not (string-search "> write" (funcall text other))))
                  ;; The agent takes another mode than the one asked: it is that, and not told.
                  (with-current-buffer parent (setq-local ponteggio-buffer-known '((mode . "edits"))))
                  (let ((other (car (split-string (funcall call "open-agent"
                                                           `((where . ,name) (message . "write a.txt")))
                                                  " is open"))))
                    (setq opened (cons other opened))
                    (should (equal (ponteggio-test--until
                                    (lambda () (and (string-search "took default, not edits"
                                                                   (funcall text other))
                                                    t)))
                                   t))
                    (should (equal (funcall mode other) "default"))
                    (should-not (string-search "> write" (funcall text other))))
                  ;; Nor does it tell one that is in another mode than it is.
                  (should (string-search "in another mode"
                                         (funcall call "tell" `((agent . ,(funcall id agent))
                                                                (message . "more")))))
                  ;; Nowhere, and nobody: who asks is told who there is, and its id.
                  (should (string-search "No project or directory nowhere"
                                         (funcall call "open-agent"
                                                  '((where . "nowhere") (message . "x")))))
                  (with-current-buffer parent (setq-local ponteggio-buffer-known '((mode . "default"))))
                  (let ((answer (funcall call "tell" '((agent . "nobody") (message . "x")))))
                    (should (string-search "No agent has the id nobody" answer))
                    (should (string-search (format "%s, id %s" agent (funcall id agent)) answer))
                    (should-not (string-search (funcall id terminal) answer)))))))
          (seq-do (lambda (buffer)
                    (when (get-buffer buffer)
                      (when-let* ((process (get-buffer-process buffer)))
                        (set-process-query-on-exit-flag process nil))
                      (kill-buffer buffer)))
                  (append opened (list terminal parent)))
          (mcp-server-lib-unregister-server "ponteggio-test-tools")
          (delete-directory root t)))))))

(ert-deftest ponteggio-sessione-goals-are-yours-and-the-agent-reaches-them ()
  "Goals set in a session; the agent reads them, and says one reached, with its tools."
  (let ((goals (lambda (events) (seq-reduce #'mestiere-goals-after events nil))))
    (should (equal (funcall goals '((goal "a") (said "x") (goal "b") (reached 2 "b") (reached 3 "c")))
                   '(("a") ("b" . t))))
    ;; Two of the same text: the one that is said is.
    (should (equal (funcall goals '((goal "a") (goal "a") (reached 2 "a") (reached 2 "a")))
                   '(("a") ("a" . t))))
    (should (equal (ponteggio-sessione-goals-line '(("a" . t) ("b"))) "Goals: [x] a · [ ] b"))
    (should (equal (ponteggio-sessione-goals-line nil) nil)))
  (with-temp-buffer
    (ponteggio-sessione-mode)
    (setq-local ponteggio-buffer-what (ponteggio-garzone-new 'claude "/w/" '(text nil)))
    (setq-local ponteggio-acp-key "ponteggio-test-goals")
    (should-error (ponteggio-sessione-goal " ") :type 'user-error)
    (ponteggio-sessione-goal "the tests pass")
    (ponteggio-sessione-goal "the docs say so")
    (should (equal header-line-format "Goals: [ ] the tests pass · [ ] the docs say so"))
    (should
     (ponteggio-test--with-server
      (lambda ()
        (unwind-protect
            (ponteggio-test--mcp
             (ponteggio-acp--servers (current-buffer))
             (lambda (tools call)
               (should (equal tools '("projects" "open-agent" "tell" "goals" "goal-reached")))
               (should (equal (funcall call "goals" nil)
                              "1 [ ] the tests pass\n2 [ ] the docs say so"))
               (should (equal (funcall call "goal-reached" '((number . "2")))
                              "Goal 2 is reached: the docs say so"))
               (should (string-search "No goal 3" (funcall call "goal-reached" '((number . "3")))))
               (should (string-search "No goal 2.0" (funcall call "goal-reached" '((number . 2.0)))))
               (should (equal (funcall call "goals" nil)
                              "1 [ ] the tests pass\n2 [x] the docs say so"))))
          (mcp-server-lib-unregister-server "ponteggio-test-goals")))))
    (should (equal header-line-format "Goals: [ ] the tests pass · [x] the docs say so"))
    (should (equal (buffer-string)
                   (concat "\n[goal] the tests pass\n" "\n[goal] the docs say so\n"
                           "  = goal reached: the docs say so\n")))))

;;;; The good parts

(ert-deftest ponteggio-keeps-to-the-good-parts ()
  "Ponteggio is written in the subset of Emacs Lisp of Sinopia's tools/good-parts.el.
The check is Sinopia's, and is loaded from there: without it this is skipped."
  (skip-unless (fboundp 'sinopia-good-parts-check-file))
  (should (equal (seq-mapcat #'sinopia-good-parts-check-file
                             (directory-files (expand-file-name "lisp" ponteggio-test--root)
                                              t "\\.el\\'"))
                 nil)))

;;;; Ponteggio's own harness

(ert-deftest ponteggio-harness-asks-the-model-in-its-language ()
  (pcase-let* ((model (nth 4 (ponteggio-model "http://localhost:9/v1/" "qwen"
                                              ponteggio-harness-lettore)))
               (`(,url ,headers ,body)
                (mestiere-harness-request model '(((role . "user") (content . "è?"))) nil))
               (sent (json-parse-string (decode-coding-string body 'utf-8) :object-type 'alist
                                        :array-type 'list :false-object nil)))
    (should (equal url "http://localhost:9/v1/chat/completions"))
    (should (equal headers '(("Content-Type" . "application/json"))))
    (should (equal (alist-get 'model sent) "qwen"))
    (should (equal (alist-get 'stream sent) nil))
    (should (equal (alist-get 'messages sent) '(((role . "user") (content . "è?")))))
    (should (equal (seq-map (lambda (tool) (alist-get 'name (alist-get 'function tool)))
                            (alist-get 'tools sent))
                   '("read_file" "list_files" "search")))
    ;; The key, when there is one, goes in a header, and is not printed until it is sent.
    (let ((headers (cadr (mestiere-harness-request model nil (sinopia-secret "host" "k3y")))))
      (should-not (string-search "k3y" (format "%S" headers)))
      (should (equal (mestiere-harness--open headers)
                     '(("Content-Type" . "application/json")
                       ("Authorization" . "Bearer k3y")))))))

(ert-deftest ponteggio-harness-reads-what-the-model-answers ()
  (should (equal (mestiere-harness-read
                  '((choices ((message (role . "assistant") (content . " Here. ")
                                       (reasoning . "I think"))))))
                 (sinopia-ok (list (list (mestiere-told-reply "Here.")) nil
                                   '((role . "assistant") (content . " Here. "))))))
  (pcase-let ((`(ok (,events ,calls ,message))
               (mestiere-harness-read
                '((choices ((message (role . "assistant") (content . "")
                                     (tool_calls ((id . "c1") (index . 0) (type . "function")
                                                         (function (name . "read_file")
                                                            (arguments . "{\"path\":\"a\"}")))))))))))
    (should (equal events (list (mestiere-told-use "read_file" "{\"path\":\"a\"}"))))
    (should (equal calls '(("c1" "read_file" "{\"path\":\"a\"}"))))
    (should (equal (alist-get 'tool_calls message)
                   [((id . "c1") (type . "function")
                     (function (name . "read_file") (arguments . "{\"path\":\"a\"}")))])))
  (should (equal (car (mestiere-harness-read '((error (message . "no such model")))))
                 'err)))

(ert-deftest ponteggio-harness-a-model-has-only-its-tools-and-its-folder ()
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (outside (make-temp-file "fuori"))
         (plan (lambda (name arguments)
                 (mestiere-harness-plan ponteggio-harness-lettore (list "c" name arguments)
                                        folder))))
    (unwind-protect
        (progn
          (make-symbolic-link outside (expand-file-name "link" folder))
          (should (equal (funcall plan "write_file" "{}")
                         (sinopia-err "You have no tool write_file.")))
          (should (eq (car (funcall plan "read_file" "not json")) 'err))
          (should (eq (car (funcall plan "read_file" "[1]")) 'err))
          (should (eq (car (funcall plan "read_file" "{\"path\":\"../x\"}")) 'err))
          (should (eq (car (funcall plan "read_file" "{\"path\":\"/etc/passwd\"}")) 'err))
          (should (eq (car (funcall plan "read_file" "{\"path\":\"link\"}")) 'err))
          (should (eq (car (funcall plan "search" "{}")) 'err))
          (should (eq (car (funcall plan "read_file" "{\"path\":\"a\"}")) 'ok)))
      (delete-directory folder t)
      (delete-file outside))))

(ert-deftest ponteggio-harness-the-reader-reads-and-changes-nothing ()
  "Its tools read the folder; held to reading, their plans mean the same."
  (let ((folder (file-name-as-directory (make-temp-file "space" t))))
    (unwind-protect
        (let ((tell (lambda (name arguments)
                      (pcase-let ((`(ok ,plan) (mestiere-harness-plan
                                                ponteggio-harness-lettore
                                                (list "c" name arguments) folder)))
                        (should (equal (sinopia-effect-denote (sinopia-effect-reading plan))
                                       (sinopia-effect-denote plan)))
                        (let ((default-directory folder))
                          (car (sinopia-effect-perform plan)))))))
          (make-directory (expand-file-name "src" folder))
          (write-region "uno\ndue\n" nil (expand-file-name "src/a.txt" folder))
          (write-region "tre\n" nil (expand-file-name "b.txt" folder))
          (should (equal (funcall tell "read_file" "{\"path\":\"src/a.txt\"}") "uno\ndue\n"))
          (should (equal (funcall tell "read_file" "{\"path\":\"c.txt\"}") "No file c.txt."))
          (when (executable-find "rg")
            (should (equal (funcall tell "list_files" "{}") "b.txt\nsrc/a.txt\n"))
            (should (equal (funcall tell "search" "{\"pattern\":\"du\"}") "src/a.txt:2:due\n"))
            (should (equal (funcall tell "search" "{\"pattern\":\"zz\"}") "Nothing found."))))
      (delete-directory folder t))))

(defun ponteggio-test--model (answers)
  "A stand-in of a model at a port of this machine, which gives ANSWERS in order.
The answer is (PORT . HEARD): HEARD gives what it was sent, each parsed, in order.
It speaks HTTP as little as a client of `url' needs."
  (let* ((heard (generate-new-buffer " heard"))
         (server
          (make-network-process
           :name "stand-in model" :server t :host 'local :service t :noquery t
           :coding 'binary
           :filter
           (lambda (connection chunk)
             (let ((got (concat (or (process-get connection 'got) "") chunk)))
               (process-put connection 'got got)
               (when-let* ((end (string-search "\r\n\r\n" got))
                           (length (and (string-match "Content-Length: \\([0-9]+\\)" got)
                                        (string-to-number (match-string 1 got))))
                           ((>= (- (length got) end 4) length)))
                 (let* ((sent (json-parse-string
                               (decode-coding-string (substring got (+ end 4)) 'utf-8)
                               :object-type 'alist :array-type 'list :false-object nil))
                        (count (with-current-buffer heard
                                 (setq-local ponteggio-test--heard
                                             (append (bound-and-true-p ponteggio-test--heard)
                                                     (list sent)))
                                 (length ponteggio-test--heard)))
                        (body (encode-coding-string
                               (json-serialize (or (nth (1- count) answers)
                                                   '((error (message . "no more")))))
                               'utf-8)))
                   (process-send-string
                    connection
                    (format "HTTP/1.1 200 OK\r\nContent-Type: application/json\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                            (length body) body))
                   (process-send-eof connection)))))))
         (port (process-contact server :service)))
    (process-put server 'heard heard)
    (cons port (lambda () (buffer-local-value 'ponteggio-test--heard heard)))))

(defvar ponteggio-test--heard)

(ert-deftest ponteggio-harness-a-turn-reads-and-answers ()
  "From what you say to the answer: the model calls a tool, is told, and answers."
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (call '((choices . [((message (role . "assistant") (content . "")
                                         (tool_calls . [((id . "c1") (type . "function")
                                                         (function (name . "read_file")
                                                                   (arguments . "{\"path\":\"README\"}")))])))])))
         (reply '((choices . [((message (role . "assistant") (content . "It says ciao.")))])))
         (model (ponteggio-test--model (list call reply)))
         (ponteggio-agents
          (list (cons 'qwen (ponteggio-model (format "http://127.0.0.1:%d/v1" (car model))
                                             "qwen" ponteggio-harness-lettore))))
         (buffer nil))
    (unwind-protect
        (progn
          (write-region "ciao\n" nil (expand-file-name "README" folder))
          (write-region "Be kind.\n" nil (expand-file-name "AGENTS.md" folder))
          (should-error (ponteggio-garzone folder 'qwen) :type 'user-error)
          (setq buffer (ponteggio-sessione-start folder 'qwen))
          (should (equal (ponteggio-sessione-tells (buffer-local-value 'ponteggio-buffer-what buffer))
                         '(ready said reply use result note ask answered done)))
          (with-current-buffer buffer (ponteggio-sessione-say "What does README say?"))
          (should (equal (buffer-local-value 'ponteggio-buffer-state buffer)
                         (mestiere-state-working)))
          (should (ponteggio-test--until
                   (lambda () (equal (buffer-local-value 'ponteggio-buffer-state buffer)
                                     (mestiere-state-idle)))))
          (let ((text (with-current-buffer buffer (buffer-string)))
                (heard (funcall (cdr model))))
            (should (string-search "> What does README say?" text))
            (should (string-search "[read_file] {\"path\":\"README\"}" text))
            (should (string-search "= ciao" text))
            (should (string-search "It says ciao." text))
            (should (= (length heard) 2))
            (should (string-search "Be kind." (alist-get 'content (car (alist-get 'messages
                                                                                 (car heard))))))
            ;; The second time the model hears its call and what the tool gave.
            (should (equal (seq-map (lambda (message) (alist-get 'role message))
                                    (alist-get 'messages (cadr heard)))
                           '("system" "user" "assistant" "tool")))
            (should (equal (alist-get 'content (car (last (alist-get 'messages (cadr heard)))))
                           "ciao\n"))
            ;; The conversation keeps the turn, and a new one goes on from it.
            (with-current-buffer buffer (ponteggio-sessione-say "Sure?"))
            (should (ponteggio-test--is buffer 'idle))
            (should (equal (seq-map (lambda (message) (alist-get 'role message))
                                    (alist-get 'messages (nth 2 (funcall (cdr model)))))
                           '("system" "user" "assistant" "tool" "assistant" "user")))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (seq-do #'delete-process (seq-filter (lambda (process)
                                            (string-prefix-p "stand-in model" (process-name process)))
                                          (process-list)))
      (delete-directory folder t))))

(ert-deftest ponteggio-harness-a-turn-can-be-stopped ()
  "A model that does not answer: the turn is stopped, and what comes later is dropped."
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (mute (make-network-process :name "mute model" :server t :host 'local :service t
                                     :noquery t :filter #'ignore))
         (ponteggio-agents
          (list (cons 'qwen (ponteggio-model (format "http://127.0.0.1:%d/v1"
                                                     (process-contact mute :service))
                                             "qwen" ponteggio-harness-lettore))))
         (buffer (ponteggio-sessione-start folder 'qwen)))
    (unwind-protect
        (with-current-buffer buffer
          (ponteggio-sessione-say "hello")
          (should-error (ponteggio-sessione-say "again") :type 'user-error)
          (ponteggio-sessione-stop)
          (should (equal ponteggio-buffer-state (mestiere-state-idle)))
          (should (string-search "# you stopped the turn" (buffer-string)))
          (should-error (ponteggio-sessione-stop) :type 'user-error))
      (kill-buffer buffer)
      (delete-process mute)
      (delete-directory folder t))))

(ert-deftest ponteggio-harness-closed-it-tells-nothing-more ()
  "A garzone closed as it calls its model does not say that the call has failed."
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (mute (make-network-process :name "mute model" :server t :host 'local :service t
                                     :noquery t :filter #'ignore))
         (ponteggio-agents
          (list (cons 'qwen (ponteggio-model (format "http://127.0.0.1:%d/v1"
                                                     (process-contact mute :service))
                                             "qwen" ponteggio-harness-lettore))))
         (buffer (ponteggio-sessione-start folder 'qwen))
         (told (generate-new-buffer " told"))
         (listen (lambda (_buffer event)
                   (with-current-buffer told (insert (format "%S " (car event)))))))
    (unwind-protect
        (progn
          (advice-add 'ponteggio-sessione-event :before listen)
          (with-current-buffer buffer (ponteggio-sessione-say "hello"))
          (kill-buffer buffer)
          (should (equal (with-current-buffer told (buffer-string)) "said ")))
      (advice-remove 'ponteggio-sessione-event listen)
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (kill-buffer told)
      (delete-process mute)
      (delete-directory folder t))))

(ert-deftest ponteggio-harness-a-call-that-cannot-be-made-ends-the-turn ()
  "A model whose address is none: the garzone says so, and does not work for ever."
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (ponteggio-agents (list (cons 'qwen (ponteggio-model "nowhere" "qwen" ponteggio-harness-lettore))))
         (buffer (ponteggio-sessione-start folder 'qwen)))
    (unwind-protect
        (with-current-buffer buffer
          (ponteggio-sessione-say "hello")
          (should (equal ponteggio-buffer-state (mestiere-state-idle)))
          (should (string-search "# it could not be done: " (buffer-string))))
      (kill-buffer buffer)
      (delete-directory folder t))))

(ert-deftest ponteggio-harness-always-is-for-every-write-or-one-program ()
  (let ((always (lambda (effect)
                  (mestiere-harness-always-of (mestiere-harness-question effect)))))
    (should (equal (funcall always (sinopia-effect-write "/a b/c" "x")) "write"))
    (should (equal (funcall always (sinopia-effect-run '("make" "test") #'ignore)) "run make"))
    (should (equal (funcall always (sinopia-effect-live '("my prog" "x") #'ignore)) "run \"my prog\""))
    (should (equal (funcall always (sinopia-effect-write "/a\"b" "x")) "write"))
    ;; A program that runs what it is told has leave for that command, not for any.
    (should (equal (funcall always (sinopia-effect-run '("/bin/sh" "-c" "ls") #'ignore))
                   "run /bin/sh -c ls"))
    (should (equal (funcall always (sinopia-effect-run '("python3.13" "a.py") #'ignore))
                   "run python3.13 a.py"))
    (should (equal (mestiere-harness-question (sinopia-effect-run '("rm" "a b") #'ignore))
                   "run rm \"a b\""))))

(ert-deftest ponteggio-harness-edits-a-text-that-is-there-once ()
  (should (equal (mestiere-harness-edit "a b a" "b" "c") (sinopia-ok "a c a")))
  (should (eq (car (mestiere-harness-edit "a b a" "a" "c")) 'err))
  (should (eq (car (mestiere-harness-edit "a b a" "z" "c")) 'err))
  (should (eq (car (mestiere-harness-edit "a b a" "" "c")) 'err)))

(ert-deftest ponteggio-harness-the-worker-writes-edits-and-runs ()
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (plan (lambda (name arguments)
                 (pcase-let ((`(ok ,plan) (mestiere-harness-plan ponteggio-harness-operaio
                                                                 (list "c" name arguments) folder)))
                   plan)))
         (file (lambda (name) (expand-file-name name (file-truename folder)))))
    (unwind-protect
        (progn
          (should (equal (sinopia-effect-denote
                          (mestiere-harness-guard
                           (funcall plan "write_file" "{\"path\":\"a\",\"content\":\"uno\"}") nil)
                          (list :commands (list (cons (list "test" "-d" (file-name-directory (funcall file "a")))
                                                      '(ok "")))
                                :person '("y")))
                         (list "Written a." (format "write %s\n" (funcall file "a")) 0
                               (list (cons (funcall file "a") "uno")))))
          ;; A folder that is not there is made, and that is asked too.
          (should (equal (nth 1 (sinopia-effect-denote
                                 (mestiere-harness-guard
                                  (funcall plan "write_file" "{\"path\":\"d/a\",\"content\":\"\"}") nil)
                                 (list :commands (list (cons (list "mkdir" "-p" (funcall file "d/"))
                                                             '(ok "")))
                                       :person '("y" "y"))))
                         (format "run mkdir -p %s\nwrite %s\n" (funcall file "d/") (funcall file "d/a"))))
          (should (equal (nth 3 (sinopia-effect-denote
                                 (mestiere-harness-guard
                                  (funcall plan "edit_file" "{\"path\":\"a\",\"old\":\"n\",\"new\":\"N\"}")
                                  '("write"))
                                 (list :files (list (cons (funcall file "a") "uno")))))
                         (list (cons (funcall file "a") "uNo"))))
          (should (equal (car (sinopia-effect-denote
                               (funcall plan "run" "{\"command\":[\"make\",\"test\"]}")
                               '(:commands ((("make" "test") . (ok "fine\n"))))))
                         "fine\n"))
          ;; One string is split into words, without a shell.
          (should (equal (car (sinopia-effect-denote
                               (funcall plan "run" "{\"command\":\"echo \\\"a b\\\" $HOME\"}")
                               '(:commands ((("echo" "a b" "$HOME") . (ok "a b $HOME\n"))))))
                         "a b $HOME\n"))
          (should (eq (car (mestiere-harness-plan ponteggio-harness-operaio
                                                  '("c" "run" "{\"command\":[1]}") folder))
                      'err))
          (should (eq (car (mestiere-harness-plan ponteggio-harness-lettore
                                                  '("c" "run" "{\"command\":[\"make\"]}") folder))
                      'err)))
      (delete-directory folder t))))

(ert-deftest ponteggio-harness-a-turn-asks-and-is-answered ()
  "The model writes and runs: the first is allowed, the second denied, and it is told."
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (calls (lambda (id name arguments)
                  `((choices . [((message (role . "assistant") (content . "")
                                          (tool_calls . [((id . ,id) (type . "function")
                                                          (function (name . ,name)
                                                                    (arguments . ,arguments)))])))]))))
         (model (ponteggio-test--model
                 (list (funcall calls "c1" "write_file" "{\"path\":\"a.txt\",\"content\":\"ciao\"}")
                       (funcall calls "c2" "run" "{\"command\":[\"rm\",\"a.txt\"]}")
                       '((choices . [((message (role . "assistant") (content . "Done.")))])))))
         (ponteggio-agents
          (list (cons 'qwen (ponteggio-model (format "http://127.0.0.1:%d/v1" (car model))
                                             "qwen" ponteggio-harness-operaio))))
         (buffer (ponteggio-sessione-start folder 'qwen))
         (state (lambda () (buffer-local-value 'ponteggio-buffer-state buffer))))
    (unwind-protect
        (with-current-buffer buffer
          (ponteggio-sessione-say "write a.txt, then remove it")
          (should (ponteggio-test--until (lambda () (eq (car (funcall state)) 'waiting))))
          (should (string-prefix-p "write " (cadr (funcall state))))
          (should-not (file-exists-p (expand-file-name "a.txt" folder)))
          (ponteggio-test--answer t)
          (should (ponteggio-test--until
                   (lambda () (and (eq (car (funcall state)) 'waiting)
                                   (string-prefix-p "run rm" (cadr (funcall state)))))))
          (should (equal (with-temp-buffer (insert-file-contents (expand-file-name "a.txt" folder))
                                           (buffer-string))
                         "ciao"))
          (ponteggio-test--answer nil)
          (should (ponteggio-test--until (lambda () (equal (funcall state) (mestiere-state-idle)))))
          (should (file-exists-p (expand-file-name "a.txt" folder)))
          (should (string-search "Done." (buffer-string)))
          (should (string-search "? run rm a.txt asks leave: r shows it, to answer" (buffer-string)))
          (should (equal (alist-get 'content (car (last (alist-get 'messages
                                                                    (car (last (funcall (cdr model))))))))
                         "The user said no to: run rm a.txt\n")))
      (kill-buffer buffer)
      (seq-do #'delete-process (seq-filter (lambda (process)
                                            (string-prefix-p "stand-in model" (process-name process)))
                                          (process-list)))
      (delete-directory folder t))))

(defun ponteggio-test--with-worker (answers test)
  "Call TEST with a worker told something, its folder and what its model heard.
Its model gives ANSWERS: each the calls it makes, (NAME . ARGUMENTS), or a text."
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (model (ponteggio-test--model
                 (seq-map
                  (lambda (answer)
                    `((choices . [((message
                                    (role . "assistant")
                                    (content . ,(if (stringp answer) answer ""))
                                    ,@(and (consp answer)
                                           `((tool_calls
                                              . ,(vconcat
                                                  (seq-map (pcase-lambda (`(,name . ,arguments))
                                                             `((id . "c") (type . "function")
                                                               (function (name . ,name)
                                                                         (arguments . ,arguments))))
                                                           answer)))))))])))
                  answers)))
         (ponteggio-agents
          (list (cons 'qwen (ponteggio-model (format "http://127.0.0.1:%d/v1" (car model))
                                             "qwen" ponteggio-harness-operaio))))
         (buffer (ponteggio-sessione-start folder 'qwen)))
    (unwind-protect
        (progn
          (with-current-buffer buffer (ponteggio-sessione-say "work"))
          (funcall test buffer folder (cdr model)))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (seq-do #'delete-process (seq-filter (lambda (process)
                                            (string-prefix-p "stand-in model" (process-name process)))
                                          (process-list)))
      (delete-directory folder t))))

(defun ponteggio-test--is (buffer tag)
  "Wait until the garzone in BUFFER is in the state TAG; nil if it never is."
  (ponteggio-test--until
   (lambda () (eq (car (buffer-local-value 'ponteggio-buffer-state buffer)) tag))))

(ert-deftest ponteggio-harness-always-is-asked-once ()
  "What is said always to is asked no more, in the next turn too.
And an answer to what is asked no more is refused."
  (ponteggio-test--with-worker
   '((("write_file" . "{\"path\":\"a\",\"content\":\"x\"}"))
     "Done."
     (("write_file" . "{\"path\":\"b\",\"content\":\"y\"}"))
     "Done.")
   (lambda (buffer folder _heard)
     (should (ponteggio-test--is buffer 'waiting))
     (let ((ask (assq 'ask (buffer-local-value 'ponteggio-buffer-pending buffer))))
       (should (equal (ponteggio-sessione-option (nth 3 ask) 'always) "a"))
       (with-current-buffer buffer
         (ponteggio-test--answer 'always)
         (should (ponteggio-test--is buffer 'idle))
         (ponteggio-sessione-say "more")
         (should (ponteggio-test--is buffer 'idle))
         (should-error (ponteggio-canale-answer (ponteggio-sessione-channel ponteggio-buffer-what)
                                                buffer ask t)
                       :type 'user-error)))
     (should (file-exists-p (expand-file-name "b" folder))))))

(ert-deftest ponteggio-harness-a-turn-outlives-a-bad-call ()
  "Arguments that cannot be used are told to the model, and the turn goes on."
  (ponteggio-test--with-worker
   '((("run" . "{\"command\":\"echo \\\"ciao\"}"))
     (("read_file" . "{\"path\":5}"))
     (("write_file" . "{\"path\":\".\",\"content\":\"x\"}"))
     (("write_file" . "{\"path\":\"a\\\"b\",\"content\":\"x\"}"))
     "Done.")
   (lambda (buffer folder heard)
     (should (ponteggio-test--is buffer 'waiting))
     (with-current-buffer buffer (ponteggio-test--answer t))
     (should (ponteggio-test--is buffer 'idle))
     (should (file-exists-p (expand-file-name "a\"b" folder)))
     (let ((told (seq-keep (lambda (message) (and (equal (alist-get 'role message) "tool")
                                                  (alist-get 'content message)))
                           (alist-get 'messages (car (last (funcall heard)))))))
       (should (equal (length told) 4))
       (should (string-prefix-p "run cannot be done so: " (nth 0 told)))
       (should (string-prefix-p "read_file cannot be done so: " (nth 1 told)))
       (should (equal (nth 2 told) "write_file cannot be done so: . cannot be written"))))))

(ert-deftest ponteggio-harness-a-step-that-fails-ends-the-turn ()
  "An answer that is not as it should be ends the turn, and it is said."
  (ponteggio-test--with-worker
   '((("read_file" . ((path . "a")))))
   (lambda (buffer _folder _heard)
     (should (ponteggio-test--is buffer 'idle))
     (should (string-search "# it could not be done: "
                            (with-current-buffer buffer (buffer-string)))))))

(ert-deftest ponteggio-harness-a-command-ends-with-its-turn ()
  "Stopped, or its buffer closed, a garzone leaves no command that runs.
Also one that comes after a reading, which is over as soon as it begins."
  (seq-do
   (lambda (end)
     (ponteggio-test--with-worker
      '((("read_file" . "{\"path\":\"none\"}")
         ("run" . "{\"command\":[\"sleep\",\"61\"]}")))
      (lambda (buffer _folder _heard)
        (let ((runs (lambda () (seq-find (lambda (process) (equal (process-command process)
                                                                  '("sleep" "61")))
                                         (process-list)))))
          (should (ponteggio-test--is buffer 'waiting))
          (with-current-buffer buffer (ponteggio-test--answer t))
          (should (funcall runs))
          (with-current-buffer buffer (funcall end))
          (should-not (funcall runs))))))
   (list #'ponteggio-sessione-stop #'kill-buffer)))

(ert-deftest ponteggio-harness-the-foreman-opens-tells-and-reaches ()
  "The foreman opens a worker, may tell only it, and says the goal reached."
  (let* ((folder (file-name-as-directory (make-temp-file "space" t)))
         (calls (lambda (name arguments)
                  `((choices . [((message (role . "assistant") (content . "")
                                          (tool_calls . [((id . ,name) (type . "function")
                                                          (function (name . ,name)
                                                                    (arguments . ,arguments)))])))]))))
         (done '((choices . [((message (role . "assistant") (content . "Done.")))])))
         (worker (ponteggio-test--model (list done done)))
         (boss (ponteggio-test--model
                (list (funcall calls "open_agent"
                               (json-serialize `((where . ,folder) (message . "write a.txt")
                                                 (agent . "worker"))))
                      (funcall calls "open_agent" (json-serialize `((where . ,folder) (agent . "nobody"))))
                      (funcall calls "tell" "{\"agent\":\"someone\",\"message\":\"x\"}")
                      (funcall calls "goal_reached" "{\"number\":\"1\"}")
                      done)))
         (model (lambda (port harness)
                  (ponteggio-model (format "http://127.0.0.1:%d/v1" port) "m" harness)))
         (ponteggio-agents (list (cons 'boss (funcall model (car boss) ponteggio-harness-capocantiere))
                                 (cons 'worker (funcall model (car worker) ponteggio-harness-operaio))))
         (buffer (ponteggio-sessione-start folder 'boss))
         (opened (format "worker: %s" (file-name-nondirectory (directory-file-name folder))))
         (id (lambda () (ponteggio-garzone-id (get-buffer opened))))
         (idle (lambda (buffer)
                 (ponteggio-test--until
                  (lambda () (equal (buffer-local-value 'ponteggio-buffer-state buffer)
                                    (mestiere-state-idle)))))))
    (unwind-protect
        (with-current-buffer buffer
          (ponteggio-sessione-goal "a.txt is there")
          (ponteggio-sessione-say "have a.txt written")
          (should (funcall idle buffer))
          (should (get-buffer opened))
          (should (funcall idle (get-buffer opened)))
          (should (equal (alist-get 'content (car (last (alist-get 'messages (car (funcall (cdr worker)))))))
                         "write a.txt"))
          (let ((told (seq-map (lambda (message) (alist-get 'content message))
                               (seq-filter (lambda (message) (equal (alist-get 'role message) "tool"))
                                           (alist-get 'messages (car (last (funcall (cdr boss)))))))))
            (should (string-prefix-p (concat opened " is open") (nth 0 told)))
            (should (string-suffix-p (concat "Its id: " (funcall id)) (nth 0 told)))
            (should (string-prefix-p "No agent nobody: there are boss, worker" (nth 1 told)))
            (should (equal (nth 2 told) (concat "You opened no agent whose id is someone: the user "
                                                "tells the others.  You may tell: " opened ", id "
                                                (funcall id))))
            (should (equal (nth 3 told) "Goal 1 is reached: a.txt is there")))
          (should (cdar (ponteggio-known 'goals)))
          ;; The one it opened it may tell.
          (should (equal (funcall (nth 4 (seq-find (lambda (tool) (equal (nth 1 tool) "tell"))
                                                   ponteggio-harness-tools-gestures))
                                  `((agent . ,(funcall id)) (message . "more")) folder)
                         (sinopia-ok (list (sinopia-effect-out (concat opened " is told"))))))
          (should (funcall idle (get-buffer opened))))
      (when (get-buffer opened) (kill-buffer opened))
      (kill-buffer buffer)
      (seq-do #'delete-process (seq-filter (lambda (process)
                                            (string-prefix-p "stand-in model" (process-name process)))
                                          (process-list)))
      (delete-directory folder t))))

(provide 'ponteggio-test)
;;; ponteggio-test.el ends here
