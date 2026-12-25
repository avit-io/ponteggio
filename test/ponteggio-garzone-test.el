;;; ponteggio-garzone-test.el --- Garzoni without agents, and what happens to them  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; The laws of who a garzone is are claims, in docs/design.org, « Il garzone »: here are the
;; garzoni they are tried on, real buffers, and other laws too.  What happens to the garzoni is generated: they are opened, in either channel, tell events,
;; are renamed, started again and closed.  No agent runs: a terminal here runs nothing, and
;; the source of the channel of text is made here, of methods only.  What the laws compare is
;; what one can see of the garzoni, a value.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)
(require 'sinopia-law)
(require 'ponteggio)

;;;; Garzoni without agents

(cl-defmethod ponteggio-canale-tells ((_channel (head quiet))) '(ready))

(cl-defmethod ponteggio-canale-run ((_channel (head quiet)) buffer)
  "Begin in BUFFER: ready at once, with the conversation it had, or a new one."
  (with-current-buffer buffer
    (ponteggio-state-begin buffer)
    (ponteggio-sessione-event buffer (mestiere-told-ready (or (ponteggio-conversation (current-buffer)) "s-1")
                                                          nil))))

(defvar ponteggio-garzone-test--heard nil
  "What was said and answered to the garzoni in text, the last first: (ID WHAT ...).")

(cl-defmethod ponteggio-canale-say ((_channel (head quiet)) buffer text)
  "Hear TEXT, for BUFFER: a turn begins."
  (push (list (ponteggio-garzone-id buffer) 'say text) ponteggio-garzone-test--heard)
  (ponteggio-sessione-event buffer (mestiere-told-said text)))

(cl-defmethod ponteggio-canale-answer ((_channel (head quiet)) buffer ask yes)
  "Hear YES, or no, on ASK, for BUFFER."
  (push (list (ponteggio-garzone-id buffer) 'answer ask yes) ponteggio-garzone-test--heard)
  (ponteggio-sessione-event buffer (mestiere-told-answered (nth 1 ask) yes)))

(defun ponteggio-garzone-test--in-a-yard (thunk)
  "Call THUNK where garzoni can be opened and no agent runs, and close them all."
  (let ((ponteggio-agents
         (list (cons 'quiet (ponteggio-agent '("true") #'ponteggio-agent-plain-launch
                                             ponteggio-event-codec '(quiet)))))
        (ponteggio-garzone-terminal #'ignore)
        (server-process t)
        (inhibit-message t))
    ;; No process is there, and it is not to be taken for one that has ended.
    (cl-letf (((symbol-function 'ponteggio-garzone--watch) #'ignore))
      (unwind-protect (save-window-excursion (funcall thunk))
        (seq-do #'kill-buffer (ponteggio-garzone-test--all))))))

(defun ponteggio-garzone-test--all ()
  "The buffers of the garzoni there are."
  (seq-filter (lambda (buffer) (buffer-local-value 'ponteggio-buffer-what buffer)) (buffer-list)))

(defun ponteggio-garzone-test--get (id)
  "The buffer of the garzone ID, or nil."
  (seq-find (lambda (buffer) (equal (ponteggio-garzone-id buffer) id))
            (ponteggio-garzone-test--all)))

(defun ponteggio-garzone-test--open (channel folder &optional worktree)
  "Open a garzone in CHANNEL and FOLDER, on WORKTREE if given, and give its id."
  (ponteggio-garzone-id
   (pcase-exhaustive channel
     ('terminale (ponteggio-garzone-open
                  "quiet" (ponteggio-garzone-new 'quiet folder '(terminal) worktree)))
     ('testo (ponteggio-sessione-open
              "quiet" (ponteggio-garzone-new 'quiet folder '(text nil) worktree))))))

(defun ponteggio-garzone-test--tell (token channel event)
  "Tell EVENT as the source of CHANNEL does for what TOKEN began.
EVENT is a pair: what is told in a terminal, and in text."
  (pcase-exhaustive channel
    ('terminale (ponteggio-garzone-event
                 token (base64-encode-string (sinopia-codec-show ponteggio-event-codec (car event)) t)))
    ('testo (ponteggio-sessione-event (ponteggio-garzone-of-token token) (cdr event)))))

(defun ponteggio-garzone-test--channel (buffer)
  "The channel of the garzone in BUFFER."
  (pcase-exhaustive (buffer-local-value 'ponteggio-buffer-what buffer)
    (`(garzone ,_ ,_ ,_ (terminal) ,_) 'terminale)
    (`(garzone ,_ ,_ ,_ (text ,_) ,_) 'testo)))

(defun ponteggio-garzone-test--told (buffer event)
  "Have the garzone in BUFFER tell EVENT, as it runs now."
  (ponteggio-garzone-test--tell (buffer-local-value 'ponteggio-garzone-token buffer)
                                (ponteggio-garzone-test--channel buffer) event))

;;;; What happens to them

(defconst ponteggio-garzone-test--events
  '(((start) . (reply "x")) ((prompt "x") . (said "x"))
    ((tool "Edit" ((file_path . "/w/api/a.el"))) . (use "Edit" "{\"file_path\":\"/w/web/a.el\"}"))
    ((permission "Bash" ((command . "ls"))) . (ask 1 "Bash" nil))
    ((notice "permission_prompt") . (ask 2 "Edit" nil))
    ((stop "Done.") . (done t)) ((end) . (end)) ((end) . (end)) ((tool "" nil) . (answered 1 t))
    ((tool "Bash" nil) . (goal "x")) ((tool "" nil) . (helper 1 "x")) ((stop "") . (note "x")))
  "What a garzone can tell: in a terminal, and in text.  That it ends counts twice.")

(defun ponteggio-garzone-test--gen-steps ()
  "A generator of what happens, after two garzoni are opened, one in each channel.
A step has the place of the garzone it happens to, among those opened."
  (let* ((one (lambda (tag &rest gens)
                (sinopia-gen-tuple (append (list (sinopia-gen-element (list tag))
                                                 (sinopia-gen-element '(0 1 2 3)))
                                           gens))))
         (tell (funcall one 'tell (sinopia-gen-element ponteggio-garzone-test--events))))
    (sinopia-gen-map
     (lambda (parts)
       (append '((open 0 terminale "/w/api/") (open 0 testo "/w/web/")) (apply #'append parts)))
     ;; Two lists: with one, few garzoni have the time to wait, or to be gone.
     (sinopia-gen-tuple
      (make-list 2 (sinopia-gen-list
                    (sinopia-gen-one-of
                     (list tell tell tell tell
                           (funcall one 'open (sinopia-gen-element '(terminale testo))
                                    (sinopia-gen-element '("/w/api/" "/w/web/"))
                                    (sinopia-gen-element '(nil nil "/w/api.ponteggio/pdf/")))
                           (funcall one 'rename (sinopia-gen-element '("fattura" "review" "quiet")))
                           (funcall one 'again)
                           (funcall one 'close)))))))))

(defun ponteggio-garzone-test--step (ids step)
  "Make STEP happen, and give the ids of the garzoni opened so far, IDS or one more."
  (pcase-exhaustive step
    (`(open ,_ ,channel ,folder . ,worktree)
     (append ids (list (ponteggio-garzone-test--open channel folder (car worktree)))))
    (`(,what ,place . ,rest)
     (when-let* ((buffer (ponteggio-garzone-test--get (nth (% place (length ids)) ids))))
       (pcase-exhaustive what
         ('tell (ponteggio-garzone-test--told buffer (car rest)))
         ('rename (with-current-buffer buffer (rename-buffer (car rest) t)))
         ('again (unless (assq 'said (buffer-local-value 'ponteggio-buffer-pending buffer))
                   (with-current-buffer buffer (ponteggio-garzone-again))))
         ('close (kill-buffer buffer))))
     ids)))

(defun ponteggio-garzone-test--who (id)
  "Who the garzone ID is: its name and what it is; nil if it is closed."
  (when-let* ((buffer (ponteggio-garzone-test--get id)))
    (list (buffer-name buffer) (buffer-local-value 'ponteggio-buffer-what buffer))))

(defun ponteggio-garzone-test--see (id)
  "All one can see of the garzone ID: who it is, how it is, and what one reads."
  (when-let* ((buffer (ponteggio-garzone-test--get id)))
    (list (ponteggio-garzone-test--who id)
          (buffer-local-value 'ponteggio-buffer-state buffer)
          (buffer-local-value 'ponteggio-buffer-pending buffer)
          (buffer-local-value 'ponteggio-buffer-known buffer)
          (with-current-buffer buffer (buffer-string)))))

(defun ponteggio-garzone-test--after (steps then)
  "What THEN gives, called with the ids of the garzoni that STEPS opened."
  (ponteggio-garzone-test--in-a-yard
   (lambda () (funcall then (seq-reduce #'ponteggio-garzone-test--step steps nil)))))

;;;; The cases

(defun ponteggio-garzone-test--gen-event ()
  "A generator of what a garzone can tell."
  (sinopia-gen-element ponteggio-garzone-test--events))

(ert-deftest ponteggio-garzone-laws-see-what-counts ()
  "The cases of the laws have garzoni that wait, are gone, closed, renamed, started again."
  (let* ((gen (ponteggio-garzone-test--gen-steps))
         (seen (seq-mapcat
                (lambda (k)
                  (let ((steps (sinopia-gen-run gen (* k 7919) (/ k 6))))
                    (append (seq-map #'car steps)
                            (ponteggio-garzone-test--after
                             steps
                             (lambda (ids)
                               (seq-map (lambda (id)
                                          (pcase (ponteggio-garzone-test--see id)
                                            ('nil 'closed)
                                            (`((,_ (garzone ,_ ,_ ,_ (,channel . ,_) ,_)) (,state . ,_) . ,_) (list channel state))))
                                        ids))))))
                (number-sequence 1 100))))
    (seq-do (lambda (case) (should (>= (seq-count (lambda (one) (equal one case)) seen) 5)))
            '(rename again close closed
              (terminal waiting) (terminal gone) (terminal working)
              (text waiting) (text gone) (text working)))))

;;;; An agent that speaks ACP, with a process that is held still

(defun ponteggio-garzone-test--with-agent (test &optional first mode)
  "Call TEST with a session in text, and what makes its process write and end.
It is opened to be told FIRST, in MODE, if they are given.
TEST takes (BUFFER WRITES ENDS HEARD): WRITES takes the messages the agent of a
run writes, and the number of that run, from 0; ENDS the number; HEARD hears all
that has come.  No program runs."
  (ponteggio-garzone-test--in-a-yard
   (lambda ()
     (let ((made nil))
       (cl-letf (((symbol-function 'executable-find) #'always)
                 ((symbol-function 'make-process)
                  (lambda (&rest keys)
                    (let ((process (make-pipe-process :name "agent" :noquery t
                                                      :buffer (plist-get keys :buffer))))
                      (kill-buffer (plist-get keys :stderr))
                      (setq made (append made (list (cons process keys))))
                      process)))
                 ((symbol-function 'process-send-string) #'ignore)
                 ((symbol-function 'ponteggio-acp--servers) (lambda (_) [])))
         (let* ((ponteggio-agents
                 (list (cons 'still (ponteggio-agent nil nil nil (ponteggio-session '("x") '(reply))))))
                (buffer (ponteggio-sessione-start "/" 'still first mode)))
           (unwind-protect
               (funcall test buffer
                        (lambda (messages run)
                          (pcase-let ((`(,process . ,keys) (nth run made)))
                            (funcall (plist-get keys :filter) process
                                     (mapconcat (lambda (message)
                                                  (if (stringp message) message
                                                    (concat (json-serialize message) "\n")))
                                                messages ""))))
                        (lambda (run)
                          (pcase-let ((`(,process . ,keys) (nth run made)))
                            (delete-process process)
                            (funcall (plist-get keys :sentinel) process "finished\n")))
                        (lambda ()
                          (named-let next ((tries 200))
                            (when (and (> tries 0)
                                       (seq-some (lambda (one) (process-get (car one) 'ponteggio-news)) made))
                              (accept-process-output nil 0.01)
                              (next (1- tries))))))
             (kill-buffer buffer))))))))

(defconst ponteggio-garzone-test--begun
  '(((id . 0) (result)) ((id . 1) (result (sessionId . "s-2"))))
  "What an agent answers until it is ready.")

(defun ponteggio-garzone-test--piece (text)
  "TEXT, a piece of a reply, as an agent that speaks ACP writes it."
  `((method . "session/update")
    (params (update (sessionUpdate . "agent_message_chunk") (content (type . "text") (text . ,text))))))

(ert-deftest ponteggio-acp-hears-no-old-run ()
  "What an agent that speaks ACP wrote before it was started again is not heard."
  (ponteggio-garzone-test--with-agent
   (lambda (buffer writes ends heard)
     (let ((text (lambda () (with-current-buffer buffer (buffer-string)))))
       (funcall writes ponteggio-garzone-test--begun 0)
       (funcall heard)
       (with-current-buffer buffer (ponteggio-sessione-say "hello"))
       (funcall writes (list (ponteggio-garzone-test--piece "now")) 0)
       (funcall heard)
       (should (string-search "now" (funcall text)))
       (funcall ends 0)
       (funcall heard)
       (with-current-buffer buffer (ponteggio-garzone-again))
       (let ((before (funcall text)))
         (funcall writes (list (ponteggio-garzone-test--piece "late")
                               '((id . 2) (result (stopReason . "end_turn")))
                               '((id . 0) (error (message . "late")))) 0)
         (funcall heard)
         (should (equal (funcall text) before))
         (should (equal (buffer-local-value 'ponteggio-buffer-state buffer) '(idle))))))))

(ert-deftest ponteggio-acp-is-heard-in-order-to-the-end ()
  "What an agent wrote before it ended is heard first, and then that it ended; and it stays gone."
  (ponteggio-garzone-test--with-agent
   (lambda (buffer writes ends heard)
     (funcall writes ponteggio-garzone-test--begun 0)
     (funcall heard)
     (with-current-buffer buffer (ponteggio-sessione-say "hello"))
     (funcall writes (list (ponteggio-garzone-test--piece "last words")) 0)
     (funcall ends 0)
     (funcall heard)
     (should (equal (buffer-local-value 'ponteggio-buffer-state buffer) '(gone)))
     (should (string-search
              (concat "last words\n  # Agent process ended before completing request: finished\n"
                      "\n~ the session has ended\n")
              (with-current-buffer buffer (buffer-string)))))))

(ert-deftest ponteggio-acp-says-nothing-out-of-the-mode ()
  "What a session is opened to be told is said once the agent is in the mode, or never."
  (seq-do
   (pcase-lambda (`(,answers . ,said))
     (ponteggio-garzone-test--with-agent
      (lambda (buffer writes _ends heard)
        (funcall writes ponteggio-garzone-test--begun 0)
        (funcall heard)
        (let ((told (lambda () (and (string-search "> go" (with-current-buffer buffer (buffer-string))) t))))
          (should-not (funcall told))
          (funcall writes answers 0)
          (funcall heard)
          (should (equal (funcall told) said))
          ;; It comes to that mode later, by itself: what was not said is not said now.
          (funcall writes '(((method . "session/update")
                             (params (update (sessionUpdate . "current_mode_update")
                                             (currentModeId . "plan")))))
                   0)
          (funcall heard)
          (should (equal (funcall told) said))))
      "go" "plan"))
   '(((((id . 2) (result))) . t)
     ((((id . 2) (error (message . "No such mode")))) . nil)
     ((((method . "session/update")
        (params (update (sessionUpdate . "current_mode_update") (currentModeId . "edits"))))
       ((id . 2) (result)))
      . nil))))

(ert-deftest ponteggio-acp-reads-whole-lines ()
  "A message can come in two times, and two in one; one that fails does not stop the next."
  (ponteggio-garzone-test--with-agent
   (lambda (buffer writes _ends heard)
     (let ((line (concat (json-serialize (ponteggio-garzone-test--piece "one")) "\n"))
           (inhibit-message t))
       (funcall writes ponteggio-garzone-test--begun 0)
       (funcall writes (list "npm warn\n" (substring line 0 20)) 0)
       (funcall heard)
       (should-not (string-search "one" (with-current-buffer buffer (buffer-string))))
       (funcall writes (list (substring line 20) (ponteggio-garzone-test--piece " two")) 0)
       (funcall heard)
       (should (string-search "one two" (with-current-buffer buffer (buffer-string))))
       (cl-letf* ((show (symbol-function 'ponteggio-sessione-event))
                  ((symbol-function 'ponteggio-sessione-event)
                   (lambda (buffer event)
                     (if (equal event '(reply "bad")) (error "Cannot be shown")
                       (funcall show buffer event)))))
         (funcall writes (list (ponteggio-garzone-test--piece "bad") (ponteggio-garzone-test--piece " three")) 0)
         (funcall heard))
       (should (string-search "one two three" (with-current-buffer buffer (buffer-string))))))))

(provide 'ponteggio-garzone-test)
;;; ponteggio-garzone-test.el ends here
