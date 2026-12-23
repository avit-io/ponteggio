;;; ponteggio-garzone-test.el --- Garzoni without agents, and what happens to them  -*- lexical-binding: t; -*-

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
    (ponteggio-sessione-event buffer (ponteggio-told-ready (or (ponteggio-conversation (current-buffer)) "s-1")
                                                           nil))))

(defvar ponteggio-garzone-test--heard nil
  "What was said and answered to the garzoni in text, the last first: (ID WHAT ...).")

(cl-defmethod ponteggio-canale-say ((_channel (head quiet)) buffer text)
  "Hear TEXT, for BUFFER: a turn begins."
  (push (list (ponteggio-garzone-id buffer) 'say text) ponteggio-garzone-test--heard)
  (ponteggio-sessione-event buffer (ponteggio-told-said text)))

(cl-defmethod ponteggio-canale-answer ((_channel (head quiet)) buffer ask yes)
  "Hear YES, or no, on ASK, for BUFFER."
  (push (list (ponteggio-garzone-id buffer) 'answer ask yes) ponteggio-garzone-test--heard)
  (ponteggio-sessione-event buffer (ponteggio-told-answered (nth 1 ask) yes)))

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

(ert-deftest ponteggio-acp-hears-no-old-run ()
  "What an agent that speaks ACP told, or failed to, before it was started again is not heard.
The laws above have a source made here; this is that of ACP, with its library kept still."
  (ponteggio-garzone-test--in-a-yard
   (lambda ()
     (let* ((buffer (ponteggio-garzone-test--get (ponteggio-garzone-test--open 'testo "/w/")))
            (heard nil)                 ; what the library was given to call, each (WHAT . FUNCTION)
            (keep (lambda (&rest keys)
                    (setq heard (append heard
                                        (seq-map (lambda (key) (cons key (plist-get keys key)))
                                                 '(:on-notification :on-request :on-success :on-failure))))))
            (call (lambda (key &rest arguments)
                    (seq-do (pcase-lambda (`(,name . ,function))
                              (and function (eq name key) (apply function arguments)))
                            heard)))
            (see (lambda () (ponteggio-garzone-test--see
                             (ponteggio-garzone-id buffer))))
            (piece '((method . "session/update")
                     (params (update (sessionUpdate . "agent_message_chunk")
                                     (content (type . "text") (text . "late")))))))
       (cl-letf (((symbol-function 'acp-subscribe-to-notifications) keep)
                 ((symbol-function 'acp-subscribe-to-requests) keep)
                 ((symbol-function 'acp-send-request) keep)
                 ((symbol-function 'ponteggio-acp--client) (lambda () 'client))
                 ((symbol-function 'get-buffer-process) #'ignore))
         (with-current-buffer buffer
           (ponteggio-acp--listen 'client ponteggio-garzone-token)
           (cl-letf (((symbol-function 'get-buffer-process) (lambda (_) t)))
             (ponteggio-canale-say '(session ("x") nil) buffer "hello"))
           (ponteggio-canale-mode '(session ("x") nil) buffer "plan" #'ignore)
           ;; While it runs it is heard.
           (let ((before (funcall see)))
             (funcall call :on-notification piece)
             (should-not (equal (funcall see) before)))
           (ponteggio-sessione-event buffer (ponteggio-told-end))
           (ponteggio-garzone-again)
           ;; Started again, nothing of before is.
           (let ((before (funcall see)))
             (funcall call :on-notification piece)
             (funcall call :on-success '((stopReason . "end_turn")))
             (funcall call :on-failure '((message . "the process has ended")))
             (should (equal (funcall see) before)))))))))

(ert-deftest ponteggio-acp-is-not-ready-when-it-has-ended ()
  "That it has begun can be read when its process has ended already: it stays gone."
  (ponteggio-garzone-test--in-a-yard
   (lambda ()
     (seq-do
      (pcase-lambda (`(,lives . ,state))
        (let* ((buffer (ponteggio-garzone-test--get (ponteggio-garzone-test--open 'testo "/w/")))
               (process (make-pipe-process :name "agent" :noquery t))
               (asked nil)
               (answer (lambda (result) (funcall (plist-get asked :on-success) result))))
          (cl-letf (((symbol-function 'acp-send-request)
                     (lambda (&rest request) (setq asked request)))
                    ((symbol-function 'acp-subscribe-to-notifications) #'ignore)
                    ((symbol-function 'acp-subscribe-to-requests) #'ignore)
                    ((symbol-function 'ponteggio-acp--servers) #'ignore))
            (ponteggio-acp--begin (list (cons :process process)) buffer)
            (funcall answer nil)
            (unless lives
              (delete-process process)
              (ponteggio-sessione-event buffer (ponteggio-told-end)))
            (funcall answer '((sessionId . "s-2"))))
          (should (equal (buffer-local-value 'ponteggio-buffer-state buffer) state))
          (when lives (delete-process process))))
      '((t idle) (nil gone))))))

(provide 'ponteggio-garzone-test)
;;; ponteggio-garzone-test.el ends here
