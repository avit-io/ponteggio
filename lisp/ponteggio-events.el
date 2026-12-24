;;; ponteggio-events.el --- What a garzone tells, and how it is after  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A garzone tells what happens to it, and from what it tells one knows how it is.  Both are here,
;; for every garzone: in a terminal or in text, whichever agent it is, and wherever what it tells
;; comes from, a hook, ACP, or a model with a harness.  Who reads one of those gives these events,
;; a sum, `ponteggio-told', and the rest of Ponteggio knows no other.
;;
;; The state after an event is a function, `ponteggio-state-after': pure, and all there is to
;; know about how a garzone goes from working to waiting.  It is of two values together, the state
;; and what is open: the turn, the requests with no answer, the helpers that are not back.
;;
;; What is known of it after an event is a function too, `ponteggio-known-after': what you said,
;; what it does, how it answers.  The state does not need it, and who looks at it does.
;;
;; On the buffer there is one gesture, and no other changes the state of a garzone: it tells,
;; `ponteggio-state-tell'.

;;; Code:

(require 'seq)
(require 'sinopia-sum)
(require 'ponteggio-pontata)

;;;; Events

;; Ready: the run has begun, ID is what the agent calls the conversation, and MODES those it can
;; be put in; it is ready again when it begins another in the same run.  Mode: the agent is in
;; its mode ID.  Said: a message of yours, or a turn it begins by itself.  Reply: text of the
;; agent, as it comes, a piece at a time.  Use: it uses TOOL, and INPUT is what it gives it, as
;; JSON.  Result: what a tool gave, TEXT, and whether it went well.  Note: what Ponteggio says:
;; what went wrong between it and the agent, or that you stopped the turn.  Ask: it asks leave to
;; use TOOL, or something else if TOOL is nil; REQUEST is what it asks, the options among them,
;; and ID is what the answer says.  Answered: your answer to the request ID, yes or no.  Done:
;; the turn has ended, well or not.  End: the process is no more.  Change: FILE was changed, and
;; PATCH says how, a unified diff.  Plan: what the agent means to do, ENTRIES, each
;; (STATUS . WHAT).  Helper: the agent sent a helper, ID, to do WHAT, and it works on its own.
;; Aside: EVENT happened to the helper ID, not to the agent.  Helped: the helper ID is back, well
;; or not, and TEXT is what it says.  Goal: you want TEXT of the garzone.  Reached: the agent says
;; the goal NUMBER, from 1 in the order they were set, is reached; TEXT is what it says.
;;
;; Not every agent says all of them: `ponteggio-sessione-tells' says which, for one in text.
(sinopia-defdata ponteggio-told
  (ready id modes)
  (mode id)
  (said text)
  (reply text)
  (use tool input)
  (result ok text)
  (note text)
  (ask id tool request)
  (answered id yes)
  (done ok)
  (end)
  (change file patch)
  (plan entries)
  (helper id what)
  (aside id event)
  (helped id ok text)
  (goal text)
  (reached number text))

;;;; The state after an event

(defun ponteggio-state-after (how event)
  "How a garzone is after EVENT: HOW and the answer are (STATE . PENDING).
STATE is a `ponteggio-state', and PENDING what is open, in the order it came:
the turn, what you said, the requests for leave, and the helpers at work.  What
you said, a request or a helper joins them; an answer, or a helper back, takes
its own away.  The end of the turn takes the turn and the requests.

While something is asked it waits, for the first; while a helper works, it
works, even if the turn has ended; when the turn ends, or the last helper is
back after it, it is idle.  Whatever else the agent does, it works.  Its mode, a
note and the goals change nothing.

When it is ready it is idle, and nothing is open.  When it has ended it is gone,
and nothing is open: what it had still to tell changes nothing, until it is
ready again, or a turn begins."
  (pcase-let* ((`(,state . ,pending) how)
               (without (lambda (tag id)
                          (seq-remove (lambda (open) (equal (seq-take open 2) (list tag id)))
                                      pending)))
               (left (pcase event
                       ((or `(said . ,_) `(ask . ,_) `(helper . ,_)) (append pending (list event)))
                       (`(answered ,id ,_) (funcall without 'ask id))
                       (`(helped ,id . ,_) (funcall without 'helper id))
                       (`(done ,_) (seq-filter (lambda (open) (eq (car open) 'helper)) pending))
                       (_ pending)))
               (asked (seq-find (lambda (open) (eq (car open) 'ask)) left)))
    (pcase event
      (`(ready . ,_) (list (ponteggio-state-idle)))
      (`(end) (list (ponteggio-state-gone)))
      ((guard (and (eq (car state) 'gone) (not (eq (car event) 'said)))) how)
      ((guard asked) (cons (ponteggio-state-waiting (nth 2 asked)) left))
      ((or `(mode ,_) `(note ,_) `(goal ,_) `(reached . ,_)) how)
      ((and (or `(done ,_) `(helped . ,_)) (guard (null left))) (list (ponteggio-state-idle)))
      (_ (cons (ponteggio-state-working) left)))))

;;;; What is known after an event

(defun ponteggio-goals-after (goals event)
  "GOALS after EVENT: each (TEXT . REACHED), in the order they were set.
A goal joins them; that one is reached marks it, by its number: two can say the
same."
  (pcase event
    (`(goal ,text) (append goals (list (cons text nil))))
    (`(reached ,number ,_)
     (seq-map-indexed (pcase-lambda (`(,text . ,reached) place)
                        (cons text (or reached (= (1+ place) number))))
                      goals))
    (_ goals)))

(defun ponteggio-reply-after (reply piece)
  "The first line of a reply after PIECE of it, REPLY being what there was.
Once there is a line that says something, and is whole, the rest adds nothing."
  (let* ((text (concat reply piece))
         (whole (substring text 0 (or (string-match-p "\n[^\n]*\\'" text) 0)))
         (first (ponteggio-first-line whole)))
    (if (string-empty-p first) text (concat first "\n"))))

(defun ponteggio-known-after (known event)
  "What is known of a garzone after EVENT, KNOWN being what was: an alist.
`said' is what you said last: with it a turn begins, and what was of the one
before is forgotten.  `did' is the last tool it used in the turn, with what it
gave it, (TOOL . WHAT).  `reply' is how its last reply begins, and `piece' is
there while that can go on.  `plan' is what it means to do, each a pair
\(STATUS . WHAT); `goals' are yours, each (TEXT . REACHED); `mode' is the one it
is in.  What there is not has no key."
  (pcase-let* ((with (lambda (known key value)
                       (append (seq-remove (lambda (one) (eq (car one) key)) known)
                               (and value (list (cons key value))))))
               (without (lambda (known &rest keys)
                          (seq-remove (lambda (one) (memq (car one) keys)) known)))
               (still (if (eq (car event) 'reply) known (funcall without known 'piece))))
    (pcase event
      (`(ready . ,_) (funcall without still 'did 'plan))
      (`(said ,text)
       (funcall with (funcall without still 'did 'plan 'reply) 'said
                (and (not (string-blank-p text)) text)))
      (`(reply ,text)
       (funcall with
                (funcall with still 'reply
                         (ponteggio-reply-after (and (alist-get 'piece known) (alist-get 'reply known))
                                                text))
                'piece t))
      (`(use ,tool ,input) (funcall with still 'did (cons tool (ponteggio-tool-what input))))
      ((or `(done ,_) `(end)) (funcall without still 'did))
      (`(plan ,entries) (funcall with still 'plan entries))
      (`(mode ,id) (funcall with still 'mode id))
      ((or `(goal ,_) `(reached . ,_))
       (funcall with still 'goals (ponteggio-goals-after (alist-get 'goals known) event)))
      (_ still))))

;;;; On the buffer

(defun ponteggio-state-tell (buffer events)
  "Move the garzone in BUFFER by EVENTS, each a `ponteggio-told'.
They are one thing that happened: who listens hears of the state after them all,
once; and who looks at what is known of it, if that has changed."
  (with-current-buffer buffer
    (pcase-let ((before (list ponteggio-buffer-pending ponteggio-buffer-known))
                (`(,state . ,pending)
                 (seq-reduce #'ponteggio-state-after events
                             (cons (or ponteggio-buffer-state (ponteggio-state-idle))
                                   ponteggio-buffer-pending))))
      (setq-local ponteggio-buffer-pending pending)
      (setq-local ponteggio-buffer-known
                  (seq-reduce #'ponteggio-known-after events ponteggio-buffer-known))
      (ponteggio-state-set buffer state)
      (unless (equal before (list ponteggio-buffer-pending ponteggio-buffer-known))
        (run-hook-with-args 'ponteggio-known-functions buffer)))))

(defun ponteggio-state-begin (buffer)
  "Make the garzone in BUFFER as it is when a run begins: idle, with nothing open.
It is as when it says that it is ready, before it can say anything.  How it was
in the run before is of no account: it has just begun."
  (with-current-buffer buffer (setq-local ponteggio-buffer-state nil))
  (ponteggio-state-tell buffer (list (ponteggio-told-ready nil nil))))

(provide 'ponteggio-events)
;;; ponteggio-events.el ends here
