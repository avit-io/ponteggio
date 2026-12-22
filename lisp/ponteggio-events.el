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
;; the goal TEXT is reached.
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
  (reached text))

;;;; The state after an event

(defun ponteggio-state-after (how event)
  "How a garzone is after EVENT: HOW and the answer are (STATE . PENDING).
STATE is a `ponteggio-state', and PENDING what is open, in the order it came:
the turn, what you said, the requests for leave, and the helpers at work.  What
you said, a request or a helper joins them; an answer, or a helper back, takes
its own away.  The end of the turn takes the turn and the requests.

While something is asked it waits, for the first; while a helper works, it
works, even if the turn has ended; when the turn ends it is idle.  Whatever else
the agent does, it works.  Its mode, a note and the goals change nothing.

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
      ((or `(mode ,_) `(note ,_) `(goal ,_) `(reached ,_)) how)
      ((and `(done ,_) (guard (not (assq 'helper left)))) (cons (ponteggio-state-idle) left))
      (_ (cons (ponteggio-state-working) left)))))

;;;; On the buffer

(defvar-local ponteggio-buffer-pending nil
  "What is open for the garzone in the buffer: its turn, its requests, its helpers.
As `ponteggio-state-after' has it.")

(put 'ponteggio-buffer-pending 'permanent-local t)

(defun ponteggio-state-tell (buffer events &optional words)
  "Move the garzone in BUFFER by EVENTS, each a `ponteggio-told'.
They are one thing that happened: who listens hears of the state after them all,
once.  WORDS, if given, says a request in words, for who is told that it waits."
  (with-current-buffer buffer
    (pcase-let ((`(,state . ,pending)
                 (seq-reduce #'ponteggio-state-after events
                             (cons (or ponteggio-buffer-state (ponteggio-state-idle))
                                   ponteggio-buffer-pending))))
      (setq-local ponteggio-buffer-pending pending)
      (setq-local ponteggio-buffer-asks
                  (when-let* ((words words) (asked (assq 'ask pending))) (funcall words asked)))
      (ponteggio-state-set buffer state))))

(defun ponteggio-state-begin (buffer)
  "Make the garzone in BUFFER as it is when a run begins: idle, with nothing open.
It is as when it says that it is ready, before it can say anything."
  (ponteggio-state-tell buffer (list (ponteggio-told-ready nil nil))))

(provide 'ponteggio-events)
;;; ponteggio-events.el ends here
