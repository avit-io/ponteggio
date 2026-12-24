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
(require 'mestiere-events)
(require 'sinopia-sum)
(require 'ponteggio-pontata)

;;;; Of the kit, by the names they have here

(defalias 'ponteggio-told-ready #'mestiere-told-ready)
(defalias 'ponteggio-told-mode #'mestiere-told-mode)
(defalias 'ponteggio-told-said #'mestiere-told-said)
(defalias 'ponteggio-told-reply #'mestiere-told-reply)
(defalias 'ponteggio-told-use #'mestiere-told-use)
(defalias 'ponteggio-told-result #'mestiere-told-result)
(defalias 'ponteggio-told-note #'mestiere-told-note)
(defalias 'ponteggio-told-ask #'mestiere-told-ask)
(defalias 'ponteggio-told-answered #'mestiere-told-answered)
(defalias 'ponteggio-told-done #'mestiere-told-done)
(defalias 'ponteggio-told-end #'mestiere-told-end)
(defalias 'ponteggio-told-change #'mestiere-told-change)
(defalias 'ponteggio-told-plan #'mestiere-told-plan)
(defalias 'ponteggio-told-helper #'mestiere-told-helper)
(defalias 'ponteggio-told-aside #'mestiere-told-aside)
(defalias 'ponteggio-told-helped #'mestiere-told-helped)
(defalias 'ponteggio-told-goal #'mestiere-told-goal)
(defalias 'ponteggio-told-reached #'mestiere-told-reached)
(defconst ponteggio-told mestiere-told "The card `mestiere-told' of the kit.")
(defalias 'ponteggio-state-after #'mestiere-state-after)
(defalias 'ponteggio-goals-after #'mestiere-goals-after)
(defalias 'ponteggio-reply-after #'mestiere-reply-after)
(defalias 'ponteggio-known-after #'mestiere-known-after)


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


;;;; The state after an event

;;;; What is known after an event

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
