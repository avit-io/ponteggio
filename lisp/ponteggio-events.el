;;; ponteggio-events.el --- What a garzone tells, and how it is after  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;; Package-Requires: ((emacs "31.1") (sinopia "0.1.0") (mestiere "0.1.0"))

;;; Commentary:
;; A garzone tells what happens to it, and from what it tells one knows how it is.  What it tells,
;; and what follows, is the same for every garzone, in a terminal or in text, whichever agent it
;; is: it is of Mestiere, `mestiere-events'.  The events are a sum, `mestiere-told', and Ponteggio
;; knows no other.  Here they come to a buffer.
;;
;; The state after an event is a function, `mestiere-state-after': pure, and all there is to
;; know about how a garzone goes from working to waiting.  It is of two values together, the state
;; and what is open: the turn, the requests with no answer, the helpers that are not back.
;;
;; What is known of it after an event is a function too, `mestiere-known-after': what you said,
;; what it does, how it answers.  The state does not need it, and who looks at it does.
;;
;; On the buffer there is one gesture, and no other changes the state of a garzone: it tells,
;; `ponteggio-state-tell'.

;;; Code:

(require 'seq)
(require 'mestiere-events)
(require 'ponteggio-pontata)

(defun ponteggio-state-tell (buffer events)
  "Move the garzone in BUFFER by EVENTS, each a `mestiere-told'.
They are one thing that happened: who listens hears of the state after them all,
once; and who looks at what is known of it, if that has changed."
  (with-current-buffer buffer
    (pcase-let ((before (list ponteggio-buffer-pending ponteggio-buffer-known))
                (`(,state . ,pending)
                 (seq-reduce #'mestiere-state-after events
                             (cons (or ponteggio-buffer-state (mestiere-state-idle))
                                   ponteggio-buffer-pending))))
      (setq-local ponteggio-buffer-pending pending)
      (setq-local ponteggio-buffer-known
                  (seq-reduce #'mestiere-known-after events ponteggio-buffer-known))
      (ponteggio-state-set buffer state)
      (unless (equal before (list ponteggio-buffer-pending ponteggio-buffer-known))
        (run-hook-with-args 'ponteggio-known-functions buffer)))))

(defun ponteggio-state-begin (buffer)
  "Make the garzone in BUFFER as it is when a run begins: idle, with nothing open.
It is as when it says that it is ready, before it can say anything.  How it was
in the run before is of no account: it has just begun."
  (with-current-buffer buffer (setq-local ponteggio-buffer-state nil))
  (ponteggio-state-tell buffer (list (mestiere-told-ready nil nil))))

(provide 'ponteggio-events)
;;; ponteggio-events.el ends here
