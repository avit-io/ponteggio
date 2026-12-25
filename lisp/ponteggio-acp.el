;;; ponteggio-acp.el --- The channel of an agent that speaks ACP  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;; Package-Requires: ((emacs "31.1") (sinopia "0.1.0") (mestiere "0.1.0") (mcp-server-lib "0.4"))

;;; Commentary:
;; The agent of a session is run, not replaced: the turn, the tools and the model are its own.
;; It is spoken to in ACP, the Agent Client Protocol, which agents speak to the editors that
;; host them: Qwen Code with --acp, Claude Code through claude-agent-acp, and others.  What that
;; is Mestiere knows, `mestiere-acp', and nothing here does: the agent is a source, and here are
;; its process, the lines that come from it and go to it, and the buffer that hears what it tells.
;;
;; What happens to it goes to the source, and what the source says is to be done is done:
;; `ponteggio-acp--happens'.  What a process writes, and that it has ended, are taken one at a
;; time, in the order they come, `ponteggio-acp--hear'.
;;
;; When it begins the agent is given the tools of `ponteggio-strumenti', and those of the goals.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'mestiere-source)
(require 'mestiere-acp)
(require 'ponteggio-pontata)
(require 'ponteggio-garzone)
(require 'ponteggio-sessione)
(require 'ponteggio-strumenti)

;;;; The tools it is given

(defvar-local ponteggio-acp-key nil
  "What this session is called among the servers of tools: its own server.")

(defun ponteggio-acp--tools (buffer)
  "The tools of the session in BUFFER, for its server: of its agents and its goals."
  ;; `mcp-server-lib' calls a tool by its symbol: a symbol of this session's own, not interned,
  ;; whose function knows BUFFER, and which goes with the server.
  (let ((goals (make-symbol "ponteggio-sessione-goals"))
        (reached (make-symbol "ponteggio-sessione-goal-reached")))
    (fset goals (lambda ()
                  "The goals the user set for this session, a line each."
                  (ponteggio-sessione-goals-text
                   (ponteggio-known 'goals buffer))))
    (fset reached (lambda (number)
                    "Say that the goal NUMBER is reached.

MCP Parameters:
  number - the number of the goal, as goals gives it"
                    (pcase (ponteggio-sessione-reach buffer number)
                      (`(ok ,text) text)
                      (`(err ,text) (mcp-server-lib-tool-throw text)))))
    (append
     (ponteggio-strumenti-tools buffer)
     (list (list goals :id "goals" :read-only t
                 :description "The goals the user set for this session: number, reached or not, what")
           (list reached :id "goal-reached"
                 :description "Say that a goal of the user is reached, when the work has reached it")))))

(defun ponteggio-acp--servers (buffer)
  "The servers of tools the session in BUFFER is given: its own, with its tools."
  (ponteggio-strumenti-servers (buffer-local-value 'ponteggio-acp-key buffer)
                               (ponteggio-acp--tools buffer)))

;;;; The source

(defvar-local ponteggio-acp-source nil
  "The agent of this session, a source of Mestiere; nil before its first run.")

(defvar-local ponteggio-acp-then nil
  "What waits for the agent to be in a mode: (ID . THEN), or nil.")

(defun ponteggio-acp--tell (buffer event)
  "Tell EVENT to the session in BUFFER, and go on with what waited for it.
That is a mode; and if a note comes in its place, the agent cannot be in it."
  (ponteggio-sessione-event buffer event)
  (when (buffer-live-p buffer)
    (pcase (list event (buffer-local-value 'ponteggio-acp-then buffer))
      (`((mode ,id) (,(pred (equal id)) . ,then))
       (with-current-buffer buffer (setq-local ponteggio-acp-then nil))
       (funcall then))
      (`((note ,_) ,_) (with-current-buffer buffer (setq-local ponteggio-acp-then nil))))))

(defun ponteggio-acp--happens (buffer news)
  "NEWS happens to the agent of the session in BUFFER: do what is to be done.
Nil if there is nothing: when it is a gesture, the agent does not take it."
  (when (buffer-live-p buffer)
    (pcase-let ((`(,source . ,moves)
                 (mestiere-after (buffer-local-value 'ponteggio-acp-source buffer) news)))
      ;; Before the moves: to do one can make something else happen.
      (with-current-buffer buffer (setq-local ponteggio-acp-source source))
      (seq-do (pcase-lambda (`(,move . ,what))
                (pcase-exhaustive move
                  ('tell (ponteggio-acp--tell buffer (car what)))
                  ('send (when-let* ((process (get-buffer-process buffer)))
                           (when (process-live-p process)
                             (process-send-string process (concat (cadr what) "\n")))))
                  ;; What it was waiting for is of a process, and that is gone by now.
                  ('drop nil)))
              moves)
      moves)))

;;;; The process

(defun ponteggio-acp--came (process news)
  "NEWS, a list, came from PROCESS: they are heard one after the other, and soon.
Not here: Emacs reads a process also while it draws, or waits for another."
  (let ((waiting (process-get process 'ponteggio-news)))
    (process-put process 'ponteggio-news (append waiting news))
    (when (and news (not waiting))
      (run-at-time 0 nil #'ponteggio-acp--hear process))))

(defconst ponteggio-acp-at-once 0.02
  "For how many seconds what came is heard before Emacs does something else.")

(defun ponteggio-acp--hear-one (process)
  "Hear the first thing that came from PROCESS.  Give those that are left.
It is taken away when it has been heard, so that what comes meanwhile is after
it.  If it fails, that is said, and the others are heard all the same."
  (unwind-protect
      (condition-case failure
          (ponteggio-acp--happens (process-get process 'ponteggio-buffer)
                                  (car (process-get process 'ponteggio-news)))
        (error (message "Ponteggio: %s" (error-message-string failure))))
    (process-put process 'ponteggio-news (cdr (process-get process 'ponteggio-news))))
  (process-get process 'ponteggio-news))

(defun ponteggio-acp--hear (process)
  "Hear what came from PROCESS, a little at a time; not while Emacs draws."
  (if (or inhibit-redisplay inhibit-modification-hooks)
      (run-at-time 0.05 nil #'ponteggio-acp--hear process)
    (unwind-protect
        (named-let next ((until (+ (float-time) ponteggio-acp-at-once)))
          (when (and (ponteggio-acp--hear-one process) (< (float-time) until))
            (next until)))
      (when (process-get process 'ponteggio-news)
        (run-at-time 0 nil #'ponteggio-acp--hear process)))))

(defun ponteggio-acp--read (process text)
  "PROCESS wrote TEXT: take its whole lines, and keep what is left for later."
  (let ((lines (split-string (concat (process-get process 'ponteggio-left) text) "\n"))
        (run (process-get process 'ponteggio-run)))
    (process-put process 'ponteggio-left (car (last lines)))
    (ponteggio-acp--came process (seq-map (lambda (line) (mestiere-news-came run line))
                                          (butlast lines)))))

(defun ponteggio-acp--ended (process why)
  "PROCESS may have ended: WHY is what Emacs says of it."
  (unless (process-live-p process)
    (let ((errors (process-get process 'ponteggio-errors)))
      (when (buffer-live-p errors) (kill-buffer errors)))
    (ponteggio-acp--came process (list (mestiere-news-ended (process-get process 'ponteggio-run)
                                                            (string-trim why))))))

(defun ponteggio-acp--start (command buffer run)
  "Start COMMAND, a list, as the process of BUFFER, for its RUN."
  (unless (executable-find (car command) (file-remote-p default-directory))
    (user-error "There is no program %s: install it first" (car command)))
  (let* ((errors (generate-new-buffer " *ponteggio-errors*"))
         (process (make-process :name (format "ponteggio %s" (car command))
                                :buffer buffer
                                :command command
                                :connection-type 'pipe
                                :coding 'utf-8-unix
                                :file-handler (file-remote-p default-directory)
                                :stderr errors
                                :filter #'ponteggio-acp--read
                                :sentinel #'ponteggio-acp--ended)))
    ;; One is asked before the agent is closed, and not of what reads its errors.
    (when-let* ((reader (get-buffer-process errors)))
      (set-process-query-on-exit-flag reader nil))
    (process-put process 'ponteggio-buffer buffer)
    (process-put process 'ponteggio-errors errors)
    (process-put process 'ponteggio-run run)))

;;;; The effect

(cl-defmethod ponteggio-canale-tells ((channel (head session)))
  "What the agent of CHANNEL can tell, as `ponteggio-session' has it."
  (nth 2 channel))

(cl-defmethod ponteggio-canale-run ((channel (head session)) buffer)
  "Start in BUFFER the agent CHANNEL has the command of.
What it tells of a session taken up again, the old turns, is not read twice."
  (with-current-buffer buffer
    (unless ponteggio-acp-key
      (setq-local ponteggio-acp-key (format "ponteggio-%x" (random most-positive-fixnum)))
      (add-hook 'kill-buffer-hook
                (lambda () (ignore-errors (mcp-server-lib-unregister-server ponteggio-acp-key)))
                nil t))
    (setq-local ponteggio-acp-then nil)
    (setq-local ponteggio-acp-source
                (mestiere-acp-with
                 (or ponteggio-acp-source
                     (mestiere-acp (ponteggio-folder-of buffer) nil (ponteggio-conversation buffer)
                                   '("ponteggio" "0.1.0")))
                 (ponteggio-acp--servers buffer)))
    (let ((process-environment (append ponteggio-garzone-environment
                                       (ponteggio-garzone-environment-of
                                        (ponteggio-space-of buffer)))))
      (ponteggio-acp--start (nth 1 channel) buffer (1+ (mestiere-run ponteggio-acp-source))))
    (ponteggio-state-begin buffer)
    (ponteggio-acp--happens buffer (mestiere-news-begin))))

(cl-defmethod ponteggio-canale-say ((_channel (head session)) buffer text)
  "Say TEXT to the agent of the session in BUFFER: a turn begins."
  (unless (get-buffer-process buffer)
    (user-error "No agent runs here: `ponteggio-garzone-again' starts it again"))
  (unless (ponteggio-acp--happens buffer (mestiere-news-say text))
    (user-error "The session has not begun yet")))

(cl-defmethod ponteggio-canale-answer ((_channel (head session)) buffer ask yes)
  "Answer the agent of the session in BUFFER on ASK: YES, or no."
  (unless (ponteggio-acp--happens buffer (mestiere-news-answer (nth 1 ask) yes))
    (user-error "The agent gives no leave for always here: y, or n")))

(cl-defmethod ponteggio-canale-stop ((_channel (head session)) buffer)
  "Stop the turn of the agent of the session in BUFFER, and what it asks."
  (ponteggio-acp--happens buffer (mestiere-news-stop)))

(cl-defmethod ponteggio-canale-mode ((_channel (head session)) buffer id then)
  "Ask the agent of the session in BUFFER to be in its mode ID; then THEN.
If it puts itself in another, THEN is not called."
  (with-current-buffer buffer (setq-local ponteggio-acp-then (cons id then)))
  (unless (ponteggio-acp--happens buffer (mestiere-news-mode id))
    (with-current-buffer buffer (setq-local ponteggio-acp-then nil))
    (user-error "The session has not begun yet")))

(provide 'ponteggio-acp)
;;; ponteggio-acp.el ends here
