;;; ponteggio-harness.el --- Ponteggio's own harness: a model, a prompt, tools  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;; Package-Requires: ((emacs "31.1") (sinopia "0.1.0") (mestiere "0.1.0"))

;;; Commentary:
;; Claude Code and Qwen Code are someone else's harness under the buffer: their prompt, their
;; tools, their leave, and Ponteggio reads what they tell.  Here Ponteggio is the harness.  An
;; agent is a model with a harness, `ponteggio-model': where the model is, its name, and the
;; harness, a prompt and tools, `mestiere-harness'.  The same model with two harnesses is two
;; agents, and a harness goes with any model.
;;
;; It is a garzone of the text channel like the others: the buffer, its keys, its state, the
;; line and the list are those of `ponteggio-sessione', and its events are `mestiere-told'.
;; Only where they come from changes: not from an agent that speaks ACP, but from the loop of
;; Mestiere, `mestiere-loop': a source, which keeps the conversation, and says when the model is
;; to be called, which call is to be done, and when the turn is over.  What happens goes to it,
;; and what it says is to be done is done here, `ponteggio-harness--happens': a call to the
;; model, or a plan of Sinopia, done without waiting (`sinopia-effect-perform-later').
;;
;; The model is spoken to in one language, the chat completions of OpenAI with tools: that of
;; llama-server, Ollama, vLLM and many services.  A tool is a value, `mestiere-tool': a name, a
;; description and a schema for the model, and a pure function from its arguments to a plan.
;; What changes the world is known by the constructor of the plan, whoever wrote the tool.
;;
;; From the arguments to the plan, from an answer to the events: values, tested without a model
;; and without a disk, and they are of Mestiere.  `ponteggio-harness--call' and
;; `ponteggio-harness--do' are the effect.
;; shortcut: the answer is shown whole when the model is done, not in pieces as it writes; when
;; the loop works (design, grade 5).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url)
(require 'auth-source)
(require 'mestiere-source)
(require 'mestiere-loop)
(require 'mestiere-harness)
(require 'sinopia-sum)
(require 'sinopia-effect)
(require 'ponteggio-pontata)
(require 'ponteggio-sessione)
(require 'ponteggio-strumenti)

;;;; Values

(defun ponteggio-model (url name harness)
  "An agent of `ponteggio-agents' that is a model NAME at URL, with HARNESS.
URL is where the chat completions of OpenAI are, without the last part, as
\"http://localhost:11434/v1\".  It opens in the text channel only."
  (ponteggio-agent nil nil nil (mestiere-model url name harness)))

(defun ponteggio-harness-model (what)
  "The model of WHAT, a garzone of the text channel, or nil if its agent is none."
  (pcase (and (ponteggio-text-p what) (ponteggio-garzone--agent what))
    (`(agent ,_ ,_ ,_ ,(and model `(model . ,_))) model)))

;;;; Harnesses

;; By these names one writes them in `ponteggio-agents'.  The third is below.

(defconst ponteggio-harness-lettore mestiere-harness-lettore
  "The reader: it answers on the code, and changes nothing, so it never asks.")

(defconst ponteggio-harness-operaio mestiere-harness-operaio
  "The worker: it reads, writes and runs in its folder; each change is asked.")

;;;; Your gestures

;; A gesture acts on Emacs, not on the world of a plan: it is done as its plan is made, on the
;; garzone that is current, and its plan only says what it gave.  It asks nothing, as your
;; gestures over MCP: what it opens asks the user itself.

(defvar-local ponteggio-harness-opened nil
  "The garzoni this one opened, their ids: it tells only those.")

(defun ponteggio-harness--gesture (gesture)
  "The plan of a tool that does GESTURE, a function of the arguments.
GESTURE gives (ok TEXT) or (err TEXT); an error of Emacs is the model's too."
  (lambda (arguments _folder)
    (pcase (condition-case failure (funcall gesture arguments)
             (error (sinopia-err (error-message-string failure))))
      (`(ok ,text) (sinopia-ok (list (sinopia-effect-out text))))
      (failed failed))))

(defun ponteggio-harness-open-agent (arguments)
  "Open the agent the ARGUMENTS name where they say, and tell it their message.
It is any agent of `ponteggio-agents', `ponteggio-garzone-agent' if none is
named, in the mode it begins in: it asks the user itself what it must."
  (let* ((where (or (alist-get 'where arguments) ""))
         (directory (ponteggio-strumenti--directory where))
         (name (alist-get 'agent arguments))
         (agent (if (seq-empty-p name) ponteggio-garzone-agent (intern name)))
         (from (current-buffer)))
    (cond ((not directory)
           (sinopia-err (format "No project or directory %s: the tool projects gives those there are"
                                where)))
          ((not (assq agent ponteggio-agents))
           (sinopia-err (format "No agent %s: there are %s" agent
                                (mapconcat (lambda (agent) (symbol-name (car agent)))
                                           ponteggio-agents ", "))))
          (t (let ((buffer (ponteggio-sessione-start directory agent
                                                     (alist-get 'message arguments))))
               (with-current-buffer from
                 (setq-local ponteggio-harness-opened
                             (cons (ponteggio-garzone-id buffer)
                                   ponteggio-harness-opened)))
               (sinopia-ok (format (concat "%s is open in %s and told what you said; it tells "
                                           "the user itself when it waits.  Its id: %s")
                                   (buffer-name buffer) directory
                                   (ponteggio-garzone-id buffer))))))))

(defun ponteggio-harness-tell (arguments)
  "Tell the agent whose id is in the ARGUMENTS their message: one this one opened."
  (let* ((opened (seq-filter (lambda (buffer)
                               (member (ponteggio-garzone-id buffer)
                                       ponteggio-harness-opened))
                             (ponteggio-strumenti-agents)))
         (id (alist-get 'agent arguments))
         (buffer (car (memq (ponteggio-garzone-of-id id) opened))))
    (if (not buffer)
        (sinopia-err (format "You opened no agent whose id is %s: the user tells the others.  %s"
                             id (ponteggio-strumenti-ids opened)))
      (with-current-buffer buffer (ponteggio-sessione-say (alist-get 'message arguments)))
      (sinopia-ok (format "%s is told" (buffer-name buffer))))))

(defconst ponteggio-harness-tools-gestures
  (list (mestiere-tool "projects" "The projects of the user, a line each: name and root."
                        (mestiere-harness--schema nil nil)
                        (ponteggio-harness--gesture
                         (lambda (_) (sinopia-ok (ponteggio-strumenti-projects)))))
        (mestiere-tool "open_agent"
                        "Open an agent in a project or directory and tell it what to do first."
                        (mestiere-harness--schema
                         '((where . "A project, as projects gives it, or a path.")
                           (message . "What the agent is told first, as the user would write it.")
                           (agent . "The name of the agent to open; leave it out for the default one."))
                         '("where" "message"))
                        (ponteggio-harness--gesture #'ponteggio-harness-open-agent))
        (mestiere-tool "tell" "Tell an agent you opened something more."
                        (mestiere-harness--schema
                         '((agent . "Its id, as open_agent gives it.")
                           (message . "What it is told."))
                         '("agent" "message"))
                        (ponteggio-harness--gesture #'ponteggio-harness-tell))
        (mestiere-tool "goals" "The goals the user set for you: number, reached or not, what."
                        (mestiere-harness--schema nil nil)
                        (ponteggio-harness--gesture
                         (lambda (_) (sinopia-ok (ponteggio-sessione-goals-text
                                                  (ponteggio-known 'goals))))))
        (mestiere-tool "goal_reached" "Say that a goal of the user is reached, when it is."
                        (mestiere-harness--schema
                         '((number . "The number of the goal, as goals gives it.")) '("number"))
                        (ponteggio-harness--gesture
                         (lambda (arguments)
                           (ponteggio-sessione-reach (current-buffer)
                                                     (alist-get 'number arguments))))))
  "Your gestures, for a model: done at once, on the garzone, without asking.")

(defconst ponteggio-harness-capocantiere
  (mestiere-harness
   (concat "You lead the work in the user's projects, and touch no file yourself.  With "
           "projects you see the projects; with open_agent you open an agent in one and tell "
           "it what to do; with tell you tell an agent you opened more.  Each agent asks the "
           "user itself what it must: you cannot answer for the user.  If the user set goals, "
           "read them with goals, and say each one reached with goal_reached when it is.  At "
           "the end say briefly what you did.")
   ponteggio-harness-tools-gestures)
  "The foreman: it opens garzoni, tells them their work, and follows the goals.")

;;;; The source

(defvar-local ponteggio-harness-source nil
  "The model of this garzone with its harness, a source of Mestiere.")

(defvar-local ponteggio-harness-doing nil
  "What the turn at work is waiting for: the buffer of a call or of a plan.")

(defvar-local ponteggio-harness-said nil
  "What the plan at work said last: the question a person is asked comes before.")

(defvar-local ponteggio-harness-then nil
  "Who takes the answer to what the plan at work asks: a function, or nil.")

(defconst ponteggio-harness-request-options
  '((options ((optionId . "y") (kind . "allow_once"))
             ((optionId . "a") (kind . "allow_always"))
             ((optionId . "n") (kind . "reject_once"))))
  "The options of a question of the harness, as a request of ACP has them.")

(defun ponteggio-harness--told (event)
  "EVENT as the buffer hears it: what is asked has the options one answers with."
  (pcase event
    (`(ask ,id ,question ,_) (mestiere-told-ask id question ponteggio-harness-request-options))
    (_ event)))

(defun ponteggio-harness--or-end (buffer run step)
  "Call STEP, a step of RUN in BUFFER; if it fails the turn ends, and says why.
Emacs calls a step when the model or a command has ended, and what fails there
nobody hears: the garzone would work for ever."
  (condition-case failure (funcall step)
    (error (ponteggio-harness--happens
            buffer (mestiere-news-failed run (format "it could not be done: %s"
                                                     (error-message-string failure)))))))

(defun ponteggio-harness--happens (buffer news)
  "NEWS happens to the garzone in BUFFER: do what is to be done.
Nil if there is nothing: when it is a gesture, the garzone does not take it."
  (when (buffer-live-p buffer)
    (pcase-let ((`(,source . ,moves)
                 (mestiere-after (buffer-local-value 'ponteggio-harness-source buffer) news)))
      ;; Before the moves: to do one can make something else happen.
      (with-current-buffer buffer (setq-local ponteggio-harness-source source))
      (ponteggio-harness--or-end
       buffer (mestiere-run source)
       (lambda ()
         (seq-do (lambda (move)
                   (pcase-exhaustive move
                     (`(tell ,event)
                      (ponteggio-sessione-event buffer (ponteggio-harness--told event)))
                     (`(send ,run (call ,messages)) (ponteggio-harness--call buffer run messages))
                     (`(send ,run (do ,call ,always)) (ponteggio-harness--do buffer run call always))
                     (`(send ,_ (pass ,_ ,yes)) (ponteggio-harness--pass buffer yes))
                     (`(drop) (with-current-buffer buffer (ponteggio-harness--drop)))))
                 moves)))
      moves)))

;;;; The effect

(defun ponteggio-harness--key (url)
  "The secret of the service at URL, from `auth-source'; nil on this machine."
  (let ((host (url-host (url-generic-parse-url url))))
    (unless (member host '("localhost" "127.0.0.1" "::1"))
      (when-let* ((key (auth-source-pick-first-password :host host)))
        (sinopia-secret host key)))))

(defun ponteggio-harness--agents-text (folder)
  "The text of AGENTS.md of FOLDER, or nil."
  (let ((file (expand-file-name "AGENTS.md" folder)))
    (and (file-readable-p file)
         (with-temp-buffer (insert-file-contents file) (buffer-string)))))

(defun ponteggio-harness--drop ()
  "Drop what the garzone one is on waits for: a call to the model, or a plan.
Of a plan, its command is killed."
  (let ((doing ponteggio-harness-doing))
    (setq-local ponteggio-harness-doing nil)
    (setq-local ponteggio-harness-then nil)
    (when (buffer-live-p doing)
      (when (get-buffer-process doing) (delete-process (get-buffer-process doing)))
      (kill-buffer doing))))

(defun ponteggio-harness--close ()
  "Drop what the garzone one is on waits for, as its buffer is closed.
Its turn is over first, and nobody is told: a call that is dropped says that it
has failed."
  (setq-local ponteggio-harness-source
              (car (mestiere-after ponteggio-harness-source (mestiere-news-stop))))
  (ponteggio-harness--drop))

(defun ponteggio-harness--answer (status)
  "The answer of the model in the current buffer, the one of a call, after STATUS.
Parsed into alists and lists, or (err TEXT)."
  (pcase (plist-get status :error)
    ((and failure (pred identity))
     (sinopia-err (format "The model could not be reached: %s%s" (cdr failure)
                          (if (bound-and-true-p url-http-end-of-headers)
                              (concat " " (mestiere-brief
                                           (buffer-substring url-http-end-of-headers (point-max))))
                            ""))))
    (_ (pcase (sinopia-try (lambda () (json-parse-string
                                       (decode-coding-string
                                        (buffer-substring (or (bound-and-true-p
                                                               url-http-end-of-headers)
                                                              (point-min))
                                                          (point-max))
                                        'utf-8)
                                       :object-type 'alist :array-type 'list
                                       :null-object nil :false-object nil)))
         (`(ok ,answer) (sinopia-ok answer))
         (_ (sinopia-err "The model answered no JSON."))))))

(defun ponteggio-harness--call (buffer run messages)
  "Call the model of BUFFER with MESSAGES, the conversation, for RUN."
  (with-current-buffer buffer
    (pcase-let* ((model (ponteggio-harness-model ponteggio-buffer-what))
                 (`(,url ,headers ,body)
                  (mestiere-harness-request model messages (ponteggio-harness--key (nth 1 model))))
                 (url-request-method "POST")
                 (url-request-extra-headers (mestiere-harness--open headers))
                 (url-request-data body))
      (setq-local ponteggio-harness-doing
                  (url-retrieve
                   url
                   (lambda (status)
                     (let ((answer (ponteggio-harness--answer status)))
                       (kill-buffer (current-buffer))
                       (ponteggio-harness--or-end
                        buffer run
                        (lambda ()
                          (ponteggio-harness--happens
                           buffer (pcase (pcase answer
                                           (`(ok ,answer) (mestiere-harness-read answer))
                                           (failed failed))
                                    (`(ok ,heard) (mestiere-news-came run (cons 'heard heard)))
                                    (`(err ,why) (mestiere-news-failed run why))))))))
                   nil t t)))))

(defun ponteggio-harness--do (buffer run call always)
  "Do CALL, of the model of BUFFER, for RUN.
What is in ALWAYS was given leave for, and is not asked."
  (let ((gave (lambda (ok text)
                (ponteggio-harness--happens buffer (mestiere-news-came run (list 'gave ok text))))))
    ;; In the garzone: a gesture is done on it as its plan is made.
    (with-current-buffer buffer
      (pcase (mestiere-harness-plan (nth 3 (ponteggio-harness-model ponteggio-buffer-what))
                                    call default-directory)
        (`(err ,text) (funcall gave nil text))
        (`(ok ,plan)
         (let ((work (sinopia-effect-perform-later
                      (mestiere-harness-guard plan always)
                      (pcase-lambda (`(,out ,_ ,code ,_)) (funcall gave (equal code 0) out))
                      (lambda (kind text)
                        (when (and (eq kind 'say) (buffer-live-p buffer))
                          (with-current-buffer buffer
                            (setq-local ponteggio-harness-said (string-trim text)))))
                      (lambda (then) (ponteggio-harness--ask buffer run then)))))
           ;; A plan that only reads is over by now, and the turn waits for what follows.
           (when (buffer-live-p work)
             (setq-local ponteggio-harness-doing work))))))))

(defun ponteggio-harness--ask (buffer run then)
  "Ask the user, in BUFFER, what the plan of RUN said last; THEN takes the answer."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq-local ponteggio-harness-then then)
      (ponteggio-harness--happens
       buffer (mestiere-news-came run (list 'asks (format "ask-%x" (random most-positive-fixnum))
                                            ponteggio-harness-said
                                            (mestiere-harness-always-of ponteggio-harness-said)))))))

(defun ponteggio-harness--pass (buffer yes)
  "Give YES, `always' or nil to the plan at work in BUFFER, which asks for it."
  (let ((then (buffer-local-value 'ponteggio-harness-then buffer)))
    (with-current-buffer buffer (setq-local ponteggio-harness-then nil))
    (funcall then (sinopia-ok (pcase yes ('always "a") ('nil "n") (_ "y"))))))

;;;; The channel

(cl-defmethod ponteggio-canale-tells ((_channel (head model)))
  "What the loop of Mestiere tells."
  (mestiere-tells (mestiere-loop "")))

(cl-defmethod ponteggio-canale-run ((channel (head model)) buffer)
  "Begin the garzone BUFFER is with its model, CHANNEL: a new conversation.
There is no process: the garzone is ready at once."
  (with-current-buffer buffer
    (setq-local ponteggio-harness-source
                (mestiere-loop (mestiere-harness-system
                                (nth 3 channel) default-directory
                                (ponteggio-harness--agents-text default-directory))))
    (add-hook 'kill-buffer-hook #'ponteggio-harness--close nil t)
    (ponteggio-state-begin buffer)
    (ponteggio-harness--happens buffer (mestiere-news-begin))))

(cl-defmethod ponteggio-canale-say ((_channel (head model)) buffer text)
  "Say TEXT to the model of the garzone BUFFER is, and begin a turn."
  (unless (ponteggio-harness--happens buffer (mestiere-news-say text))
    (user-error "The model is in a turn: wait for it")))

(cl-defmethod ponteggio-canale-answer ((_channel (head model)) buffer ask yes)
  "Answer ASK, what the garzone BUFFER asks: YES, `always', or nil for no."
  (unless (ponteggio-harness--happens buffer (mestiere-news-answer (nth 1 ask) yes))
    (user-error "It asks this no more")))

(cl-defmethod ponteggio-canale-stop ((_channel (head model)) buffer)
  "Stop the turn of the garzone BUFFER is: what it waits for is dropped."
  (ponteggio-harness--happens buffer (mestiere-news-stop)))

(provide 'ponteggio-harness)
;;; ponteggio-harness.el ends here
