;;; ponteggio-harness.el --- Ponteggio's own harness: a model, a prompt, tools  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; Claude Code and Qwen Code are someone else's harness under the buffer: their prompt, their
;; tools, their leave, and Ponteggio reads what they tell.  Here Ponteggio is the harness.  An
;; agent is a model with a harness, `ponteggio-model': where the model is, its name, and the
;; harness, a prompt and tools, `ponteggio-harness'.  The same model with two harnesses is two
;; agents, and a harness goes with any model.
;;
;; It is a garzone of the text channel like the others: the buffer, its keys, its state, the
;; line and the list are those of `ponteggio-sessione', and its events are `ponteggio-told'.
;; Only where they come from changes: not from an agent that speaks ACP, but from the loop
;; here.  What you say joins the conversation and the model is called; what it answers is text,
;; calls of tools, or both.  Each call is a plan of Sinopia, done without waiting
;; (`sinopia-effect-perform-later'), and what it printed goes back to the model, which is
;; called again.  An answer without calls ends the turn.
;;
;; The model is spoken to in one language, the chat completions of OpenAI with tools: that of
;; llama-server, Ollama, vLLM and many services.  A tool is a value, `ponteggio-tool': a name, a
;; description and a schema for the model, and a pure function from its arguments to a plan.
;; What changes the world is known by the constructor of the plan, whoever wrote the tool.
;;
;; From the arguments to the plan, from an answer to the events: values, tested without a model
;; and without a disk.  `ponteggio-harness--call' and `ponteggio-harness--do' are the effect.
;; shortcut: the answer is shown whole when the model is done, not in pieces as it writes; when
;; the loop works (design, grade 5).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url)
(require 'auth-source)
(require 'mestiere-harness)
(require 'sinopia-sum)
(require 'sinopia-effect)
(require 'ponteggio-pontata)
(require 'ponteggio-sessione)
(require 'ponteggio-strumenti)

;;;; Of the kit, by the names they have here

(defalias 'ponteggio-tool #'mestiere-tool)
(defalias 'ponteggio-harness #'mestiere-harness)
(defconst ponteggio-harness-most mestiere-harness-most "`mestiere-harness-most', of the kit.")
(defalias 'ponteggio-harness-cut #'mestiere-harness-cut)
(defalias 'ponteggio-harness-inside #'mestiere-harness-inside)
(defalias 'ponteggio-harness--told #'mestiere-harness--told)
(defalias 'ponteggio-harness--found #'mestiere-harness--found)
(defalias 'ponteggio-harness--within #'mestiere-harness--within)
(defalias 'ponteggio-harness-read-file #'mestiere-harness-read-file)
(defalias 'ponteggio-harness-list-files #'mestiere-harness-list-files)
(defalias 'ponteggio-harness-search #'mestiere-harness-search)
(defalias 'ponteggio-harness--schema #'mestiere-harness--schema)
(defconst ponteggio-harness-tools-reading mestiere-harness-tools-reading "`mestiere-harness-tools-reading', of the kit.")
(defalias 'ponteggio-harness-write-file #'mestiere-harness-write-file)
(defalias 'ponteggio-harness-edit #'mestiere-harness-edit)
(defalias 'ponteggio-harness-edit-file #'mestiere-harness-edit-file)
(defalias 'ponteggio-harness-run-command #'mestiere-harness-run-command)
(defconst ponteggio-harness-tools-changing mestiere-harness-tools-changing "`mestiere-harness-tools-changing', of the kit.")
(defconst ponteggio-harness-lettore mestiere-harness-lettore "`mestiere-harness-lettore', of the kit.")
(defconst ponteggio-harness-operaio mestiere-harness-operaio "`mestiere-harness-operaio', of the kit.")
(defalias 'ponteggio-harness--word #'mestiere-harness--word)
(defalias 'ponteggio-harness--through #'mestiere-harness--through)
(defalias 'ponteggio-harness-question #'mestiere-harness-question)
(defconst ponteggio-harness-runners mestiere-harness-runners "`mestiere-harness-runners', of the kit.")
(defalias 'ponteggio-harness-always-of #'mestiere-harness-always-of)
(defalias 'ponteggio-harness-guard #'mestiere-harness-guard)
(defalias 'ponteggio-harness-system #'mestiere-harness-system)
(defalias 'ponteggio-harness-request #'mestiere-harness-request)
(defalias 'ponteggio-harness--open #'mestiere-harness--open)
(defalias 'ponteggio-harness-read #'mestiere-harness-read)
(defalias 'ponteggio-harness-plan #'mestiere-harness-plan)


;;;; Values

(defun ponteggio-model (url name harness)
  "An agent of `ponteggio-agents' that is a model NAME at URL, with HARNESS.
URL is where the chat completions of OpenAI are, without the last part, as
\"http://localhost:11434/v1\".  It opens in the text channel only."
  (ponteggio-agent nil nil nil (list 'model url name harness)))

(defun ponteggio-harness-model (what)
  "The model of WHAT, a garzone of the text channel, or nil if its agent is none."
  (pcase (and (ponteggio-text-p what) (ponteggio-garzone--agent what))
    (`(agent ,_ ,_ ,_ ,(and model `(model . ,_))) model)))

;;;; The tools of a folder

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
  (list (ponteggio-tool "projects" "The projects of the user, a line each: name and root."
                        (ponteggio-harness--schema nil nil)
                        (ponteggio-harness--gesture
                         (lambda (_) (sinopia-ok (ponteggio-strumenti-projects)))))
        (ponteggio-tool "open_agent"
                        "Open an agent in a project or directory and tell it what to do first."
                        (ponteggio-harness--schema
                         '((where . "A project, as projects gives it, or a path.")
                           (message . "What the agent is told first, as the user would write it.")
                           (agent . "The name of the agent to open; leave it out for the default one."))
                         '("where" "message"))
                        (ponteggio-harness--gesture #'ponteggio-harness-open-agent))
        (ponteggio-tool "tell" "Tell an agent you opened something more."
                        (ponteggio-harness--schema
                         '((agent . "Its id, as open_agent gives it.")
                           (message . "What it is told."))
                         '("agent" "message"))
                        (ponteggio-harness--gesture #'ponteggio-harness-tell))
        (ponteggio-tool "goals" "The goals the user set for you: number, reached or not, what."
                        (ponteggio-harness--schema nil nil)
                        (ponteggio-harness--gesture
                         (lambda (_) (sinopia-ok (ponteggio-sessione-goals-text
                                                  (ponteggio-known 'goals))))))
        (ponteggio-tool "goal_reached" "Say that a goal of the user is reached, when it is."
                        (ponteggio-harness--schema
                         '((number . "The number of the goal, as goals gives it.")) '("number"))
                        (ponteggio-harness--gesture
                         (lambda (arguments)
                           (ponteggio-sessione-reach (current-buffer)
                                                     (alist-get 'number arguments))))))
  "Your gestures, for a model: done at once, on the garzone, without asking.")

(defconst ponteggio-harness-capocantiere
  (ponteggio-harness
   (concat "You lead the work in the user's projects, and touch no file yourself.  With "
           "projects you see the projects; with open_agent you open an agent in one and tell "
           "it what to do; with tell you tell an agent you opened more.  Each agent asks the "
           "user itself what it must: you cannot answer for the user.  If the user set goals, "
           "read them with goals, and say each one reached with goal_reached when it is.  At "
           "the end say briefly what you did.")
   ponteggio-harness-tools-gestures)
  "The foreman: it opens garzoni, tells them their work, and follows the goals.")

;;;; Leave, by the kind of the effect

;;;; The language of the model

;;;; The effect

(defvar-local ponteggio-harness-messages nil
  "The conversation of this garzone with its model, as the model wants it.")

(defvar-local ponteggio-harness-turn nil
  "The turn at work, a value of its own; nil when none is.
What comes back from the model or from a tool for another turn is dropped.")

(defvar-local ponteggio-harness-doing nil
  "What the turn at work is waiting for: the buffer of a call or of a plan.")

(defvar-local ponteggio-harness-always nil
  "What the user said always to in this garzone, while it lives.")

(defvar-local ponteggio-harness-said nil
  "What the plan at work said last: the question a person is asked comes before.")

(defvar-local ponteggio-harness-asking nil
  "What is asked and not answered: (ID QUESTION THEN), THEN takes the answer.")

(defconst ponteggio-harness-request-options
  '((options ((optionId . "y") (kind . "allow_once"))
             ((optionId . "a") (kind . "allow_always"))
             ((optionId . "n") (kind . "reject_once"))))
  "The options of a question of the harness, as a request of ACP has them.")

(defconst ponteggio-harness-steps 25
  "The most times a turn calls the model: a small model can go round forever.")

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

(cl-defmethod ponteggio-canale-tells ((_channel (head model)))
  "What the loop tells."
  '(ready said reply use result note ask answered done))

(cl-defmethod ponteggio-canale-run ((channel (head model)) buffer)
  "Begin the garzone BUFFER is with its model, CHANNEL: a new conversation.
There is no process: the garzone is ready at once."
  (with-current-buffer buffer
    (pcase-let ((`(model ,_ ,_ ,harness) channel))
      (setq-local ponteggio-harness-messages
                  (list `((role . "system")
                          (content . ,(ponteggio-harness-system
                                       harness default-directory
                                       (ponteggio-harness--agents-text default-directory)))))))
    (add-hook 'kill-buffer-hook #'ponteggio-harness--drop nil t)
    (ponteggio-state-begin buffer)
    (ponteggio-sessione-event buffer (ponteggio-told-ready nil nil))))

(cl-defmethod ponteggio-canale-say ((_channel (head model)) buffer text)
  "Say TEXT to the model of the garzone BUFFER is, and begin a turn."
  (with-current-buffer buffer
    (let ((turn (list 'turn)))
      (setq-local ponteggio-harness-turn turn)
      (setq-local ponteggio-harness-messages
                  (append ponteggio-harness-messages `(((role . "user") (content . ,text)))))
      (ponteggio-sessione-event buffer (ponteggio-told-said text))
      (ponteggio-harness--call buffer turn ponteggio-harness-steps))))

(defun ponteggio-harness--ours (buffer turn)
  "Whether TURN is still the turn at work in BUFFER."
  (and (buffer-live-p buffer) (eq (buffer-local-value 'ponteggio-harness-turn buffer) turn)))

(defun ponteggio-harness--drop ()
  "Drop the turn of the garzone one is on, and what it waits for.
That is a call to the model, or a plan and its command."
  (let ((doing ponteggio-harness-doing))
    (setq-local ponteggio-harness-turn nil)
    (setq-local ponteggio-harness-doing nil)
    (setq-local ponteggio-harness-asking nil)
    (when (buffer-live-p doing)
      (when (get-buffer-process doing) (delete-process (get-buffer-process doing)))
      (kill-buffer doing))))

(defun ponteggio-harness--or-end (buffer turn step)
  "Call STEP, a step of TURN in BUFFER; if it fails the turn ends, and says why.
Emacs calls a step when the model or a command has ended, and what fails there
nobody hears: the garzone would work for ever."
  (condition-case failure (funcall step)
    (error (ponteggio-harness--end buffer turn nil (format "it could not be done: %s"
                                                           (error-message-string failure))))))

(defun ponteggio-harness--end (buffer turn ok &optional note)
  "End TURN of BUFFER, well if OK, after NOTE if given."
  (when (ponteggio-harness--ours buffer turn)
    (let ((asking (buffer-local-value 'ponteggio-harness-asking buffer)))
      (with-current-buffer buffer (ponteggio-harness--drop))
      (when asking (ponteggio-sessione-event buffer (ponteggio-told-answered (car asking) nil))))
    (when note (ponteggio-sessione-event buffer (ponteggio-told-note note)))
    (ponteggio-sessione-event buffer (ponteggio-told-done ok))))

(defun ponteggio-harness--answer (status)
  "The answer of the model in the current buffer, the one of a call, after STATUS.
Parsed into alists and lists, or (err TEXT)."
  (pcase (plist-get status :error)
    ((and failure (pred identity))
     (sinopia-err (format "The model could not be reached: %s%s" (cdr failure)
                          (if (bound-and-true-p url-http-end-of-headers)
                              (concat " " (ponteggio-brief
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

(defun ponteggio-harness--call (buffer turn steps)
  "Call the model of BUFFER for TURN, with the conversation as it is.
STEPS is how many more times the turn may call it."
  (if (<= steps 0)
      (ponteggio-harness--end buffer turn nil "the model went round too long: the turn ends")
    (with-current-buffer buffer
      (pcase-let* ((model (ponteggio-harness-model ponteggio-buffer-what))
                   (`(,url ,headers ,body)
                    (ponteggio-harness-request model ponteggio-harness-messages
                                               (ponteggio-harness--key (nth 1 model))))
                   (url-request-method "POST")
                   (url-request-extra-headers (ponteggio-harness--open headers))
                   (url-request-data body))
        (setq-local ponteggio-harness-doing
                    (url-retrieve
                     url
                     (lambda (status)
                       (let ((answer (ponteggio-harness--answer status)))
                         (kill-buffer (current-buffer))
                         (when (ponteggio-harness--ours buffer turn)
                           (ponteggio-harness--or-end
                            buffer turn
                            (lambda () (ponteggio-harness--hear buffer turn answer steps))))))
                     nil t t))))))

(defun ponteggio-harness--hear (buffer turn answer steps)
  "Go on with TURN of BUFFER after ANSWER of the model, a result.
STEPS is how many more times the turn may call it."
  (pcase (pcase answer
           (`(ok ,answer) (ponteggio-harness-read answer))
           (failed failed))
    (`(err ,text) (ponteggio-harness--end buffer turn nil text))
    (`(ok (,events ,calls ,message))
     (seq-do (lambda (event) (ponteggio-sessione-event buffer event)) events)
     (if calls
         (ponteggio-harness--do buffer turn calls message nil steps)
       (with-current-buffer buffer
         (setq-local ponteggio-harness-messages
                     (append ponteggio-harness-messages (list message))))
       (ponteggio-harness--end buffer turn t)))))

(defun ponteggio-harness--do (buffer turn calls message told steps)
  "Do CALLS of the model of BUFFER, in order, for TURN; then call it again.
MESSAGE is the answer that made them, TOLD what the ones done gave, in order.
The conversation takes the answer and all it gave at once, when all is done:
a turn stopped in between leaves no call without its answer."
  (pcase calls
    ('nil
     (with-current-buffer buffer
       (setq-local ponteggio-harness-messages
                   (append ponteggio-harness-messages (list message) told)))
     (ponteggio-harness--call buffer turn (1- steps)))
    (`((,id ,name ,_) . ,rest)
     (let* ((harness (nth 3 (ponteggio-harness-model (buffer-local-value 'ponteggio-buffer-what
                                                                         buffer))))
            (answered (lambda (ok text)
                        (when (ponteggio-harness--ours buffer turn)
                          (ponteggio-harness--or-end
                           buffer turn
                           (lambda ()
                             (ponteggio-sessione-event buffer (ponteggio-told-result ok text))
                             (ponteggio-harness--do
                              buffer turn rest message
                              (append told `(((role . "tool") (tool_call_id . ,id) (name . ,name)
                                              (content . ,text))))
                              steps)))))))
       ;; In the garzone: a gesture is done on it as its plan is made.
       (pcase (with-current-buffer buffer
                (ponteggio-harness-plan harness (car calls) default-directory))
         (`(err ,text) (funcall answered nil text))
         (`(ok ,plan)
          (with-current-buffer buffer
            (let ((work (sinopia-effect-perform-later
                         (ponteggio-harness-guard plan ponteggio-harness-always)
                         (pcase-lambda (`(,out ,_ ,code ,_))
                           (funcall answered (equal code 0) out))
                         (lambda (kind text)
                           (when (and (eq kind 'say) (buffer-live-p buffer))
                             (with-current-buffer buffer
                               (setq-local ponteggio-harness-said (string-trim text)))))
                         (lambda (then) (ponteggio-harness--ask buffer turn then)))))
              ;; A plan that only reads is over by now, and the turn waits for what follows.
              (when (buffer-live-p work)
                (setq-local ponteggio-harness-doing work))))))))))

(defun ponteggio-harness--ask (buffer turn then)
  "Ask the user, in BUFFER, what the plan of TURN said last; THEN takes the answer.
The question is a request like those of an agent: the garzone waits, the line
says so, and one answers it as any other."
  (when (ponteggio-harness--ours buffer turn)
    (let ((id (format "ask-%x" (random most-positive-fixnum)))
          (question (buffer-local-value 'ponteggio-harness-said buffer)))
      (with-current-buffer buffer
        (setq-local ponteggio-harness-asking (list id question then)))
      (ponteggio-sessione-event
       buffer (ponteggio-told-ask id question ponteggio-harness-request-options)))))

(cl-defmethod ponteggio-canale-answer ((_channel (head model)) buffer _ask yes)
  "Answer what the garzone BUFFER asks: YES, `always', or nil for no."
  (pcase (buffer-local-value 'ponteggio-harness-asking buffer)
    (`(,id ,question ,then)
     (with-current-buffer buffer
       (setq-local ponteggio-harness-asking nil)
       (when (eq yes 'always)
         (setq-local ponteggio-harness-always
                     (cons (ponteggio-harness-always-of question) ponteggio-harness-always))))
     (ponteggio-sessione-event buffer (ponteggio-told-answered id yes))
     (let ((turn (buffer-local-value 'ponteggio-harness-turn buffer)))
       ;; What the plan does next is done here, in this command: if it fails, the turn ends.
       (ponteggio-harness--or-end
        buffer turn
        (lambda () (funcall then (sinopia-ok (pcase yes ('always "a") ('nil "n") (_ "y"))))))))))

(cl-defmethod ponteggio-canale-stop ((_channel (head model)) buffer)
  "Stop the turn of the garzone BUFFER is: what it waits for is dropped."
  (with-current-buffer buffer
    (ponteggio-harness--end buffer ponteggio-harness-turn t "you stopped the turn")))

(provide 'ponteggio-harness)
;;; ponteggio-harness.el ends here
