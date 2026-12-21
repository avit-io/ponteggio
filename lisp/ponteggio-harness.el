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

(require 'seq)
(require 'subr-x)
(require 'url)
(require 'auth-source)
(require 'sinopia-sum)
(require 'sinopia-effect)
(require 'ponteggio-pontata)
(require 'ponteggio-sessione)

;;;; Values

(defun ponteggio-tool (name description schema plan)
  "A tool a model can call: NAME and DESCRIPTION, strings, and SCHEMA.
SCHEMA is the JSON schema of its arguments, as `json-serialize' takes it.  PLAN
takes the arguments, an alist, and the folder the garzone works in, and gives
\(ok PLAN), a plan of Sinopia that prints with `out' what the model is told, or
\(err TEXT), which the model is told instead, and nothing is done."
  (list 'tool name description schema plan))

(defun ponteggio-harness (prompt tools)
  "A harness: who the model is, PROMPT, and what it can touch, TOOLS.
TOOLS are `ponteggio-tool's."
  (list 'harness prompt tools))

(defun ponteggio-model (url name harness)
  "An agent of `ponteggio-agents' that is a model NAME at URL, with HARNESS.
URL is where the chat completions of OpenAI are, without the last part, as
\"http://localhost:11434/v1\".  It opens in the text channel only."
  (ponteggio-agent nil nil nil (list 'model url name harness)))

(defun ponteggio-harness-model (what)
  "The model of WHAT, a garzone of the text channel, or nil if its agent is none."
  (pcase (and (eq (car-safe what) 'sessione) (ponteggio-garzone--agent what))
    (`(agent ,_ ,_ ,_ ,(and model `(model . ,_))) model)))

;;;; The tools of a folder

(defconst ponteggio-harness-most 16000
  "The most characters of what a tool printed that the model is told.")

(defun ponteggio-harness-cut (text)
  "TEXT as the model is told it: at most `ponteggio-harness-most' characters."
  ;; shortcut: a long file is cut, not paged; a tool that reads a part when models want it.
  (if (> (length text) ponteggio-harness-most)
      (format "%s\n[cut: %d more characters]" (substring text 0 ponteggio-harness-most)
              (- (length text) ponteggio-harness-most))
    text))

(defun ponteggio-harness-inside (folder path)
  "PATH, relative to FOLDER, as an absolute name if it is inside FOLDER; or nil.
A link that leads out of FOLDER is out of it."
  (let* ((root (file-truename (file-name-as-directory folder)))
         (file (file-truename (expand-file-name (or path ".") root))))
    (and (or (file-equal-p file root) (file-in-directory-p file root)) file)))

(defun ponteggio-harness--told (result)
  "What the model is told of RESULT, of a command: what it printed, or why not."
  (pcase result
    (`(ok ,output) (ponteggio-harness-cut output))
    (`(err (exit 1 "" "")) "Nothing found.")
    (`(err (exit ,code ,output ,error))
     (ponteggio-harness-cut (format "It failed (%d).\n%s%s" code output error)))
    (`(err ,reason) (format "It could not be done: %S" reason))))

(defun ponteggio-harness--within (arguments folder then)
  "The plan THEN gives of the path in ARGUMENTS, if it is inside FOLDER.
A path outside is an error the model is told, and no plan."
  (let ((path (alist-get 'path arguments)))
    (if-let* ((file (ponteggio-harness-inside folder path)))
        (sinopia-ok (funcall then file))
      (sinopia-err (format "%s is not inside the folder you work in." path)))))

(defun ponteggio-harness-read-file (arguments folder)
  "The plan of the tool read_file: the text of the file the ARGUMENTS name."
  (ponteggio-harness--within
   arguments folder
   (lambda (file)
     (list (sinopia-effect-read
            file (lambda (read)
                   (list (sinopia-effect-out
                          (pcase read
                            (`(ok ,text) (ponteggio-harness-cut text))
                            (_ (format "No file %s." (alist-get 'path arguments))))))))))))

(defun ponteggio-harness-list-files (arguments folder)
  "The plan of the tool list_files: the files under the path the ARGUMENTS name.
As git sees them, without what it ignores: rg --files."
  (ponteggio-harness--within
   arguments folder
   (lambda (file)
     (list (sinopia-effect-ask (list "rg" "--files" "--sort" "path" file)
                               (lambda (result)
                                 (list (sinopia-effect-out
                                        (string-replace (file-name-as-directory
                                                         (file-truename folder))
                                                        "" (ponteggio-harness--told result))))))))))

(defun ponteggio-harness-search (arguments folder)
  "The plan of the tool search: the lines that match the pattern of ARGUMENTS.
Under the path they name, or the whole folder: rg -n."
  (let ((pattern (alist-get 'pattern arguments)))
    (if (not (and (stringp pattern) (not (string-empty-p pattern))))
        (sinopia-err "Say a pattern to search.")
      (ponteggio-harness--within
       arguments folder
       (lambda (file)
         (list (sinopia-effect-ask (list "rg" "-n" "--sort" "path" "--" pattern file)
                                   (lambda (result)
                                     (list (sinopia-effect-out
                                            (string-replace (file-name-as-directory
                                                             (file-truename folder))
                                                            "" (ponteggio-harness--told result))))))))))))

(defun ponteggio-harness--schema (properties required)
  "The schema of arguments with PROPERTIES, (NAME . DESCRIPTION), REQUIRED names."
  `((type . "object")
    (properties . ,(seq-map (pcase-lambda (`(,name . ,description))
                              `(,name (type . "string") (description . ,description)))
                            properties))
    (required . ,(vconcat required))))

(defconst ponteggio-harness-tools-reading
  (list (ponteggio-tool "read_file" "Read a file of the folder you work in."
                        (ponteggio-harness--schema
                         '((path . "The file, relative to the folder.")) '("path"))
                        #'ponteggio-harness-read-file)
        (ponteggio-tool "list_files" "List the files of the folder, or of a folder in it."
                        (ponteggio-harness--schema
                         '((path . "A folder, relative to the folder; the whole folder if not given."))
                         nil)
                        #'ponteggio-harness-list-files)
        (ponteggio-tool "search" "Search the lines of the files that match a regular expression."
                        (ponteggio-harness--schema
                         '((pattern . "A regular expression, as ripgrep takes it.")
                           (path . "A file or a folder to search in; the whole folder if not given."))
                         '("pattern"))
                        #'ponteggio-harness-search))
  "The tools that read the folder a garzone works in, and change nothing.")

(defconst ponteggio-harness-lettore
  (ponteggio-harness
   (concat "You answer questions about the code in the folder you work in.  You can list, "
           "search and read its files with your tools; you cannot change anything.  Look "
           "before you answer, say in which file you found what you say, and be brief.")
   ponteggio-harness-tools-reading)
  "The reader: it answers on the code, and changes nothing, so it never asks.")

;;;; The language of the model

(defun ponteggio-harness-system (harness folder agents)
  "What the model is told first: the prompt of HARNESS, FOLDER, and AGENTS.
AGENTS is the text of AGENTS.md of the folder, or nil."
  (concat (nth 1 harness)
          (format "\n\nThe folder you work in is %s." folder)
          (if agents (concat "\n\nThe instructions of the project, AGENTS.md:\n\n" agents) "")))

(defun ponteggio-harness-request (model messages key)
  "What is sent to MODEL for MESSAGES: (URL HEADERS BODY).
MESSAGES are those of the conversation, as the model wants them.  KEY, if
given, is the secret that opens the service.  BODY is a string of UTF-8."
  (pcase-let ((`(model ,url ,name (harness ,_ ,tools)) model))
    (list (concat (string-remove-suffix "/" url) "/chat/completions")
          (append '(("Content-Type" . "application/json"))
                  (and key (list (cons "Authorization" (concat "Bearer " key)))))
          (encode-coding-string
           (json-serialize
            `((model . ,name)
              (messages . ,(vconcat messages))
              (stream . :false)
              ,@(and tools
                     `((tools . ,(vconcat
                                  (seq-map (pcase-lambda (`(tool ,name ,description ,schema ,_))
                                             `((type . "function")
                                               (function (name . ,name)
                                                         (description . ,description)
                                                         (parameters . ,schema))))
                                           tools)))))))
           'utf-8))))

(defun ponteggio-harness-read (answer)
  "What ANSWER of the model says: (EVENTS CALLS MESSAGE), or (err TEXT).
ANSWER is the JSON of the chat completion, parsed into alists and lists.
EVENTS are the `ponteggio-told' of its text and of the tools it uses; CALLS
each (ID NAME ARGUMENTS), ARGUMENTS the JSON text; MESSAGE is the answer as
it goes back into the conversation.  What the model thinks is not read."
  (pcase (alist-get 'message (car (alist-get 'choices answer)))
    ('nil (sinopia-err (format "The model answered no message: %s"
                               (or (alist-get 'message (alist-get 'error answer))
                                   (ponteggio-sessione--brief (format "%S" answer))))))
    (message
     (let* ((text (or (alist-get 'content message) ""))
            (calls (seq-map (lambda (call)
                              (let ((function (alist-get 'function call)))
                                (list (alist-get 'id call) (alist-get 'name function)
                                      (or (alist-get 'arguments function) "{}"))))
                            (alist-get 'tool_calls message))))
       (sinopia-ok
        (list (append (and (not (string-blank-p text))
                           (list (ponteggio-told-reply (string-trim text))))
                      (seq-map (pcase-lambda (`(,_ ,name ,arguments))
                                 (ponteggio-told-use name (if (equal arguments "{}") "" arguments)))
                               calls))
              calls
              `((role . "assistant") (content . ,text)
                ,@(and calls
                       `((tool_calls . ,(vconcat
                                         (seq-map (pcase-lambda (`(,id ,name ,arguments))
                                                    `((id . ,id) (type . "function")
                                                      (function (name . ,name)
                                                                (arguments . ,arguments))))
                                                  calls))))))))))))

(defun ponteggio-harness-plan (harness call folder)
  "The plan of CALL, (ID NAME ARGUMENTS), with HARNESS, in FOLDER.
\(ok PLAN), or (err TEXT): a tool the harness has not, or arguments that are no
JSON, are an error the model is told."
  (pcase-let ((`(,_ ,name ,arguments) call)
              (`(harness ,_ ,tools) harness))
    (pcase (seq-find (lambda (tool) (equal (nth 1 tool) name)) tools)
      ('nil (sinopia-err (format "You have no tool %s." name)))
      (`(tool ,_ ,_ ,_ ,plan)
       (pcase (sinopia-try (lambda () (json-parse-string arguments :object-type 'alist
                                                         :null-object nil :false-object nil)))
         (`(ok ,(and parsed (pred listp))) (funcall plan parsed folder))
         (_ (sinopia-err (format "The arguments of %s are no JSON object: %s" name arguments))))))))

;;;; The effect

(defvar-local ponteggio-harness-messages nil
  "The conversation of this garzone with its model, as the model wants it.")

(defvar-local ponteggio-harness-turn nil
  "The turn at work, a value of its own; nil when none is.
What comes back from the model or from a tool for another turn is dropped.")

(defvar-local ponteggio-harness-doing nil
  "What the turn at work is waiting for: the buffer of a call or of a plan.")

(defconst ponteggio-harness-steps 25
  "The most times a turn calls the model: a small model can go round forever.")

(defun ponteggio-harness--key (url)
  "The secret of the service at URL, from `auth-source'; nil on this machine."
  (let ((host (url-host (url-generic-parse-url url))))
    (unless (member host '("localhost" "127.0.0.1" "::1"))
      (auth-source-pick-first-password :host host))))

(defun ponteggio-harness--agents-text (folder)
  "The text of AGENTS.md of FOLDER, or nil."
  (let ((file (expand-file-name "AGENTS.md" folder)))
    (and (file-readable-p file)
         (with-temp-buffer (insert-file-contents file) (buffer-string)))))

(defun ponteggio-harness-run (buffer)
  "Begin the garzone BUFFER is with its model: a new conversation.
There is no process: the garzone is ready at once."
  (with-current-buffer buffer
    (when ponteggio-harness-turn
      (user-error "The model is in a turn: C-c C-c stops it"))
    (pcase-let ((`(model ,_ ,_ ,harness) (ponteggio-harness-model ponteggio-buffer-what)))
      (setq-local ponteggio-harness-messages
                  (list `((role . "system")
                          (content . ,(ponteggio-harness-system
                                       harness default-directory
                                       (ponteggio-harness--agents-text default-directory)))))))
    (setq-local ponteggio-sessione-pending nil)
    (ponteggio-state-set buffer (ponteggio-state-idle))
    (ponteggio-sessione-event buffer (ponteggio-told-ready nil nil))
    buffer))

(defun ponteggio-harness-say (buffer text)
  "Say TEXT to the model of the garzone BUFFER is, and begin a turn."
  (with-current-buffer buffer
    (when ponteggio-harness-turn
      (user-error "The model is in a turn: wait for it, or C-c C-c stops it"))
    (let ((turn (list 'turn)))
      (setq-local ponteggio-harness-turn turn)
      (setq-local ponteggio-harness-messages
                  (append ponteggio-harness-messages `(((role . "user") (content . ,text)))))
      (ponteggio-sessione-event buffer (ponteggio-told-said text))
      (ponteggio-harness--call buffer turn ponteggio-harness-steps))))

(defun ponteggio-harness--ours (buffer turn)
  "Whether TURN is still the turn at work in BUFFER."
  (and (buffer-live-p buffer) (eq (buffer-local-value 'ponteggio-harness-turn buffer) turn)))

(defun ponteggio-harness--end (buffer turn ok &optional note)
  "End TURN of BUFFER, well if OK, after NOTE if given."
  (when (ponteggio-harness--ours buffer turn)
    (with-current-buffer buffer
      (setq-local ponteggio-harness-turn nil)
      (setq-local ponteggio-harness-doing nil))
    (when note (ponteggio-sessione-event buffer (ponteggio-told-note note)))
    (ponteggio-sessione-event buffer (ponteggio-told-done ok))))

(defun ponteggio-harness--answer (status)
  "The answer of the model in the current buffer, the one of a call, after STATUS.
Parsed into alists and lists, or (err TEXT)."
  (pcase (plist-get status :error)
    ((and failure (pred identity))
     (sinopia-err (format "The model could not be reached: %s%s" (cdr failure)
                          (if (bound-and-true-p url-http-end-of-headers)
                              (concat " " (ponteggio-sessione--brief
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
                   (url-request-extra-headers headers)
                   (url-request-data body))
        (setq-local ponteggio-harness-doing
                    (url-retrieve
                     url
                     (lambda (status)
                       (let ((answer (ponteggio-harness--answer status)))
                         (kill-buffer (current-buffer))
                         (when (ponteggio-harness--ours buffer turn)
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
                                (ponteggio-harness--end buffer turn t)))))))
                     nil t t))))))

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
                          (ponteggio-sessione-event buffer (ponteggio-told-result ok text))
                          (ponteggio-harness--do
                           buffer turn rest message
                           (append told `(((role . "tool") (tool_call_id . ,id) (name . ,name)
                                           (content . ,text))))
                           steps)))))
       (pcase (ponteggio-harness-plan harness (car calls)
                                      (buffer-local-value 'default-directory buffer))
         (`(err ,text) (funcall answered nil text))
         (`(ok ,plan)
          (with-current-buffer buffer
            (setq-local ponteggio-harness-doing
                        (sinopia-effect-perform-later
                         plan (pcase-lambda (`(,out ,_ ,code ,_))
                                (funcall answered (equal code 0) out)))))))))))

(defun ponteggio-harness-stop (buffer)
  "Stop the turn of the garzone BUFFER is: what it waits for is dropped."
  (with-current-buffer buffer
    (unless ponteggio-harness-turn (user-error "No turn to stop here"))
    (let ((doing ponteggio-harness-doing)
          (turn ponteggio-harness-turn))
      (ponteggio-harness--end buffer turn t "you stopped the turn")
      (when (buffer-live-p doing)
        (when (get-buffer-process doing) (delete-process (get-buffer-process doing)))
        (kill-buffer doing)))))

(provide 'ponteggio-harness)
;;; ponteggio-harness.el ends here
