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
(require 'sinopia-sum)
(require 'sinopia-effect)
(require 'ponteggio-pontata)
(require 'ponteggio-sessione)
(require 'ponteggio-strumenti)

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
  (pcase (and (ponteggio-text-p what) (ponteggio-garzone--agent what))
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
A link that leads out of FOLDER is out of it.  So is another machine, or another
user of this one, as Tramp names them: to look at such a file is to go there, so
it is not looked at."
  (let* ((path (or path "."))
         (here (file-name-as-directory (expand-file-name folder)))
         (root (file-truename here)))
    (unless (file-remote-p path)
      (let ((file (expand-file-name path root)))
        ;; First by the name alone: from enough ../ one comes to /ssh:, and to follow the
        ;; links of a name is already to go where it says.
        (when (seq-some (lambda (folder) (string-prefix-p folder (file-name-as-directory file)))
                        (list here root))
          (let ((file (file-truename file)))
            (and (or (file-equal-p file root) (file-in-directory-p file root)) file)))))))

(defun ponteggio-harness--told (result)
  "What the model is told of RESULT, of a command: what it printed, or why not."
  (pcase result
    (`(ok ,output) (ponteggio-harness-cut output))
    (`(err (exit ,code ,output ,error))
     (ponteggio-harness-cut (format "It failed (%d).\n%s%s" code output error)))
    (`(err ,reason) (format "It could not be done: %S" reason))))

(defun ponteggio-harness--found (result folder)
  "What the model is told of RESULT, of a search of ripgrep in FOLDER.
That it ends with 1 and prints nothing is its way to say that nothing is there.
The names of the files are relative to FOLDER: each is at the beginning of its
line, and what is after it is of the file, and is left as it is."
  (pcase result
    (`(err (exit 1 "" "")) "Nothing found.")
    (_ (replace-regexp-in-string
        (concat "^" (regexp-quote (file-name-as-directory (file-truename folder))))
        "" (ponteggio-harness--told result) t t))))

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
                                        (ponteggio-harness--found result folder)))))))))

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
                                            (ponteggio-harness--found result folder)))))))))))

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

(defun ponteggio-harness-write-file (arguments folder)
  "The plan of the tool write_file: the file of the ARGUMENTS, with their content.
A folder that is not there is made first, with mkdir -p, which is asked too."
  (let ((content (alist-get 'content arguments)))
    (if (not (stringp content))
        (sinopia-err "Say the content to write.")
      (ponteggio-harness--within
       arguments folder
       (lambda (file)
         (let ((written (list (sinopia-effect-write file content)
                              (sinopia-effect-out (format "Written %s." (alist-get 'path arguments)))))
               (parent (file-name-directory file)))
           ;; A write that fails after a command fails where nobody hears it: it is seen before.
           (when (or (file-directory-p file)
                     (and (file-directory-p parent) (not (file-writable-p file))))
             (error "%s cannot be written" (alist-get 'path arguments)))
           (list (sinopia-effect-ask
                  (list "test" "-d" parent)
                  (lambda (there)
                    (if (eq (car there) 'ok)
                        written
                      (list (sinopia-effect-run
                             (list "mkdir" "-p" parent)
                             (lambda (made)
                               (if (eq (car made) 'ok)
                                   written
                                 (list (sinopia-effect-out (ponteggio-harness--told made)))))))))))))))))

(defun ponteggio-harness-edit (text old new)
  "TEXT with OLD, which must be there once, made NEW: (ok TEXT), or (err WHY)."
  (let ((at (string-search old text)))
    (cond ((string-empty-p old) (sinopia-err "Say the text to replace."))
          ((not at) (sinopia-err "The text to replace is not in the file."))
          ((string-search old text (1+ at))
           (sinopia-err "The text to replace is there more than once: say more of it."))
          (t (sinopia-ok (concat (substring text 0 at) new (substring text (+ at (length old)))))))))

(defun ponteggio-harness-edit-file (arguments folder)
  "The plan of the tool edit_file: in the file the ARGUMENTS name, old made new."
  (let ((old (alist-get 'old arguments))
        (new (alist-get 'new arguments)))
    (if (not (and (stringp old) (stringp new)))
        (sinopia-err "Say old, the text to replace, and new, what it becomes.")
      (ponteggio-harness--within
       arguments folder
       (lambda (file)
         (list (sinopia-effect-read
                file (lambda (read)
                       (pcase (pcase read
                                (`(ok ,text) (ponteggio-harness-edit text old new))
                                (_ (sinopia-err (format "No file %s." (alist-get 'path arguments)))))
                         (`(ok ,text)
                          (list (sinopia-effect-write file text)
                                (sinopia-effect-out
                                 (format "Edited %s." (alist-get 'path arguments)))))
                         (`(err ,why) (list (sinopia-effect-out why))))))))))))

(defun ponteggio-harness-run-command (arguments _folder)
  "The plan of the tool run: the command of the ARGUMENTS, a list of strings.
It runs in the folder, with no shell: a pipe or a redirection is sh -c.  A
command given as one string is split at its spaces, a text in double quotes
one word, and run without a shell: a small model often says it so."
  (let ((command (pcase (alist-get 'command arguments)
                   ((and (pred stringp) line) (split-string-and-unquote line))
                   (list list))))
    (if (not (and (consp command) (seq-every-p #'stringp command)))
        (sinopia-err "Say the command as a list of strings: the program and its arguments.")
      (sinopia-ok (list (sinopia-effect-run
                         command (lambda (result)
                                   (list (sinopia-effect-out (ponteggio-harness--told result))))))))))

(defconst ponteggio-harness-tools-changing
  (list (ponteggio-tool "write_file" "Write a file of the folder, whole: made if it is not there."
                        (ponteggio-harness--schema
                         '((path . "The file, relative to the folder.")
                           (content . "All of its text."))
                         '("path" "content"))
                        #'ponteggio-harness-write-file)
        (ponteggio-tool "edit_file"
                        "Replace a text of a file of the folder, which must be there once."
                        (ponteggio-harness--schema
                         '((path . "The file, relative to the folder.")
                           (old . "The text to replace, as it is, with enough around it to be once.")
                           (new . "What it becomes."))
                         '("path" "old" "new"))
                        #'ponteggio-harness-edit-file)
        (ponteggio-tool "run" "Run a command in the folder, without a shell."
                        '((type . "object")
                          (properties
                           (command (type . "array") (items (type . "string"))
                                    (description . "The program and its arguments, as [\"make\", \"test\"].")))
                          (required . ["command"]))
                        #'ponteggio-harness-run-command))
  "The tools that change the folder: each change is asked first.")

(defconst ponteggio-harness-lettore
  (ponteggio-harness
   (concat "You answer questions about the code in the folder you work in.  You can list, "
           "search and read its files with your tools; you cannot change anything.  Look "
           "before you answer, say in which file you found what you say, and be brief.")
   ponteggio-harness-tools-reading)
  "The reader: it answers on the code, and changes nothing, so it never asks.")

(defconst ponteggio-harness-operaio
  (ponteggio-harness
   (concat "You work on the code in the folder you work in.  With your tools you can list, "
           "search and read its files, write and edit them, and run commands.  The user is "
           "asked before each write and each command, and may say no: then do not insist, "
           "ask why or do otherwise.  Read before you change, change little, and run the tests "
           "after, if there are any.  At the end say briefly what you did.")
   (append ponteggio-harness-tools-reading ponteggio-harness-tools-changing))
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

(defun ponteggio-harness--word (word)
  "WORD of a command as it is read in a question: one word, whatever is in it.
In double quotes if it is empty or has a space, a quote or what does not show."
  (if (string-match-p "\\`[^\0-\s\"\x7f-\xa0]+\\'" word)
      word
    (let ((print-escape-newlines t)
          (print-escape-control-characters t))
      (prin1-to-string (substring-no-properties word)))))

(defun ponteggio-harness--through (effect function)
  "EFFECT, with the plan it goes on with, if it does, passed through FUNCTION.
Whether it does Sinopia says, in `sinopia-effect-kinds'."
  (pcase (assq (car effect) sinopia-effect-kinds)
    (`(,tag ,_ k)
     (pcase-let ((`(,_ ,what ,k) effect))
       (list tag what (lambda (answer) (funcall function (funcall k answer))))))
    (_ effect)))

(defun ponteggio-harness-question (effect)
  "What the user is asked before EFFECT, one that changes the world: a line.
Two commands are never the same line: what always is said to is known by it.  Of
a change that is neither a write nor a command, all that it is given is said."
  (pcase effect
    (`(write ,path ,_) (format "write %s" path))
    (`(,(or 'run 'live) ,command ,_)
     (concat "run " (mapconcat #'ponteggio-harness--word (sinopia-effect--argv command) " ")))
    (`(,tag . ,given)
     (let ((given (if (memq 'k (assq tag sinopia-effect-kinds)) (butlast given) given))
           (print-escape-newlines t))
       (mapconcat (lambda (one)
                    (if (stringp one) (ponteggio-harness--word one) (prin1-to-string one)))
                  (cons tag given) " ")))))

(defconst ponteggio-harness-runners
  '("sh" "bash" "dash" "zsh" "ksh" "fish" "env" "sudo" "xargs" "nix" "python" "perl" "ruby"
    "node" "emacs")
  "The programs that run whatever they are told: leave for one is for a command.")

(defun ponteggio-harness-always-of (question)
  "What saying always to QUESTION gives leave for: every write, or one program.
Of a program that runs others, `ponteggio-harness-runners', only that command;
and of a change that is neither, only that change.  QUESTION is as
`ponteggio-harness-question' gives it."
  ;; shortcut: the runners are a list, and one that is not there is a program like the others;
  ;; leave for the whole command, always, if the list is found short.
  (cond ((string-prefix-p "write " question) "write")
        ((string-prefix-p "run " question)
         (pcase-let ((`(,_ ,program . ,_) (split-string-and-unquote question " +")))
           (if (member (string-trim-right (file-name-nondirectory program) "[0-9.]+")
                       ponteggio-harness-runners)
               question
             (concat "run " (ponteggio-harness--word program)))))
        (t question)))

(defun ponteggio-harness-guard (plan always)
  "PLAN, with a question to the user before each change it makes.
What a change is Sinopia says, with `sinopia-effect-kind': so none is let
through because a list here forgot it, and what is not an effect is refused.  A
change is done after a yes; after a no it is not, and the model is told.  ALWAYS
is what the user said always to, as `ponteggio-harness-always-of' gives it: that
is done without asking, and so is what the user says always to on the way."
  ;; shortcut: what is said always to inside what a reading goes on with is not known to what
  ;; follows that reading: it is asked again, never less; when a tool needs it.
  (pcase plan
    ('nil nil)
    (`(,effect . ,rest)
     ;; What an effect goes on with is guarded too: a change after it is asked.
     (let ((done (lambda (always)
                   (cons (ponteggio-harness--through
                          effect (lambda (plan) (ponteggio-harness-guard plan always)))
                         (ponteggio-harness-guard rest always)))))
       (if (not (eq (sinopia-effect-kind effect) 'changes))
           (funcall done always)
         (let* ((question (ponteggio-harness-question effect))
                (key (ponteggio-harness-always-of question)))
           (if (member key always)
               (funcall done always)
             (list (sinopia-effect-prompt
                    (concat question "\n")
                    (lambda (answer)
                      (pcase answer
                        (`(ok "y") (funcall done always))
                        (`(ok "a") (funcall done (cons key always)))
                        (_ (cons (sinopia-effect-out (format "The user said no to: %s\n" question))
                                 (ponteggio-harness-guard rest always))))))))))))))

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
given, is the secret that opens the service, a `sinopia-secret': HEADERS has it
as it is, and who sends them opens it.  BODY is a string of UTF-8."
  (pcase-let ((`(model ,url ,name (harness ,_ ,tools)) model))
    (list (concat (string-remove-suffix "/" url) "/chat/completions")
          (append '(("Content-Type" . "application/json"))
                  (and key (list (cons "Authorization" key))))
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

(defun ponteggio-harness--open (headers)
  "HEADERS as they are sent, with the secret in them as its text."
  (seq-map (pcase-lambda (`(,name . ,value))
             (cons name (if (sinopia-secret-p value)
                            (concat "Bearer " (sinopia-secret-text value))
                          value)))
           headers))

(defun ponteggio-harness-read (answer)
  "What ANSWER of the model says: (EVENTS CALLS MESSAGE), or (err TEXT).
ANSWER is the JSON of the chat completion, parsed into alists and lists.
EVENTS are the `ponteggio-told' of its text and of the tools it uses; CALLS
each (ID NAME ARGUMENTS), ARGUMENTS the JSON text; MESSAGE is the answer as
it goes back into the conversation.  What the model thinks is not read."
  (pcase (alist-get 'message (car (alist-get 'choices answer)))
    ('nil (sinopia-err (format "The model answered no message: %s"
                               (or (alist-get 'message (alist-get 'error answer))
                                   (ponteggio-brief (format "%S" answer))))))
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
       (pcase (sinopia-try (lambda () (json-parse-string arguments :object-type 'alist :array-type 'list
                                                         :null-object nil :false-object nil)))
         (`(ok ,(and parsed (pred listp) (guard (seq-every-p #'consp parsed))))
          (pcase (sinopia-try (lambda () (funcall plan parsed folder)))
            (`(ok ,planned) planned)
            (`(err ,failure) (sinopia-err (format "%s cannot be done so: %s" name
                                                  (error-message-string failure))))))
         (_ (sinopia-err (format "The arguments of %s are no JSON object: %s" name arguments))))))))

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
