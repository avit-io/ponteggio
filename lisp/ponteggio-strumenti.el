;;; ponteggio-strumenti.el --- What an agent can do with Ponteggio: tools, over MCP  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (mcp-server-lib "0.4"))

;;; Commentary:
;; An agent in a session can work on Ponteggio itself.  One greets it, it looks at the issues
;; one has open, and asks which one to work on.  That is a message to the agent, or its own
;; instructions, not a feature: what it needs of Ponteggio are tools, and Ponteggio gives the
;; tools and nothing else.  The issues it reads by itself.
;;
;; The tools are one's own gestures, and no more.  An agent can open another in a directory and
;; tell it what to do, as one opens a session and writes to it; and tell an agent more, as one
;; does.  What it opens is a buffer, shown nowhere: the agent that works there tells you itself
;; when it waits for you.  No tool answers for you: waiting is for you.
;;
;; The tools are served over MCP by `mcp-server-lib'.  The agent runs its script, which hands
;; every request to Emacs with emacsclient: the server of Emacs that a garzone already needs.
;; A session is given them when it begins, with session/new of ACP.
;; Each session has a server of its own, so that the tools of its goals are of that session.
;; shortcut: the projects, the goals, opening an agent and telling it; reading what an agent
;; did when an agent needs it.
;; shortcut: the server of Emacs on its local socket; one over TCP gives no tools.

;;; Code:

(require 'seq)
(require 'server)
(require 'project)
(require 'mcp-server-lib)
(require 'mcp-server-lib-commands)
(require 'ponteggio-pontata)

(declare-function ponteggio-sessione-start "ponteggio-sessione")
(declare-function ponteggio-sessione-say "ponteggio-sessione")
(declare-function ponteggio-send "ponteggio-garzone")

(defun ponteggio-strumenti-root (project roots)
  "The root among ROOTS that PROJECT names, or nil if none.
PROJECT is the name of a project, as a space has it, or its root."
  (seq-find (lambda (root)
              (or (equal (ponteggio-space-name root) project)
                  (and (string-match-p "\\`[/~]" project)
                       (equal (file-name-as-directory (expand-file-name project))
                              (file-name-as-directory (expand-file-name root))))))
            roots))

(defun ponteggio-strumenti-projects ()
  "The projects one can work on, a line each: its name and its root."
  (mapconcat (lambda (root) (format "%s %s" (ponteggio-space-name root) root))
             (project-known-project-roots) "\n"))

(defun ponteggio-strumenti--directory (where)
  "The directory WHERE says: the name or root of a project, or a directory.
A directory only if it is there; nil if WHERE says none."
  (or (ponteggio-strumenti-root where (project-known-project-roots))
      (let ((directory (file-name-as-directory (expand-file-name where))))
        (and (string-match-p "\\`[/~]" where) (file-directory-p directory) directory))))

(defun ponteggio-strumenti-open-agent (where message)
  "Open an agent in WHERE and tell it MESSAGE.
As one opens a session and writes to it; the buffer is shown nowhere.

MCP Parameters:
  where - where it works: a project, as projects gives it, or a path
  message - what the agent is told first, as one would write it"
  (let ((directory (ponteggio-strumenti--directory where)))
    (unless directory
      (mcp-server-lib-tool-throw
       (format "No project or directory %s: the tool projects gives those there are" where)))
    (let ((buffer (ponteggio-sessione-start directory nil message)))
      (format "%s is open in %s, and will be told what you said; it tells the user itself when it waits"
              (buffer-name buffer) directory))))

(defun ponteggio-strumenti-tell (agent message)
  "Tell AGENT MESSAGE, as one writes to it.

MCP Parameters:
  agent - the name of the agent's buffer, as open-agent gives it
  message - what it is told"
  (let ((buffer (get-buffer agent)))
    (pcase (and buffer (buffer-local-value 'ponteggio-buffer-what buffer))
      ('nil (mcp-server-lib-tool-throw (format "No agent %s" agent)))
      (`(sessione . ,_)
       (condition-case failure
           (with-current-buffer buffer (ponteggio-sessione-say message))
         (user-error (mcp-server-lib-tool-throw (error-message-string failure)))))
      (_ (condition-case failure
             (ponteggio-send message buffer)
           (user-error (mcp-server-lib-tool-throw (error-message-string failure))))))
    (format "%s is told" agent)))

(defun ponteggio-strumenti--serve (id more)
  "Serve the tools of Ponteggio as the server ID, with MORE, if it is not yet.
MORE are tools of one session, as `mcp-server-lib-register-server' wants them."
  (unless (mcp-server-lib-server-registered-p id)
    (mcp-server-lib-register-server
     :id id :name "ponteggio"
     :instructions (concat "Ponteggio keeps the user's agents in Emacs buffers.  You can open "
                           "an agent in a project with open-agent, telling it what to do, and "
                           "tell it more with tell, as the user would.  It tells the user itself "
                           "when it waits; you cannot answer for the user.  If the user set goals "
                           "for this session, read them with goals, and say each one reached "
                           "with goal-reached when it is.")
     :tools (append
             (list (list #'ponteggio-strumenti-projects :id "projects" :read-only t
                         :description "The projects the user can work on, a line each")
                   (list #'ponteggio-strumenti-open-agent :id "open-agent"
                         :description (concat "Open an agent in a project or directory of the "
                                              "user, and tell it what to do first"))
                   (list #'ponteggio-strumenti-tell :id "tell"
                         :description "Tell an agent that is open something more"))
             more)))
  ;; It says it is already running as an error, and that is all it can say.
  (ignore-errors (mcp-server-lib-start)))

(defun ponteggio-strumenti-servers (&optional id more)
  "The MCP servers a session is given, as session/new wants them: a vector.
Ponteggio's, as the server ID, with MORE tools of the session; if Emacs is a
server on its local socket.  Otherwise none, and the agent works without them."
  (if (and (processp server-process) (process-live-p server-process) (not server-use-tcp))
      (progn
        (ponteggio-strumenti--serve (or id "ponteggio") more)
        (vector
         `((name . "ponteggio")
           (command . ,(expand-file-name "emacs-mcp-stdio.sh"
                                         (file-name-directory (locate-library "mcp-server-lib"))))
           (args . [,(concat "--server-id=" (or id "ponteggio"))
                    ,(concat "--socket=" (expand-file-name server-name server-socket-dir))])
           ;; The script calls emacsclient: the one of this Emacs comes first.
           (env . [((name . "PATH")
                    (value . ,(concat invocation-directory path-separator (getenv "PATH"))))]))))
    []))

(provide 'ponteggio-strumenti)
;;; ponteggio-strumenti.el ends here
