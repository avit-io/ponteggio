;;; ponteggio-strumenti.el --- What an agent can do with Ponteggio: tools, over MCP  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (mcp-server-lib "0.4"))

;;; Commentary:
;; An agent in a session can work on Ponteggio itself.  One greets it, it looks at the issues
;; one has open, and asks which one to work on.  That is a message to the agent, or its own
;; instructions, not a feature: what it needs of Ponteggio are tools, and Ponteggio gives the
;; tools and nothing else.  The issues it reads by itself.
;;
;; The tools are served over MCP by `mcp-server-lib'.  The agent runs its script, which hands
;; every request to Emacs with emacsclient: the server of Emacs that a garzone already needs.
;; A session is given them when it begins, with session/new of ACP.
;; Each session has a server of its own, so that the tools of its goals are of that session.
;; shortcut: the projects and the goals; opening agents and speaking to them when an agent
;; needs them.
;; shortcut: the server of Emacs on its local socket; one over TCP gives no tools.

;;; Code:

(require 'seq)
(require 'server)
(require 'project)
(require 'mcp-server-lib)
(require 'mcp-server-lib-commands)
(require 'ponteggio-pontata)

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

(defun ponteggio-strumenti--serve (id more)
  "Serve the tools of Ponteggio as the server ID, with MORE, if it is not yet.
MORE are tools of one session, as `mcp-server-lib-register-server' wants them."
  (unless (mcp-server-lib-server-registered-p id)
    (mcp-server-lib-register-server
     :id id :name "ponteggio"
     :instructions (concat "Ponteggio keeps the user's agents in Emacs buffers.  If the user "
                           "set goals for this session, read them with goals, and say each "
                           "one reached with goal-reached when it is.")
     :tools (append
             (list (list #'ponteggio-strumenti-projects :id "projects" :read-only t
                         :description "The projects the user can work on, a line each"))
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
