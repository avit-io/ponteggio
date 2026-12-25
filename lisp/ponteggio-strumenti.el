;;; ponteggio-strumenti.el --- What an agent can do with Ponteggio: tools, over MCP  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;; Package-Requires: ((emacs "31.1") (mcp-server-lib "0.4"))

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
;; Through Ponteggio an agent has no more leave than it has by itself: the leave is yours, and
;; an agent can hand on a part of it, never make it more.  What it is let do is its agent and
;; the mode it is in.  So one is told only by who could say no to it: an agent, not a terminal,
;; which runs what it is sent, as the agent's own shell would without asking.  An agent opened
;; by an agent is of the same agent, in the same mode, before it is told anything; and an
;; agent is told only by one that is as it is.  Who is told is known by its id, which
;; `open-agent' gives: a name can change, and another can take it.
;;
;; The tools are served over MCP by `mcp-server-lib'.  The agent runs its script, which hands
;; every request to Emacs with emacsclient: the server of Emacs that a garzone already needs.
;; A session is given them when it begins, with session/new of ACP.
;; Each session has a server of its own, so that the tools of its goals are of that session.
;; shortcut: the projects, the goals, opening an agent and telling it; reading what an agent
;; did when an agent needs it.
;; shortcut: the server of Emacs on its local socket; one over TCP gives no tools.
;; shortcut: what an agent is let do is its agent and its mode, not the rules of its project
;; (as Claude's settings); compare those too when an agent opens one where they let more.

;;; Code:

(require 'seq)
(require 'server)
(require 'project)
(require 'mcp-server-lib)
(require 'mcp-server-lib-commands)
(require 'ponteggio-pontata)

(declare-function ponteggio-sessione-start "ponteggio-sessione")
(declare-function ponteggio-sessione-say "ponteggio-sessione")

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
A directory only if it is there; nil if WHERE says none.  One of another
machine, or of another user, is none: to look at it Emacs would go there, and
nobody was asked.  A project that is there is said by its name."
  (unless (and (file-remote-p where) (string-prefix-p "/" where))
    (or (ponteggio-strumenti-root where (project-known-project-roots))
        (let ((directory (file-name-as-directory (expand-file-name where))))
          (and (string-match-p "\\`[/~]" where) (not (file-remote-p directory))
               (file-directory-p directory) directory)))))

(defun ponteggio-strumenti-agents ()
  "The buffers of the garzoni that one can write to, terminals out."
  (seq-filter (lambda (buffer)
                (ponteggio-text-p (buffer-local-value 'ponteggio-buffer-what buffer)))
              (buffer-list)))

(defun ponteggio-strumenti-ids (buffers)
  "Who may be told, the garzoni in BUFFERS, as an agent is told it: name and id."
  (if buffers
      (concat "You may tell: "
              (mapconcat (lambda (buffer)
                           (format "%s, id %s" (buffer-name buffer)
                                   (ponteggio-garzone-id buffer)))
                         buffers "; "))
    "There is none you may tell."))

(defun ponteggio-strumenti-leave (buffer)
  "What the agent of the session in BUFFER is let do: its agent and its mode.
A list: two agents are let do the same when their lists are equal."
  (list (nth 2 (buffer-local-value 'ponteggio-buffer-what buffer))
        (ponteggio-known 'mode buffer)))

(defun ponteggio-strumenti-open-agent (from where message)
  "Open an agent in WHERE and tell it MESSAGE, for the session in FROM.
As one opens a session and writes to it; the buffer is shown nowhere.  It is the
agent of FROM, and it is told only once it is in the mode of FROM."
  (let ((directory (ponteggio-strumenti--directory where)))
    (unless directory
      (mcp-server-lib-tool-throw
       (format "No project or directory %s: the tool projects gives those there are" where)))
    (pcase-let* ((`(,agent ,mode) (ponteggio-strumenti-leave from))
                 (buffer (ponteggio-sessione-start directory agent message mode)))
      (format (concat "%s is open in %s, the agent you are in the mode you are in; it is told "
                      "what you said, and tells the user itself when it waits.  Its id: %s")
              (buffer-name buffer) directory
              (ponteggio-garzone-id buffer)))))

(defun ponteggio-strumenti-tell (from agent message)
  "Tell AGENT MESSAGE, as one writes to it, for the session in FROM.
AGENT is the id of a session that is let do what FROM is, and no more."
  (let* ((agents (ponteggio-strumenti-agents))
         (buffer (car (memq (ponteggio-garzone-of-id agent) agents))))
    (unless buffer
      (mcp-server-lib-tool-throw
       (format (concat "No agent has the id %s: one tells agents, and a terminal is none, it "
                       "runs what it is sent.  %s")
               agent
               (ponteggio-strumenti-ids
                (seq-filter (lambda (buffer)
                              (and (not (eq buffer from))
                                   (equal (ponteggio-strumenti-leave buffer)
                                          (ponteggio-strumenti-leave from))))
                            agents)))))
    (unless (equal (ponteggio-strumenti-leave buffer) (ponteggio-strumenti-leave from))
      (mcp-server-lib-tool-throw
       (format "%s is another agent, or in another mode, than you: the user tells it"
               (buffer-name buffer))))
    (condition-case failure
        (with-current-buffer buffer (ponteggio-sessione-say message))
      (user-error (mcp-server-lib-tool-throw (error-message-string failure))))
    (format "%s is told" (buffer-name buffer))))

(defun ponteggio-strumenti-tools (from)
  "The tools with which the session in FROM opens agents and tells them.
As `mcp-server-lib-register-server' wants them: they are of that session."
  ;; Called by their symbols, as the goals are: symbols of the session's own, not interned.
  (let ((open (make-symbol "ponteggio-strumenti-open-agent"))
        (tell (make-symbol "ponteggio-strumenti-tell")))
    (fset open (lambda (where message)
                 "Open an agent in WHERE and tell it MESSAGE.

MCP Parameters:
  where - where it works: a project, as projects gives it, or a path
  message - what the agent is told first, as one would write it"
                 (ponteggio-strumenti-open-agent from where message)))
    (fset tell (lambda (agent message)
                 "Tell AGENT MESSAGE.

MCP Parameters:
  agent - the id of the agent, as open-agent gives it
  message - what it is told"
                 (ponteggio-strumenti-tell from agent message)))
    (list (list open :id "open-agent"
                :description (concat "Open an agent like you, in your mode, in a project or "
                                     "directory of the user, and tell it what to do first"))
          (list tell :id "tell"
                :description "Tell an agent that is open, and like you, something more"))))

(defun ponteggio-strumenti--serve (id more)
  "Serve the tools of Ponteggio as the server ID, with MORE, if it is not yet.
MORE are tools of one session, as `mcp-server-lib-register-server' wants them."
  (unless (mcp-server-lib-server-registered-p id)
    (mcp-server-lib-register-server
     :id id :name "ponteggio"
     :instructions (concat "Ponteggio keeps the user's agents in Emacs buffers.  You can open "
                           "an agent like you, in your mode, with open-agent, telling it what "
                           "to do, and tell it more with tell, as the user would.  It tells the "
                           "user itself when it waits; you cannot answer for the user.  If the "
                           "user set goals for this session, read them with goals, and say each "
                           "one reached with goal-reached when it is.")
     :tools (cons (list #'ponteggio-strumenti-projects :id "projects" :read-only t
                        :description "The projects the user can work on, a line each")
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
