;;; ponteggio.el --- A scaffold before the wall: agents in Emacs  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;; Version: 0.1.0
;; Package-Requires: ((emacs "31.1") (sinopia "0.1.0"))
;; Keywords: frames, convenience, tools
;; URL: https://github.com/avit-io/ponteggio

;;; Commentary:
;; The door of the package: it requires the parts, so that (require 'ponteggio) is enough.
;;
;; A garzone is the boy of a workshop, who does the work while the master keeps the taste.  In
;; English he is best thought of as a lobby boy, with thanks to a certain Grand Budapest Hotel.
;;
;; - `ponteggio-pontata': who works in a space, its state, and who waits for you
;; - `ponteggio-events': what a garzone tells, and how it is after
;; - `ponteggio-garzone': an agent in a terminal, and what its hooks tell
;; - `ponteggio-sessione': an agent without its terminal, and what one reads of it
;; - `ponteggio-acp': the channel of an agent that speaks ACP
;; - `ponteggio-strumenti': what an agent can do with Ponteggio, the tools it is given
;; - `ponteggio-harness': Ponteggio's own harness, a model with a prompt and tools
;; - `ponteggio-worktree': a garzone on a worktree of its own
;; - `ponteggio-acts': what one does to a garzone from the list
;; - `ponteggio-about': what Ponteggio is, what it stands on, and how it is set
;;
;; The commands are `ponteggio-garzone' to open an agent in a terminal, `ponteggio-sessione'
;; to open it in a session, `ponteggio-worktree-garzone' on a worktree of its own,
;; `ponteggio-terminal' for a shell, `ponteggio-show' to go to an agent, and `ponteggio-next'
;; to the one that waits.  `ponteggio-command-map' has them, to bind to a prefix, and `ponteggio-mode' shows in the mode line who waits and who works.
;; Ponteggio makes buffers and says which, never where: the windows are Emacs's.  A space is the
;; directory where an agent was opened.

;;; Code:

(require 'ponteggio-pontata)
(require 'ponteggio-events)
(require 'ponteggio-garzone)
(require 'ponteggio-sessione)
(require 'ponteggio-strumenti)
(require 'ponteggio-acp)
(require 'ponteggio-harness)
(require 'ponteggio-worktree)
(require 'ponteggio-acts)
(require 'ponteggio-about)

(provide 'ponteggio)
;;; ponteggio.el ends here
