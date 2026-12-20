;;; ponteggio.el --- A scaffold before the wall: agents in Emacs  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))
;; Keywords: frames, convenience, tools
;; URL: https://github.com/avit-io/ponteggio

;;; Commentary:
;; The door of the package: it requires the parts, so that (require 'ponteggio) is enough.
;;
;; - `ponteggio-pontata': who works in a space, its state, and who waits for you
;; - `ponteggio-garzone': an agent in a terminal, its events and its state
;; - `ponteggio-sessione': an agent without its terminal, and what one reads of it
;; - `ponteggio-strumenti': what an agent can do with Ponteggio, the tools it is given
;;
;; The commands are `ponteggio-space' for the space of a project, `ponteggio-garzone' to
;; open an agent in a terminal, `ponteggio-sessione' to open it in a session,
;; `ponteggio-terminal' for a shell, `ponteggio-show' to go to an agent, and `ponteggio-next'
;; to the one that waits.  `ponteggio-command-map' has them, to bind to a prefix, and
;; `ponteggio-mode' shows who works in the mode line.  The windows are Emacs's: none is
;; arranged here.

;;; Code:

(require 'ponteggio-pontata)
(require 'ponteggio-garzone)
(require 'ponteggio-sessione)
(require 'ponteggio-strumenti)

(provide 'ponteggio)
;;; ponteggio.el ends here
