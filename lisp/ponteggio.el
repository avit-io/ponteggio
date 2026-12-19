;;; ponteggio.el --- A scaffold before the wall: tiles on a frame  -*- lexical-binding: t; -*-

;; Version: 0.1.0
;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))
;; Keywords: frames, convenience, tools
;; URL: https://github.com/avit-io/ponteggio

;;; Commentary:
;; The door of the package: it requires the parts, so that (require 'ponteggio) is enough.
;;
;; - `ponteggio-pontata': tiles on a frame, read, arranged and applied
;; - `ponteggio-garzone': who works in a tile, its events and its state
;; - `ponteggio-sessione': an agent without its terminal, and what one reads of it
;; - `ponteggio-strumenti': what an agent can do with Ponteggio, the tools it is given
;;
;; The commands are `ponteggio-add', `ponteggio-remove', `ponteggio-show' and
;; `ponteggio-arrange' for the tiles, `ponteggio-garzone' to open one with an agent in it,
;; `ponteggio-sessione' for one with a session, and
;; `ponteggio-next' to go to the one that waits.  `ponteggio-command-map' has them, to bind to
;; a prefix, and `ponteggio-mode' shows the pontata in the mode line.

;;; Code:

(require 'ponteggio-pontata)
(require 'ponteggio-garzone)
(require 'ponteggio-sessione)
(require 'ponteggio-strumenti)

(provide 'ponteggio)
;;; ponteggio.el ends here
