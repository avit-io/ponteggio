;;; ponteggio-permission-test.el --- Who may be told: a law of the tools  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; Whom a garzone may write to, through the tools: a law that docs/design.org names under
;; « I permessi e gli strumenti ».  What a model may do, and in which folder, is of Mestiere, and
;; its laws are there.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'sinopia-law)
(require 'ponteggio-harness)

;;;; Who may be told

(defun ponteggio-permission-test--gen-garzone ()
  "A generator of who is there: (KIND AGENT MODE OPENED OPEN).
KIND is the tag of its channel; OPENED, whether who tells opened it; OPEN,
whether it is still there."
  (sinopia-gen-tuple (list (sinopia-gen-element '(text text text terminal))
                           (sinopia-gen-element '(claude qwen))
                           (sinopia-gen-element '("default" "auto"))
                           (sinopia-gen-element '(t nil))
                           (sinopia-gen-element '(t t t nil)))))

(defun ponteggio-permission-test--buffer (garzone name)
  "A buffer NAME that is GARZONE."
  (pcase-let ((`(,kind ,agent ,mode . ,_) garzone))
    (with-current-buffer (generate-new-buffer name)
      (setq-local ponteggio-buffer-known (list (cons 'mode mode)))
      (ponteggio-pontata-mark (if (eq kind 'text)
                                  (ponteggio-garzone-new agent "/w/" '(text "s"))
                                (ponteggio-garzone-new agent "/w/" '(terminal))))
      (current-buffer))))

(sinopia-law-ert
 (sinopia-law 'tell-reaches-only-who-it-may
              "A garzone is told by its id, whatever its name is by now, and by who may tell it.
Over MCP it is one of the same agent in the same mode; by the foreman, one it
opened; never a terminal, one that is closed, or one that has only the name."
              (list (ponteggio-permission-test--gen-garzone)
                    (ponteggio-permission-test--gen-garzone)
                    (sinopia-gen-element '(id id id name old-name)))
              (lambda (teller garzone by)
                (let* ((told nil)
                       (from (ponteggio-permission-test--buffer (cons 'text (cdr teller)) " from"))
                       (to (ponteggio-permission-test--buffer garzone " to"))
                       ;; Another takes the name it had.
                       (other (progn (with-current-buffer to (rename-buffer " renamed" t))
                                     (ponteggio-permission-test--buffer
                                      (cons 'text (cdr teller)) " to")))
                       (word (pcase by
                               ('id (ponteggio-garzone-id to))
                               ('name (buffer-name to))
                               ('old-name (buffer-name other))))
                       (tell (lambda (how)
                               (setq told nil)
                               (cl-letf (((symbol-function 'ponteggio-sessione-say)
                                          (lambda (text) (push (list (current-buffer) text) told))))
                                 (condition-case nil (funcall how) (error nil)))
                               told))
                       (is (pcase-let ((`(,kind . ,_) garzone))
                             (and (eq by 'id) (nth 4 garzone) (eq kind 'text)))))
                  (unwind-protect
                      (progn
                        (with-current-buffer from
                          (setq-local ponteggio-harness-opened
                                      (and (nth 3 garzone)
                                           (list (ponteggio-garzone-id to)))))
                        (unless (nth 4 garzone) (kill-buffer to))
                        (and (equal (funcall tell (lambda () (ponteggio-strumenti-tell from word "x")))
                                    (and is (equal (seq-subseq garzone 1 3) (seq-subseq teller 1 3))
                                         (list (list to "x"))))
                             (equal (funcall tell (lambda ()
                                                    (with-current-buffer from
                                                      (ponteggio-harness-tell
                                                       `((agent . ,word) (message . "x"))))))
                                    (and is (nth 3 garzone) (list (list to "x"))))))
                    (seq-do (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer)))
                            (list from to other)))))))

(provide 'ponteggio-permission-test)
;;; ponteggio-permission-test.el ends here
