;;; ponteggio-seen-test.el --- Garzoni one looks at, or away from  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; The laws of who has finished are claims, in docs/design.org, « Chi ha finito »: here is what
;; one does while they are tried.  The garzoni are those of
;; ponteggio-garzone-test.el; here one also looks at them, or away, or passes over them while
;; one chooses a buffer.  Without a screen Emacs does not say what a window shows, as it does
;; when it draws: here it is told, as it tells.
;;
;; `make test' loads the files by their names, and this one needs another: its own is after.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'sinopia-law)
(require 'ponteggio)
(require 'ponteggio-garzone-test
         (expand-file-name "ponteggio-garzone-test"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar ponteggio-seen-test--drawn nil
  "The buffer the window showed when it was drawn last.")

(defun ponteggio-seen-test--soon (thunk)
  "Call THUNK, and then what it has asked Emacs to do as soon as it can."
  (let ((later nil))
    (cl-letf (((symbol-function 'run-at-time)
               (lambda (_ _ function &rest arguments) (push (cons function arguments) later))))
      (funcall thunk))
    (seq-do (pcase-lambda (`(,function . ,arguments)) (apply function arguments)) (reverse later))))

(defun ponteggio-seen-test--draw ()
  "Have what Emacs calls called, as it draws a window that shows another buffer."
  (let ((buffer (window-buffer)))
    (unless (eq buffer ponteggio-seen-test--drawn)
      (setq ponteggio-seen-test--drawn buffer)
      (ponteggio-seen-test--soon
       (lambda ()
         (with-current-buffer buffer
           (run-hook-with-args 'window-buffer-change-functions (selected-window))))))))

(defun ponteggio-seen-test--show (buffer)
  "Show BUFFER in the window one is in."
  (set-window-buffer nil buffer)
  (ponteggio-seen-test--draw))

(defun ponteggio-seen-test--choose (passes then)
  "Choose a buffer in the minibuffer, passing over each of PASSES; then show THEN.
THEN is nil if one thinks better of it: the window is as it was."
  (let ((was (window-buffer)))
    (ponteggio-seen-test--soon
     (lambda ()
       (cl-letf (((symbol-function 'active-minibuffer-window) #'selected-window))
         (seq-do #'ponteggio-seen-test--show passes)
         (run-hooks 'minibuffer-exit-hook)
         (set-window-buffer nil (or then was)))))
    (ponteggio-seen-test--draw)))

(defun ponteggio-seen-test--gen-steps ()
  "A generator of what happens to some garzoni, and of what one looks at."
  (sinopia-gen-map
   (pcase-lambda (`(,steps ,looks))
     ;; Between what happens, what one looks at; and at the end some that finish, and are not
     ;; looked at at once: by chance few would.
     (append (seq-take steps 2)
             (seq-mapcat #'identity
                         (seq-map-indexed (lambda (step k)
                                            (cons step (and looks (list (nth (% k (length looks)) looks)))))
                                          (seq-drop steps 2)))
             (seq-mapcat (lambda (look)
                           `((away) (tell 1 (nil . (said "x"))) (tell 1 (nil . (done t))) ,look))
                         (seq-take looks 2))
             ;; One that ends unseen, and is started again.
             (and looks '((away) (tell 1 (nil . (said "x"))) (tell 1 (nil . (end))) (again 1)))))
   (sinopia-gen-tuple
    (list (ponteggio-garzone-test--gen-steps)
          (sinopia-gen-list
           (sinopia-gen-one-of
            (list (sinopia-gen-tuple (list (sinopia-gen-element '(look)) (sinopia-gen-element '(0 1 2 3))))
                  (sinopia-gen-element '((away) (nothing)))
                  (sinopia-gen-element '((nothing)))
                  (sinopia-gen-tuple (list (sinopia-gen-element '(choose)) (sinopia-gen-element '(0 1 2 3))
                                           (sinopia-gen-element '(nil 0 1 2 3)))))))))))

(defun ponteggio-seen-test--step (ids step)
  "Make STEP happen, and give the ids of the garzoni opened so far, IDS or one more."
  (let ((there (lambda (place) (or (and place (ponteggio-garzone-test--get (nth (% place (length ids)) ids)))
                                   (get-buffer "*scratch*")))))
    (pcase step
      (`(look ,place) (ponteggio-seen-test--show (funcall there place)) ids)
      ('(away) (ponteggio-seen-test--show (get-buffer "*scratch*")) ids)
      ('(nothing) ids)
      (`(choose ,over ,then)
       (ponteggio-seen-test--choose (list (funcall there over)) (and then (funcall there then)))
       ids)
      ;; To close one, or to start it again, can show another.
      (_ (prog1 (ponteggio-garzone-test--step ids step) (ponteggio-seen-test--draw))))))

(defun ponteggio-seen-test--missed ()
  "The ids of those that have the sign, as the list says."
  (seq-mapcat (pcase-lambda (`(,_ ,_ ,rows))
                (seq-keep (pcase-lambda (`(,id ,cells)) (and (string-prefix-p "•" (aref cells 4)) id)) rows))
              (ponteggio-snapshot-sections (ponteggio-snapshot-read))))

(defun ponteggio-seen-test--works (id)
  "Whether the garzone ID is in the middle of something."
  (and (memq (car (buffer-local-value 'ponteggio-buffer-state (ponteggio-garzone-test--get id)))
             '(working waiting))
       t))

(defun ponteggio-seen-test--after (steps holds)
  "Whether HOLDS, after each of STEPS, of the step and of the ids there are.
And of those that worked before it, those missed before it, and all opened so far."
  (ponteggio-garzone-test--in-a-yard
   (lambda ()
     (switch-to-buffer "*scratch*")
     (delete-other-windows)
     (ponteggio-seen-test--draw)
     (named-let next ((steps steps) (ids nil) (worked nil) (missed nil))
       (or (null steps)
           (let* ((ids (ponteggio-seen-test--step ids (car steps)))
                  (open (seq-filter #'ponteggio-garzone-test--get ids)))
             (and (funcall holds (car steps) open worked missed ids)
                  (next (cdr steps) ids (seq-filter #'ponteggio-seen-test--works open)
                        (ponteggio-seen-test--missed)))))))))

(ert-deftest ponteggio-seen-laws-see-what-counts ()
  "The cases of the laws have what they are about: one missed, one seen, one passed over."
  (let* ((gen (ponteggio-seen-test--gen-steps))
         (cases (seq-map (lambda (k) (sinopia-gen-run gen (* k 7919) (/ k 6))) (number-sequence 1 100)))
         (kinds (seq-map (lambda (steps)
                           (let ((kinds nil))
                             (ponteggio-seen-test--after
                              steps
                              (lambda (step _open _worked missed _ids)
                                (let ((now (ponteggio-seen-test--missed)))
                                  (when (seq-difference now missed) (push 'missed kinds))
                                  (when (and (seq-difference missed now) (eq (car step) 'look))
                                    (push 'seen kinds))
                                  (when (and missed (eq (car step) 'choose)) (push 'passed kinds)))
                                t))
                             kinds))
                         cases)))
    (seq-do (lambda (kind)
              (should (equal (list kind (>= (seq-count (lambda (has) (memq kind has)) kinds) 5))
                             (list kind t))))
            '(missed seen passed))))

(ert-deftest ponteggio-finished-is-seen-in-any-mode ()
  "A buffer that changes mode, as a terminal that begins, is still seen when it is shown.
And of a buffer that is of no garzone nothing is heard."
  (ponteggio-garzone-test--in-a-yard
   (lambda ()
     (let ((buffer (ponteggio-garzone-test--get (ponteggio-garzone-test--open 'terminale "/w/api/")))
           (hears (lambda () (memq 'ponteggio-finished-look-soon window-buffer-change-functions))))
       (with-current-buffer buffer
         (text-mode)
         (should (local-variable-p 'window-buffer-change-functions))
         (should (funcall hears)))
       (with-temp-buffer (should-not (funcall hears)))))))

(provide 'ponteggio-seen-test)
;;; ponteggio-seen-test.el ends here
