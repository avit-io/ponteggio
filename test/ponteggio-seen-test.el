;;; ponteggio-seen-test.el --- The laws of who has finished, unseen  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws of docs/design.org, « Chi ha finito ».  The garzoni are those of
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

(defconst ponteggio-seen-test-laws
  (list
   (sinopia-law
    'finished-is-what-you-missed
    "Who has the sign stopped working while no window showed it, and none has since: no other.
One that begins again has it no more, as there is a turn to wait for."
    (list (ponteggio-seen-test--gen-steps))
    (lambda (steps)
      (ponteggio-seen-test--after
       steps
       (lambda (step open worked missed ids)
         (seq-every-p
          (lambda (id)
            (let ((shown (eq (window-buffer) (ponteggio-garzone-test--get id)))
                  (works (ponteggio-seen-test--works id))
                  ;; Started again, it has finished nothing yet.
                  (again (and (eq (car step) 'again)
                              (equal id (nth (% (nth 1 step) (length ids)) ids)))))
              (eq (and (member id (ponteggio-seen-test--missed)) t)
                  (and (not shown) (not works) (not again)
                       (or (member id worked) (member id missed))
                       t))))
          open)))))
   (sinopia-law
    'finished-goes-when-seen
    "To look at one takes its sign away, and changes nothing else: of it, or of the others."
    (list (ponteggio-seen-test--gen-steps) (sinopia-gen-nat))
    (lambda (steps n)
      (ponteggio-garzone-test--in-a-yard
       (lambda ()
         (switch-to-buffer "*scratch*")
         (delete-other-windows)
         (ponteggio-seen-test--draw)
         (let* ((ids (seq-reduce #'ponteggio-seen-test--step steps nil))
                (open (seq-filter #'ponteggio-garzone-test--get ids))
                (one (and open (nth (% n (length open)) open)))
                (see (lambda () (seq-map #'ponteggio-garzone-test--see open)))
                (before (funcall see))
                (missed (ponteggio-seen-test--missed)))
           (or (null one)
               (progn
                 (ponteggio-seen-test--show (ponteggio-garzone-test--get one))
                 (and (equal (ponteggio-seen-test--missed) (remove one missed))
                      (equal (funcall see) before)))))))))
   (sinopia-law
    'finished-is-not-a-preview
    "To pass over one while one chooses a buffer takes no sign away; the one chosen is seen."
    (list (ponteggio-seen-test--gen-steps) (sinopia-gen-nat)
          (sinopia-gen-element '(nil 0 1 2)))
    (lambda (steps n then)
      (ponteggio-garzone-test--in-a-yard
       (lambda ()
         (switch-to-buffer "*scratch*")
         (delete-other-windows)
         (ponteggio-seen-test--draw)
         (let* ((ids (seq-reduce #'ponteggio-seen-test--step (append steps '((away))) nil))
                (open (seq-filter #'ponteggio-garzone-test--get ids))
                (missed (ponteggio-seen-test--missed))
                (chosen (and then open (nth (% (+ n then) (length open)) open))))
           (ponteggio-seen-test--choose (seq-map #'ponteggio-garzone-test--get open)
                                            (and chosen (ponteggio-garzone-test--get chosen)))
           (and (equal (ponteggio-seen-test--missed) (remove chosen missed))
                ;; Nothing is left behind in Emacs.
                (not (memq 'ponteggio-finished--look-after minibuffer-exit-hook)))))))))
  "The laws of who has finished, unseen.")

(seq-do #'sinopia-law-ert ponteggio-seen-test-laws)

(ert-deftest ponteggio-seen-laws-see-what-counts ()
  "The cases of the laws have what they are about: one missed, one seen, one passed over."
  (let* ((gen (car (sinopia-law-gens (car ponteggio-seen-test-laws))))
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
