;;; ponteggio-snapshot-test.el --- The laws of the line and of the list  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws of docs/design.org, « La riga e l'elenco » and « Il buffer dell'elenco ».  The first
;; are of values: a snapshot is generated, and no buffer is there.  The others are of the
;; buffer `*Ponteggio*', shown while the garzoni of ponteggio-garzone-test.el are opened, tell,
;; are renamed, started again and closed.

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)
(require 'ponteggio)
(require 'ponteggio-garzone-test
         (expand-file-name "ponteggio-garzone-test"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;;; Snapshots

(defconst ponteggio-snapshot-test--spaces '("/w/api/" "/x/api/" "/w/web/" "/w/api/src/")
  "Where they work: two of them have the same name, and one is inside another.")

(defconst ponteggio-snapshot-test--states
  '((idle) (working) (gone) (waiting nil) (waiting "Bash")
    (waiting "run git commit -m \"one\n\ntwo\"") (waiting "\n\n") nil)
  "How they are; nil is a terminal.  What is asked can be of more lines, or say nothing.")

(defun ponteggio-snapshot-test--gen ()
  "A generator of what a snapshot is made of: (ALL SELECTED).
The names say nothing of the order: they are given from the end."
  (sinopia-gen-map
   (pcase-lambda (`(,all ,n))
     (let* ((all (seq-map-indexed
                    (pcase-lambda (`(,agent ,space ,channel ,state) k)
                      (list (ponteggio-what-garzone (format "id-%d" k) agent space channel)
                            (format "g%d" (% (* 7 (+ k 3)) 101))
                            state))
                    all))
            (ids (seq-map #'cadar all)))
       ;; One is on a garzone, or on a file.
       (list all (nth (% n (1+ (length ids))) ids))))
   (sinopia-gen-tuple
    (list (sinopia-gen-list
           (sinopia-gen-tuple
            (list (sinopia-gen-element '(claude qwen))
                  (sinopia-gen-element ponteggio-snapshot-test--spaces)
                  (sinopia-gen-element '((terminal) (text nil) (text "s-1")))
                  (sinopia-gen-element ponteggio-snapshot-test--states))))
          (sinopia-gen-nat)))))

(defun ponteggio-snapshot-test--of (parts)
  "The snapshot made of PARTS, as `ponteggio-snapshot-test--gen' gives them."
  (pcase-let ((`(,all ,selected) parts))
    (ponteggio-snapshot :all all :selected selected)))

(defun ponteggio-snapshot-test--runs (values)
  "VALUES without those that are as the one before."
  (reverse (seq-reduce (lambda (seen one) (if (and seen (equal one (car seen))) seen (cons one seen)))
                       values nil)))

(defun ponteggio-snapshot-test--law (name doc holds)
  "The law NAME, which says DOC: HOLDS of the parts of any snapshot and of its list."
  (sinopia-law name doc (list (ponteggio-snapshot-test--gen))
               (lambda (parts)
                 (funcall holds parts (ponteggio-snapshot-entries
                                       (ponteggio-snapshot-test--of parts))))))

(defun ponteggio-snapshot-test--part (parts id part)
  "Of the garzone ID in PARTS, its PART: `name', `space' or `state'."
  (seq-some (pcase-lambda (`((garzone ,its ,_ ,space ,_) ,name ,state))
              (and (equal its id)
                   (pcase-exhaustive part ('name name) ('space space) ('state state))))
            (car parts)))

(defconst ponteggio-snapshot-test-laws
  (list
   (ponteggio-snapshot-test--law
    'line-counts-who-waits
    "The line counts how many of the list wait, and says nothing if none does."
    (lambda (parts list)
      (let ((count (seq-count (pcase-lambda (`(,_ ,row)) (equal (aref row 2) "! aspetta")) list)))
        (equal (ponteggio-snapshot-line (ponteggio-snapshot-test--of parts))
               (if (zerop count) "" (format "! %d" count))))))
   (ponteggio-snapshot-test--law
    'next-goes-to-all-who-wait
    "Going to the next that waits, again and again, goes to each once, and then around."
    (lambda (parts _list)
      (pcase-let* ((`(,all ,selected) parts)
                   (next (lambda (at) (car (ponteggio-snapshot-waiting
                                            (ponteggio-snapshot-test--of (list all at))))))
                   (waiting (seq-map #'cadar (seq-filter (lambda (one) (eq (car (nth 2 one)) 'waiting))
                                                         all)))
                   (visited (seq-reduce (lambda (seen _) (append seen (list (funcall next (or (car (last seen))
                                                                                              selected)))))
                                        waiting nil)))
        (and (equal (seq-sort #'string< visited) (seq-sort #'string< waiting))
             (or (null waiting)
                 (equal (funcall next (car (last visited))) (car visited)))))))
   (ponteggio-snapshot-test--law
    'list-has-each-garzone-once
    "A row for each garzone, with its name, and none for a terminal."
    (lambda (parts list)
      (let ((garzoni (seq-filter (lambda (one) (nth 2 one)) (car parts))))
        (and (equal (seq-sort #'string< (seq-map #'car list))
                    (seq-sort #'string< (seq-map #'cadar garzoni)))
             (seq-every-p (pcase-lambda (`(,id ,row))
                            (equal (aref row 1) (ponteggio-snapshot-test--part parts id 'name)))
                          list)))))
   (ponteggio-snapshot-test--law
    'list-keeps-a-space-together
    "The garzoni of a space are one after the other, also if another has the same name."
    (lambda (parts list)
      (let ((runs (ponteggio-snapshot-test--runs
                   (seq-map (lambda (one) (ponteggio-snapshot-test--part parts (car one) 'space)) list))))
        (equal (length runs) (length (seq-uniq runs))))))
   (ponteggio-snapshot-test--law
    'list-order-is-its-own
    "The order is of the names, space and then garzone, whatever one looks at or saw last."
    (lambda (parts list)
      (let ((names (seq-map (pcase-lambda (`(,id ,row))
                              (list (aref row 0) (ponteggio-snapshot-test--part parts id 'space)
                                    (aref row 1)))
                            list)))
        (and (equal (ponteggio-snapshot-entries
                     (ponteggio-snapshot-test--of (list (reverse (car parts)) nil)))
                    list)
             (equal (seq-sort (lambda (a b)
                                (pcase-let ((`(,a1 ,a2 ,a3) a) (`(,b1 ,b2 ,b3) b))
                                  (or (string< a1 b1)
                                      (and (equal a1 b1)
                                           (or (string< a2 b2)
                                               (and (equal a2 b2) (string< a3 b3)))))))
                              names)
                    names)))))
   (ponteggio-snapshot-test--law
    'list-only-who-waits-asks
    "Under Chiede there is something only for who waits."
    (lambda (_parts list)
      (seq-every-p (pcase-lambda (`(,_ ,row))
                     (or (equal (aref row 2) "! aspetta") (equal (aref row 3) "")))
                   list)))
   (ponteggio-snapshot-test--law
    'list-row-is-a-line
    "A row is one line, whatever is asked, and what is asked is read in it."
    (lambda (parts list)
      (seq-every-p (pcase-lambda (`(,id ,row))
                     (and (not (seq-some (lambda (cell) (string-search "\n" cell)) row))
                          (pcase (ponteggio-snapshot-test--part parts id 'state)
                            (`(waiting ,(and tool (pred stringp)))
                             (string-prefix-p (aref row 3) (string-trim-left tool)))
                            (_ t))))
                   list))))
  "The laws of the line and of the list, on values.")

(seq-do #'sinopia-law-ert ponteggio-snapshot-test-laws)

(ert-deftest ponteggio-snapshot-laws-see-what-counts ()
  "The cases of the laws have what they are about: who waits, two spaces of one name..."
  (let* ((gen (car (sinopia-law-gens (car ponteggio-snapshot-test-laws))))
         (cases (seq-map (lambda (k) (sinopia-gen-run gen (* k 7919) (/ k 6))) (number-sequence 1 100)))
         (states (lambda (parts) (seq-map (lambda (one) (nth 2 one)) (car parts))))
         (spaces (lambda (parts) (seq-map (lambda (one) (nth 3 (car one))) (car parts)))))
    (seq-do
     (pcase-lambda (`(,what . ,has))
       (should (equal (list what (>= (seq-count has cases) 10)) (list what t))))
     (list (cons 'nobody (lambda (parts) (null (car parts))))
           (cons 'many-wait (lambda (parts)
                              (> (seq-count (lambda (one) (eq (car one) 'waiting)) (funcall states parts))
                                 1)))
           (cons 'more-lines (lambda (parts)
                               (seq-some (lambda (one) (string-search "\n" (or (cadr one) "")))
                                         (funcall states parts))))
           (cons 'a-terminal (lambda (parts) (and (memq nil (funcall states parts)) t)))
           (cons 'one-name (lambda (parts)
                             (and (member "/w/api/" (funcall spaces parts))
                                  (member "/x/api/" (funcall spaces parts)))))
           (cons 'on-who-waits (lambda (parts)
                                 (eq (car (ponteggio-snapshot-test--part parts (nth 1 parts) 'state))
                                     'waiting)))
           (cons 'on-a-file (lambda (parts) (null (nth 1 parts))))))))

;;;; The buffer of the list

(defun ponteggio-snapshot-test--with-list (thunk)
  "Call THUNK with `*Ponteggio*' shown in a window that is not the selected one."
  (set-frame-size (selected-frame) 160 48)
  (ponteggio-garzone-test--in-a-yard
   (lambda ()
     (unwind-protect
         (progn (delete-other-windows)
                (switch-to-buffer "*scratch*")
                (ponteggio-list)
                (select-window (get-buffer-window "*scratch*"))
                (funcall thunk))
       (kill-buffer "*Ponteggio*")))))

(defun ponteggio-snapshot-test--read ()
  "What `*Ponteggio*' says, read from its text: for each line the id and the row."
  (with-current-buffer "*Ponteggio*"
    (save-excursion
      (goto-char (point-min))
      (named-let next ((lines nil))
        (if (eobp)
            (reverse lines)
          (let ((line (list (tabulated-list-get-id) (tabulated-list-get-entry))))
            (forward-line)
            (next (cons line lines))))))))

(defun ponteggio-snapshot-test--on (id)
  "Put the point of the window of the list on the garzone ID."
  (with-selected-window (get-buffer-window "*Ponteggio*")
    (goto-char (point-min))
    (while (not (or (eobp) (equal (tabulated-list-get-id) id)))
      (forward-line))))

(defun ponteggio-snapshot-test--at ()
  "The garzone the point of the window of the list is on."
  (with-current-buffer "*Ponteggio*"
    (tabulated-list-get-id (window-point (get-buffer-window "*Ponteggio*")))))

(defconst ponteggio-snapshot-test-buffer-laws
  (list
   (sinopia-law
    'list-shows-the-snapshot
    "While it is shown, after each thing that happens the list says what the snapshot does."
    (list (ponteggio-garzone-test--gen-steps))
    (lambda (steps)
      (ponteggio-snapshot-test--with-list
       (lambda ()
         (named-let next ((steps steps) (ids nil))
           (or (null steps)
               (let ((ids (ponteggio-garzone-test--step ids (car steps))))
                 (and (equal (ponteggio-snapshot-test--read)
                             (ponteggio-snapshot-entries (ponteggio-snapshot-read)))
                      (next (cdr steps) ids)))))))))
   (sinopia-law
    'list-ret-makes-no-buffer
    "RET on a row, even an old one, goes to its garzone, or refuses if it is closed."
    (list (ponteggio-garzone-test--gen-steps) (ponteggio-garzone-test--gen-steps))
    (lambda (before after)
      (ponteggio-snapshot-test--with-list
       (lambda ()
         (let ((ids (seq-reduce #'ponteggio-garzone-test--step before nil)))
           ;; From here the list hears nothing: its rows become old.
           (let ((ponteggio-state-functions nil) (buffer-list-update-hook nil))
             (seq-reduce #'ponteggio-garzone-test--step after ids)
             (seq-every-p
              (pcase-lambda (`(,id ,_))
                (ponteggio-snapshot-test--on id)
                (let* ((buffers (buffer-list))
                       (went (save-window-excursion
                               (select-window (get-buffer-window "*Ponteggio*"))
                               (condition-case nil
                                   (progn (ponteggio-list-go) (window-buffer))
                                 (user-error nil)))))
                  (and (eq went (ponteggio-garzone-test--get id))
                       (null (seq-difference (buffer-list) buffers)))))
              (ponteggio-snapshot-test--read))))))))
   (sinopia-law
    'list-keeps-the-garzone-one-is-on
    "Writing the list again leaves the point on its garzone, in the selected window or not."
    (list (ponteggio-garzone-test--gen-steps) (ponteggio-garzone-test--gen-steps)
          (sinopia-gen-nat) (sinopia-gen-element '(t nil)))
    (lambda (before after n selected)
      (ponteggio-snapshot-test--with-list
       (lambda ()
         (let ((ids (seq-reduce #'ponteggio-garzone-test--step before nil)))
           (pcase (ponteggio-snapshot-test--read)
             ('nil t)
             (rows
              (let ((id (car (nth (% n (length rows)) rows))))
                (ponteggio-snapshot-test--on id)
                (when selected (select-window (get-buffer-window "*Ponteggio*")))
                (named-let next ((steps after) (ids ids))
                  (or (null steps)
                      (let ((ids (save-selected-window
                                   (with-current-buffer "*scratch*"
                                     (ponteggio-garzone-test--step ids (car steps))))))
                        (or (null (ponteggio-garzone-test--get id))
                            (null (get-buffer-window "*Ponteggio*"))
                            (and (equal (ponteggio-snapshot-test--at) id)
                                 (next (cdr steps) ids)))))))))))))))
  "The laws of the buffer of the list.")

(seq-do #'sinopia-law-ert ponteggio-snapshot-test-buffer-laws)

;;;; Going to one by name

(defun ponteggio-snapshot-test--agent-p (buffer)
  "Say whether BUFFER is of Ponteggio."
  (and (buffer-local-value 'ponteggio-buffer-what buffer) t))

(sinopia-law-ert
 (sinopia-law
  'show-proposes-as-emacs-does
  "Among the garzoni, what is proposed is what C-x b would propose if there were no others."
  ;; One goes about: to one of six buffers, half of them garzoni, in this window or another.
  (list (sinopia-gen-list (sinopia-gen-tuple
                           (list (sinopia-gen-element '("s-0" "s-1" "s-2" "s-3" "s-4" "s-5"))
                                 (sinopia-gen-element '(here here here beside alone))))))
  (lambda (steps)
    (set-frame-size (selected-frame) 160 48)
    (let ((names '("s-0" "s-1" "s-2" "s-3" "s-4" "s-5"))
          (rule (frame-parameter nil 'buffer-predicate)))
      (ponteggio-garzone-test--in-a-yard
       (lambda ()
         (unwind-protect
             (progn
               (delete-other-windows)
               (seq-do-indexed (lambda (name k)
                                 (with-current-buffer (get-buffer-create name)
                                   (when (zerop (% k 2))
                                     (ponteggio-pontata-mark (ponteggio-garzone-new 'quiet "/w/" '(terminal))))))
                               names)
               (seq-do (pcase-lambda (`(,name ,where))
                         (pcase where
                           ('beside (other-window 1))
                           ('alone (delete-other-windows) (split-window-right)))
                         (switch-to-buffer name))
                       steps)
               (set-frame-parameter nil 'buffer-predicate #'ponteggio-snapshot-test--agent-p)
               (let* ((theirs (other-buffer))
                      (asked nil)
                      ;; Nobody is there to answer: asked in another way, it is an error.
                      (completing-read-function (lambda (&rest _) (error "Not read-buffer")))
                      (read-buffer-function (lambda (&rest arguments)
                                              (setq asked arguments)
                                              (or (nth 1 arguments) "s-0"))))
                 (save-window-excursion (call-interactively #'ponteggio-show))
                 (pcase-let ((`(,_ ,proposed ,must ,predicate) asked))
                   (and must
                        (equal proposed (buffer-name theirs))
                        (equal (seq-filter predicate names) '("s-0" "s-2" "s-4"))
                        (equal (seq-filter (lambda (name) (funcall predicate (cons name (get-buffer name))))
                                           names)
                               '("s-0" "s-2" "s-4"))))))
           (set-frame-parameter nil 'buffer-predicate rule)
           (seq-do (lambda (name) (when (get-buffer name) (kill-buffer name))) names))))))))

(provide 'ponteggio-snapshot-test)
;;; ponteggio-snapshot-test.el ends here
