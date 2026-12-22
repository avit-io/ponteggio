;;; ponteggio-istantanea-test.el --- The laws of the line and of the list  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws of docs/design.org, « La riga e l'elenco » and « Il buffer dell'elenco ».  The first
;; are of values: an istantanea is generated, and no buffer is there.  The others are of the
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

;;;; Istantanee

(defconst ponteggio-istantanea-test--cantieri '("/w/api/" "/x/api/" "/w/web/" "/w/api/src/")
  "Where they work: two of them have the same name, and one is inside another.")

(defconst ponteggio-istantanea-test--stati
  '((idle) (working) (gone) (waiting nil) (waiting "Bash")
    (waiting "run git commit -m \"one\n\ntwo\"") (waiting "\n\n") nil)
  "How they are; nil is a terminal.  What is asked can be of more lines, or say nothing.")

(defun ponteggio-istantanea-test--gen ()
  "A generator of what an istantanea is made of: (TUTTI MOSTRATI SCELTO).
The names say nothing of the order: they are given from the end."
  (sinopia-gen-map
   (pcase-lambda (`(,all ,shown ,n))
     (let* ((tutti (seq-map-indexed
                    (pcase-lambda (`(,cantiere ,stato) k)
                      (list (format "id-%d" k) (format "g%d" (% (* 7 (+ k 3)) 101)) cantiere stato))
                    all))
            (ids (seq-map #'car tutti)))
       (list tutti
             (seq-filter (lambda (id) (member (string-to-number (substring id 3)) shown)) ids)
             ;; One is on a garzone, or on a file.
             (nth (% n (1+ (length ids))) ids))))
   (sinopia-gen-tuple
    (list (sinopia-gen-list
           (sinopia-gen-tuple
            (list (sinopia-gen-element ponteggio-istantanea-test--cantieri)
                  (sinopia-gen-element ponteggio-istantanea-test--stati))))
          (sinopia-gen-list (sinopia-gen-nat))
          (sinopia-gen-nat)))))

(defun ponteggio-istantanea-test--of (parts)
  "The istantanea made of PARTS, as `ponteggio-istantanea-test--gen' gives them."
  (pcase-let ((`(,tutti ,mostrati ,scelto) parts))
    (ponteggio-istantanea :tutti tutti :mostrati mostrati :scelto scelto)))

(defun ponteggio-istantanea-test--runs (values)
  "VALUES without those that are as the one before."
  (reverse (seq-reduce (lambda (seen one) (if (and seen (equal one (car seen))) seen (cons one seen)))
                       values nil)))

(defun ponteggio-istantanea-test--law (name doc holds)
  "The law NAME, which says DOC: HOLDS of the parts of any istantanea and of its elenco."
  (sinopia-law name doc (list (ponteggio-istantanea-test--gen))
               (lambda (parts)
                 (funcall holds parts (ponteggio-istantanea-elenco
                                       (ponteggio-istantanea-test--of parts))))))

(defun ponteggio-istantanea-test--part (parts id k)
  "Of the garzone ID in PARTS, what is at the place K: its name, cantiere or stato."
  (nth k (assoc id (car parts))))

(defconst ponteggio-istantanea-test-laws
  (list
   (ponteggio-istantanea-test--law
    'riga-counts-the-attese
    "The line counts how many of the list wait, and says nothing if none does."
    (lambda (parts elenco)
      (let ((count (seq-count (pcase-lambda (`(,_ ,voce)) (equal (aref voce 2) "! aspetta")) elenco)))
        (equal (ponteggio-istantanea-riga (ponteggio-istantanea-test--of parts))
               (if (zerop count) "" (format "! %d" count))))))
   (ponteggio-istantanea-test--law
    'next-goes-to-every-attesa
    "Going to the next that waits, again and again, goes to each once, and then around."
    (lambda (parts _elenco)
      (pcase-let* ((`(,tutti ,mostrati ,scelto) parts)
                   (next (lambda (at) (car (ponteggio-istantanea-attese
                                            (ponteggio-istantanea-test--of (list tutti mostrati at))))))
                   (waiting (seq-map #'car (seq-filter (lambda (one) (eq (car (nth 3 one)) 'waiting))
                                                       tutti)))
                   (visited (seq-reduce (lambda (seen _) (append seen (list (funcall next (or (car (last seen))
                                                                                              scelto)))))
                                        waiting nil)))
        (and (equal (seq-sort #'string< visited) (seq-sort #'string< waiting))
             (or (null waiting)
                 (equal (funcall next (car (last visited))) (car visited)))))))
   (ponteggio-istantanea-test--law
    'elenco-has-each-garzone-once
    "A voce for each garzone, with its name, and none for a terminal."
    (lambda (parts elenco)
      (let ((garzoni (seq-filter (lambda (one) (nth 3 one)) (car parts))))
        (and (equal (seq-sort #'string< (seq-map #'car elenco))
                    (seq-sort #'string< (seq-map #'car garzoni)))
             (seq-every-p (pcase-lambda (`(,id ,voce))
                            (equal (aref voce 1) (ponteggio-istantanea-test--part parts id 1)))
                          elenco)))))
   (ponteggio-istantanea-test--law
    'elenco-keeps-a-cantiere-together
    "The garzoni of a cantiere are one after the other, also if another has the same name."
    (lambda (parts elenco)
      (let ((runs (ponteggio-istantanea-test--runs
                   (seq-map (lambda (one) (ponteggio-istantanea-test--part parts (car one) 2)) elenco))))
        (equal (length runs) (length (seq-uniq runs))))))
   (ponteggio-istantanea-test--law
    'elenco-order-is-its-own
    "The order is of the names, cantiere and then garzone, whatever one looks at or saw last."
    (lambda (parts elenco)
      (let ((names (seq-map (pcase-lambda (`(,id ,voce))
                              (list (aref voce 0) (ponteggio-istantanea-test--part parts id 2)
                                    (aref voce 1)))
                            elenco)))
        (and (equal (ponteggio-istantanea-elenco
                     (ponteggio-istantanea-test--of (list (reverse (car parts)) nil nil)))
                    elenco)
             (equal (seq-sort (lambda (a b)
                                (pcase-let ((`(,a1 ,a2 ,a3) a) (`(,b1 ,b2 ,b3) b))
                                  (or (string< a1 b1)
                                      (and (equal a1 b1)
                                           (or (string< a2 b2)
                                               (and (equal a2 b2) (string< a3 b3)))))))
                              names)
                    names)))))
   (ponteggio-istantanea-test--law
    'elenco-only-who-aspetta-asks
    "Under Chiede there is something only for who waits."
    (lambda (_parts elenco)
      (seq-every-p (pcase-lambda (`(,_ ,voce))
                     (or (equal (aref voce 2) "! aspetta") (equal (aref voce 3) "")))
                   elenco)))
   (ponteggio-istantanea-test--law
    'elenco-voce-is-a-line
    "A voce is one line, whatever is asked, and what is asked is read in it."
    (lambda (parts elenco)
      (seq-every-p (pcase-lambda (`(,id ,voce))
                     (and (not (seq-some (lambda (cell) (string-search "\n" cell)) voce))
                          (pcase (ponteggio-istantanea-test--part parts id 3)
                            (`(waiting ,(and tool (pred stringp)))
                             (string-prefix-p (aref voce 3) (string-trim-left tool)))
                            (_ t))))
                   elenco))))
  "The laws of the line and of the list, on values.")

(seq-do #'sinopia-law-ert ponteggio-istantanea-test-laws)

(ert-deftest ponteggio-istantanea-laws-see-what-counts ()
  "The cases of the laws have what they are about: who waits, two cantieri of one name..."
  (let* ((gen (car (sinopia-law-gens (car ponteggio-istantanea-test-laws))))
         (cases (seq-map (lambda (k) (sinopia-gen-run gen (* k 7919) (/ k 6))) (number-sequence 1 100)))
         (stati (lambda (parts) (seq-map (lambda (one) (nth 3 one)) (car parts))))
         (cantieri (lambda (parts) (seq-map (lambda (one) (nth 2 one)) (car parts)))))
    (seq-do
     (pcase-lambda (`(,what . ,has))
       (should (equal (list what (>= (seq-count has cases) 10)) (list what t))))
     (list (cons 'nobody (lambda (parts) (null (car parts))))
           (cons 'many-wait (lambda (parts)
                              (> (seq-count (lambda (one) (eq (car one) 'waiting)) (funcall stati parts))
                                 1)))
           (cons 'more-lines (lambda (parts)
                               (seq-some (lambda (one) (string-search "\n" (or (cadr one) "")))
                                         (funcall stati parts))))
           (cons 'a-terminal (lambda (parts) (and (memq nil (funcall stati parts)) t)))
           (cons 'one-name (lambda (parts)
                             (and (member "/w/api/" (funcall cantieri parts))
                                  (member "/x/api/" (funcall cantieri parts)))))
           (cons 'on-who-waits (lambda (parts)
                                 (eq (car (nth 3 (assoc (nth 2 parts) (car parts)))) 'waiting)))
           (cons 'on-a-file (lambda (parts) (null (nth 2 parts))))))))

;;;; The buffer of the list

(defun ponteggio-istantanea-test--with-elenco (thunk)
  "Call THUNK with `*Ponteggio*' shown in a window that is not the selected one."
  (set-frame-size (selected-frame) 160 48)
  (ponteggio-garzone-test--in-a-yard
   (lambda ()
     (unwind-protect
         (progn (delete-other-windows)
                (switch-to-buffer "*scratch*")
                (ponteggio-elenco)
                (select-window (get-buffer-window "*scratch*"))
                (funcall thunk))
       (kill-buffer "*Ponteggio*")))))

(defun ponteggio-istantanea-test--read ()
  "What `*Ponteggio*' says, read from its text: for each line the id and the voce."
  (with-current-buffer "*Ponteggio*"
    (save-excursion
      (goto-char (point-min))
      (named-let next ((lines nil))
        (if (eobp)
            (reverse lines)
          (let ((line (list (tabulated-list-get-id) (tabulated-list-get-entry))))
            (forward-line)
            (next (cons line lines))))))))

(defun ponteggio-istantanea-test--on (id)
  "Put the point of the window of the list on the garzone ID."
  (with-selected-window (get-buffer-window "*Ponteggio*")
    (goto-char (point-min))
    (while (not (or (eobp) (equal (tabulated-list-get-id) id)))
      (forward-line))))

(defun ponteggio-istantanea-test--at ()
  "The garzone the point of the window of the list is on."
  (with-current-buffer "*Ponteggio*"
    (tabulated-list-get-id (window-point (get-buffer-window "*Ponteggio*")))))

(defconst ponteggio-istantanea-test-buffer-laws
  (list
   (sinopia-law
    'elenco-shows-the-istantanea
    "While it is shown, after each thing that happens the list says what the istantanea does."
    (list (ponteggio-garzone-test--gen-steps))
    (lambda (steps)
      (ponteggio-istantanea-test--with-elenco
       (lambda ()
         (named-let next ((steps steps) (ids nil))
           (or (null steps)
               (let ((ids (ponteggio-garzone-test--step ids (car steps))))
                 (and (equal (ponteggio-istantanea-test--read)
                             (ponteggio-istantanea-elenco (ponteggio-istantanea-read)))
                      (next (cdr steps) ids)))))))))
   (sinopia-law
    'elenco-ret-makes-no-buffer
    "RET on a voce, even an old one, goes to its garzone, or refuses if it is closed."
    (list (ponteggio-garzone-test--gen-steps) (ponteggio-garzone-test--gen-steps))
    (lambda (before after)
      (ponteggio-istantanea-test--with-elenco
       (lambda ()
         (let ((ids (seq-reduce #'ponteggio-garzone-test--step before nil)))
           ;; From here the list hears nothing: its voci become old.
           (let ((ponteggio-state-functions nil) (buffer-list-update-hook nil))
             (seq-reduce #'ponteggio-garzone-test--step after ids)
             (seq-every-p
              (pcase-lambda (`(,id ,_))
                (ponteggio-istantanea-test--on id)
                (let* ((buffers (buffer-list))
                       (went (save-window-excursion
                               (select-window (get-buffer-window "*Ponteggio*"))
                               (condition-case nil
                                   (progn (ponteggio-elenco-go) (window-buffer))
                                 (user-error nil)))))
                  (and (eq went (ponteggio-garzone-test--get id))
                       (null (seq-difference (buffer-list) buffers)))))
              (ponteggio-istantanea-test--read))))))))
   (sinopia-law
    'elenco-keeps-the-garzone-one-is-on
    "Writing the list again leaves the point on its garzone, in the selected window or not."
    (list (ponteggio-garzone-test--gen-steps) (ponteggio-garzone-test--gen-steps)
          (sinopia-gen-nat) (sinopia-gen-element '(t nil)))
    (lambda (before after n selected)
      (ponteggio-istantanea-test--with-elenco
       (lambda ()
         (let ((ids (seq-reduce #'ponteggio-garzone-test--step before nil)))
           (pcase (ponteggio-istantanea-test--read)
             ('nil t)
             (voci
              (let ((id (car (nth (% n (length voci)) voci))))
                (ponteggio-istantanea-test--on id)
                (when selected (select-window (get-buffer-window "*Ponteggio*")))
                (named-let next ((steps after) (ids ids))
                  (or (null steps)
                      (let ((ids (save-selected-window
                                   (with-current-buffer "*scratch*"
                                     (ponteggio-garzone-test--step ids (car steps))))))
                        (or (null (ponteggio-garzone-test--get id))
                            (null (get-buffer-window "*Ponteggio*"))
                            (and (equal (ponteggio-istantanea-test--at) id)
                                 (next (cdr steps) ids)))))))))))))))
  "The laws of the buffer of the list.")

(seq-do #'sinopia-law-ert ponteggio-istantanea-test-buffer-laws)

(provide 'ponteggio-istantanea-test)
;;; ponteggio-istantanea-test.el ends here
