;;; ponteggio-snapshot-test.el --- The laws of the line and of the list  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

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

(defconst ponteggio-snapshot-test--told
  '((said "fix the login\nand test it") (said "")
    (use "Edit" "{\"file_path\":\"/w/api/src/a.el\"}")
    (use "Write" "{\"file_path\":\"/w/api.ponteggio/pdf/b.el\"}") (use "Grep" "{\"pattern\":\"one\\ntwo\"}")
    (helper 1 "look at the docs") (helper 2 "run the tests") (helped 1 t "seen")
    (ask 1 "Bash" ((toolCall (rawInput (command . "rm -rf build/\nls")))))
    (ask 2 "run git commit -m \"one\n\ntwo\"" nil) (ask 3 nil nil) (ask 4 "\n\n" nil)
    (answered 1 t) (reply "\n\n```\nIt is") (reply " done.\nAnd more.") (plan (("completed" . "read") ("pending" . "write")))
    (goal "the tests pass") (goal "the docs\nsay so") (reached 1 "the tests pass") (mode "auto")
    (done t) (end) (ready nil nil))
  "What they have told.  What is asked can be of more lines, or say nothing.")

(defun ponteggio-snapshot-test--how (told)
  "How a garzone is that has TOLD what a list says: (STATE OPEN KNOWN FINISHED).
Nobody has looked at it since."
  (pcase-let* ((`((,state . ,open) . ,finished)
                (seq-reduce (pcase-lambda (`(,how . ,finished) event)
                              (let ((after (mestiere-state-after how event)))
                                (cons after (ponteggio-finished-after finished (car how) (car after) 0))))
                            told '(((idle)) . (never)))))
    (list state open (seq-reduce #'mestiere-known-after told nil) finished)))

(defun ponteggio-snapshot-test--gen ()
  "A generator of what a snapshot is made of: (ALL SELECTED).
The names say nothing of the order: they are given from the end.  Some are those
Ponteggio gives, some are made to be taken for one, and some are one's own."
  (sinopia-gen-map
   (pcase-lambda (`(,all ,n))
     (let* ((all (seq-map-indexed
                    (pcase-lambda (`(,agent ,space ,channel ,how ,name ,worktree) k)
                      (cons (ponteggio-what-garzone (format "id-%d" k) agent space channel worktree)
                            (cons (concat (string-replace
                                           "GIVEN" (format "%s: %s" agent (ponteggio-space-name space))
                                           name)
                                          (format "<%d>" (% (* 7 (+ k 3)) 101)))
                                  how)))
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
                  ;; A terminal has no state; what a garzone told ends often with a request.
                  (sinopia-gen-one-of
                   (list (lambda (_ _) (list nil nil nil '(never)))
                         (sinopia-gen-map
                          #'ponteggio-snapshot-test--how
                          (sinopia-gen-list (sinopia-gen-element ponteggio-snapshot-test--told)))
                         (sinopia-gen-map
                          (pcase-lambda (`(,told ,last)) (ponteggio-snapshot-test--how (append told last)))
                          (sinopia-gen-tuple
                           (list (sinopia-gen-list (sinopia-gen-element ponteggio-snapshot-test--told))
                                 (sinopia-gen-element
                                  (append '(((ready nil nil) (reply "Done.\nAll of it.") (done t))
                                            ((ready nil nil) (said "fix the login")))
                                          (seq-map #'list
                                                   (seq-filter (lambda (event) (memq (car event) '(ask use helper)))
                                                               ponteggio-snapshot-test--told)))))))))
                  (sinopia-gen-element '("GIVEN" "GIVEN" "GIVEN2" "my GIVEN" "g" "claude: api"))
                  (sinopia-gen-element '(nil nil "/w/api.ponteggio/pdf/")))))
          (sinopia-gen-nat)))))

(defun ponteggio-snapshot-test--of (parts)
  "The snapshot made of PARTS, as `ponteggio-snapshot-test--gen' gives them."
  (pcase-let ((`(,all ,selected) parts))
    (ponteggio-snapshot :all all :selected selected)))

(defun ponteggio-snapshot-test--law (name doc holds)
  "The law NAME, which says DOC: HOLDS of the parts of any snapshot and of its list."
  (sinopia-law name doc (list (ponteggio-snapshot-test--gen))
               (lambda (parts)
                 (funcall holds parts (ponteggio-snapshot-sections
                                       (ponteggio-snapshot-test--of parts))))))

(defun ponteggio-snapshot-test--rows (sections)
  "The rows of SECTIONS, one after the other, as one reads them."
  (seq-mapcat (lambda (section) (nth 2 section)) sections))

(defun ponteggio-snapshot-test--part (parts id part)
  "Of the garzone ID in PARTS, its PART: `name', `space', `state'..."
  (seq-some (pcase-lambda (`((garzone ,its ,agent ,space ,channel ,worktree) ,name ,state ,open ,known ,finished))
              (and (equal its id)
                   (pcase-exhaustive part
                     ('name name) ('space space) ('state state) ('agent agent) ('channel channel)
                     ('open open) ('known known) ('finished finished) ('folder (or worktree space)))))
            (car parts)))

(defun ponteggio-snapshot-test--count (text)
  "How many wait, and how many have finished unseen, as TEXT says at its end: a list.
TEXT is a title or the line."
  (string-match "\\(?:! \\([0-9]+\\)\\)?\\(?: ?• \\([0-9]+\\)\\)?\\'" text)
  (seq-map (lambda (n) (string-to-number (or (match-string n text) "0"))) '(1 2)))

(defun ponteggio-snapshot-test--signs (rows)
  "What the line has to say of ROWS, by the signs one reads there."
  (string-join
   (seq-keep (lambda (sign)
               (let ((count (seq-count (pcase-lambda (`(,_ ,row)) (string-prefix-p sign (aref row 4))) rows)))
                 (and (> count 0) (format "%s %d" sign count))))
             '("!" "•"))
   " "))

(defconst ponteggio-snapshot-test-laws
  (list
   (ponteggio-snapshot-test--law
    'line-counts-who-waits
    "The line counts how many of the list wait, and how many have finished and were not seen.
Nobody is counted twice, and it says nothing of what is of none."
    (lambda (parts list)
      (let ((rows (ponteggio-snapshot-test--rows list)))
        (and (equal (ponteggio-snapshot-line (ponteggio-snapshot-test--of parts))
                    (ponteggio-snapshot-test--signs rows))
             (seq-every-p
              (pcase-lambda (`(,id ,row))
                (equal (aref row 4)
                       (pcase (list (car (ponteggio-snapshot-test--part parts id 'state))
                                    (car (ponteggio-snapshot-test--part parts id 'finished)))
                         (`(waiting ,_) "! aspetta") (`(working ,_) "* lavora")
                         ('(idle unseen) "• fermo") (`(idle ,_) "fermo")
                         ('(gone unseen) "• uscito") (`(gone ,_) "~ uscito"))))
              rows)))))
   (ponteggio-snapshot-test--law
    'next-goes-to-all-who-wait
    "Going to the next, again and again, goes to each that waits and to each that was not seen.
To one that was not seen only from the last that waits, or if none does; and one
that was seen is gone to no more."
    (lambda (parts _list)
      (pcase-let* ((`(,all ,selected) parts)
                   (with (lambda (sign)
                           (seq-map #'cadar (seq-filter (lambda (one) (eq (ponteggio-snapshot--sign one) sign))
                                                        all))))
                   (waiting (funcall with 'waiting))
                   (unseen (funcall with 'unseen))
                   ;; To go to one is to see it.
                   (see (lambda (all id)
                          (seq-map (lambda (one)
                                     (if (equal (cadar one) id) (append (seq-take one 5) '((seen 0))) one))
                                   all))))
        ;; At worst one goes around those that wait for each that was not seen.
        (named-let next ((steps (* (1+ (length waiting)) (1+ (length unseen))))
                         (all (funcall see all selected)) (at selected) (visited (list selected)))
          (if (zerop steps)
              (and (null (seq-difference (append waiting unseen) visited))
                   (seq-every-p (lambda (id) (= 1 (seq-count (lambda (one) (equal one id)) visited))) unseen))
            (pcase (car (ponteggio-snapshot-calling (ponteggio-snapshot-test--of (list all at))))
              ('nil (and (null waiting) (null (seq-difference unseen visited))))
              (id (and (or (member id waiting)
                           (and (member id unseen) (or (null waiting) (member at waiting))))
                       (next (1- steps) (funcall see all id) id (cons id visited))))))))))
   (ponteggio-snapshot-test--law
    'list-has-each-garzone-once
    "A row for each garzone, and none for a terminal."
    (lambda (parts list)
      (let ((garzoni (seq-filter (lambda (one) (nth 2 one)) (car parts))))
        (equal (seq-sort #'string< (seq-map #'car (ponteggio-snapshot-test--rows list)))
               (seq-sort #'string< (seq-map #'cadar garzoni))))))
   (ponteggio-snapshot-test--law
    'list-row-says-who-it-is
    "The name of a row is the garzone's, its agent and its channel too, whatever its name is.
Of a name that Ponteggio gave, and only of that, the space is left out: its title has it."
    (lambda (parts list)
      (seq-every-p
       (pcase-lambda (`(,id ,row))
         (let* ((name (ponteggio-snapshot-test--part parts id 'name))
                (agent (symbol-name (ponteggio-snapshot-test--part parts id 'agent)))
                (space (ponteggio-space-name (ponteggio-snapshot-test--part parts id 'space)))
                (given (rx-to-string `(seq bos ,agent ": " ,space (? "<" (+ digit) ">") eos) t)))
           (and (equal (aref row 0)
                       (if (string-match-p given name)
                           (concat agent (substring name (+ (length agent) 2 (length space))))
                         name))
                (equal (aref row 1) agent)
                (equal (aref row 2) (pcase-exhaustive (ponteggio-snapshot-test--part parts id 'channel)
                                      ('(terminal) "terminale")
                                      (`(text ,_) "testo")))
                (equal (aref row 3)
                       (if (equal (ponteggio-snapshot-test--part parts id 'folder)
                                  "/w/api.ponteggio/pdf/")
                           "worktree"
                         "")))))
       (ponteggio-snapshot-test--rows list))))
   (ponteggio-snapshot-test--law
    'list-section-counts-who-waits
    "Each title says how many wait there, or have finished unseen, and together they are the line.
It says the space too, by its name and where it is, on a line."
    (lambda (parts list)
      (and (equal (seq-reduce (lambda (sum section)
                                (seq-mapn #'+ sum (ponteggio-snapshot-test--count (nth 1 section))))
                              list '(0 0))
                  (ponteggio-snapshot-test--count
                   (ponteggio-snapshot-line (ponteggio-snapshot-test--of parts))))
           (seq-every-p
            (pcase-lambda (`(,space ,title ,rows))
              (let ((signs (ponteggio-snapshot-test--signs rows)))
                (equal title (concat (ponteggio-space-name space) "  " space
                                     (if (string-empty-p signs) "" "  ") signs))))
            list))))
   (ponteggio-snapshot-test--law
    'list-keeps-a-space-together
    "A section for each space that has a garzone, with its own, also if another has its name."
    (lambda (parts list)
      (and (equal (seq-uniq (seq-map #'car list)) (seq-map #'car list))
           (seq-every-p (pcase-lambda (`(,space ,_ ,rows))
                          (and rows
                               (seq-every-p (lambda (row)
                                              (equal (ponteggio-snapshot-test--part parts (car row) 'space)
                                                     space))
                                            rows)))
                        list))))
   (ponteggio-snapshot-test--law
    'list-order-is-its-own
    "The order is of the names, space and then garzone, whatever one looks at or saw last."
    (lambda (parts list)
      (let ((names (seq-map (pcase-lambda (`(,id ,_))
                              (let ((space (ponteggio-snapshot-test--part parts id 'space)))
                                (list (ponteggio-space-name space) space
                                      (ponteggio-snapshot-test--part parts id 'name))))
                            (ponteggio-snapshot-test--rows list))))
        (and (equal (ponteggio-snapshot-sections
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
    "What is asked is said only of who waits."
    (lambda (_parts list)
      (seq-every-p (pcase-lambda (`(,_ ,row))
                     (or (equal (aref row 4) "! aspetta")
                         ;; What the requests of these cases say, and nothing else does.
                         (not (string-match-p "Bash\\|rm -rf\\|run git" (aref row 5)))))
                   (ponteggio-snapshot-test--rows list))))
   (ponteggio-snapshot-test--law
    'list-row-is-a-line
    "A row is one line, and so is each line of its detail, whatever is asked or said."
    (lambda (_parts list)
      (seq-every-p (pcase-lambda (`(,_ ,row ,detail))
                     (not (seq-some (lambda (text) (string-search "\n" text))
                                    (append row (seq-mapcat #'cdr detail)))))
                   (ponteggio-snapshot-test--rows list))))
   (ponteggio-snapshot-test--law
    'list-brief-says-what-counts
    "In brief is what is asked, by who waits; what is done, by who works; or the answer."
    (lambda (parts list)
      (seq-every-p
       (pcase-lambda (`(,id ,row))
         (pcase-let* ((part (lambda (part) (ponteggio-snapshot-test--part parts id part)))
                      (known (funcall part 'known))
                      (tag (car (funcall part 'state)))
                      (ask (assq 'ask (funcall part 'open)))
                      (helpers (seq-count (lambda (one) (eq (car one) 'helper)) (funcall part 'open))))
           (and (pcase tag
                  ('waiting (equal (aref row 5) (pcase ask
                                                  (`(ask 1 . ,_) "Bash: rm -rf build/")
                                                  (`(ask 2 . ,_) "run git commit -m \"one")
                                                  (_ ""))))
                  ('working (pcase (alist-get 'did known)
                              (`("Edit" . ,_)
                               (string-suffix-p (if (equal (funcall part 'folder) "/w/api/")
                                                    "Edit: src/a.el"
                                                  (if (equal (funcall part 'folder) "/w/api/src/")
                                                      "Edit: a.el"
                                                    "Edit: /w/api/src/a.el"))
                                                (aref row 5)))
                              (`("Write" . ,_)
                               (string-suffix-p (if (equal (funcall part 'folder) "/w/api.ponteggio/pdf/")
                                                    "Write: b.el"
                                                  "Write: /w/api.ponteggio/pdf/b.el")
                                                (aref row 5)))
                              (`("Grep" . ,_) (string-suffix-p "Grep: one" (aref row 5)))
                              ('nil (or (null (alist-get 'said known))
                                        (string-suffix-p "> fix the login" (aref row 5))))))
                  (_ (string-suffix-p (pcase (alist-get 'reply known)
                                        ('nil "")
                                        (reply (car (last (split-string (string-trim reply) "\n")))))
                                      (aref row 5))))
                (or (eq tag 'waiting)
                    (equal (and (string-match "\\([0-9]+\\) aiutant[ei]" (aref row 5))
                                (string-to-number (match-string 1 (aref row 5))))
                           (and (> helpers 0) helpers))))))
       (ponteggio-snapshot-test--rows list))))
   (ponteggio-snapshot-test--law
    'list-detail-says-what-is-open
    "The detail has each thing that is open, and all that is known, and nothing that is blank."
    (lambda (parts list)
      (seq-every-p
       (pcase-lambda (`(,id ,_ ,detail))
         (let* ((known (ponteggio-snapshot-test--part parts id 'known))
                (open (ponteggio-snapshot-test--part parts id 'open))
                (said (lambda (label text)
                        (let ((lines (string-join (alist-get label detail nil nil #'equal) "\n")))
                          (seq-every-p (lambda (line) (or (string-blank-p line) (string-search line lines)))
                                       (split-string (or text "") "\n"))))))
           (and (seq-every-p (pcase-lambda (`(,_ . ,lines))
                               (and lines (not (seq-some #'string-blank-p lines))))
                             detail)
                (equal (seq-uniq (seq-map #'car detail)) (seq-map #'car detail))
                (seq-every-p (lambda (one)
                               (pcase one
                                 (`(helper ,_ ,what) (funcall said "aiutanti" what))
                                 (`(ask 1 . ,_) (funcall said "chiede" "Bash: rm -rf build/\nls"))
                                 (`(ask ,_ ,tool . ,_) (funcall said "chiede" tool))
                                 (_ t)))
                             open)
                (funcall said "detto" (alist-get 'said known))
                (funcall said "risposta" (alist-get 'reply known))
                (funcall said "modalità" (alist-get 'mode known))
                (equal (alist-get "worktree" detail nil nil #'equal)
                       (seq-filter (lambda (folder) (string-search ".ponteggio" folder))
                                   (list (ponteggio-snapshot-test--part parts id 'folder))))
                (seq-every-p (pcase-lambda (`(,text . ,_)) (funcall said "obiettivi" text))
                             (alist-get 'goals known))
                (seq-every-p (pcase-lambda (`(,_ . ,what)) (funcall said "piano" what))
                             (alist-get 'plan known)))))
       (ponteggio-snapshot-test--rows list)))))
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
           (cons 'one-is-missed (lambda (parts)
                                  (seq-some (lambda (one) (eq (car (nth 5 one)) 'unseen)) (car parts))))
           (cons 'both-signs (lambda (parts)
                               (string-match-p "! .* • " (ponteggio-snapshot-line
                                                           (ponteggio-snapshot-test--of parts)))))
           (cons 'many-missed (lambda (parts)
                                (> (seq-count (lambda (one) (eq (ponteggio-snapshot--sign one) 'unseen))
                                              (car parts))
                                   1)))
           (cons 'more-lines (lambda (parts)
                               (seq-some (lambda (one) (string-search "\n" (or (cadr one) "")))
                                         (funcall states parts))))
           (cons 'one-works (lambda (parts)
                              (seq-some (lambda (one) (and (eq (car (nth 2 one)) 'working)
                                                           (alist-get 'did (nth 4 one))))
                                        (car parts))))
           (cons 'one-has-answered (lambda (parts)
                                     (seq-some (lambda (one) (and (eq (car (nth 2 one)) 'idle)
                                                                  (alist-get 'reply (nth 4 one))))
                                               (car parts))))
           (cons 'a-given-name (lambda (parts)
                                 (seq-some (pcase-lambda (`((garzone ,_ ,agent ,space . ,_) ,name ,state . ,_))
                                             (and state
                                                  (string-prefix-p
                                                   (format "%s: %s<" agent (ponteggio-space-name space))
                                                   name)))
                                           (car parts))))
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
  "What `*Ponteggio*' says, read from its text, as the sections of a snapshot.
A row has its detail if that is open, and a closed section has no rows."
  (with-current-buffer "*Ponteggio*"
    (save-excursion
      (goto-char (point-max))
      (named-let next ((sections nil) (rows nil))
        (if (bobp)
            sections
          (forward-line -1)
          (pcase (get-text-property (point) 'ponteggio-space)
            ('nil
             ;; The lines of a detail are of the garzone too: from the last to the row.
             (let* ((id (tabulated-list-get-id))
                    (detail (named-let up ((lines nil))
                              (if (looking-at-p "   ")
                                  (let ((line (buffer-substring-no-properties (+ (point) 3) (pos-eol))))
                                    (forward-line -1)
                                    (up (cons line lines)))
                                lines))))
               (next sections (cons (list id (tabulated-list-get-entry) detail) rows))))
            (space (next (cons (list space
                                     (string-remove-suffix
                                      " …" (buffer-substring-no-properties (point) (pos-eol)))
                                     rows)
                               sections)
                         nil))))))))

(defun ponteggio-snapshot-test--shown (sections closed opened)
  "SECTIONS as `ponteggio-snapshot-test--read' reads them, with CLOSED and OPENED ones."
  (seq-map (pcase-lambda (`(,space ,title ,rows))
             (list space title
                   (and (not (member space closed))
                        (seq-map (pcase-lambda (`(,id ,row ,detail))
                                   (list id row
                                         (and (member id opened)
                                              (seq-mapcat
                                               (pcase-lambda (`(,label . ,lines))
                                                 (seq-map-indexed
                                                  (lambda (line k)
                                                    (concat (string-pad (if (zerop k) label "") 11) line))
                                                  lines))
                                               detail))))
                                 rows))))
           sections))

(defun ponteggio-snapshot-test--toggle (whats)
  "Press TAB in `*Ponteggio*' on each of WHATS, a space or an id; give those there were."
  (seq-filter (lambda (what)
                (ponteggio-snapshot-test--on what)
                (with-selected-window (get-buffer-window "*Ponteggio*")
                  (and (equal (ponteggio-snapshot-test--at) what)
                       (condition-case nil
                           (progn (call-interactively (key-binding (kbd "TAB"))) t)
                         (user-error nil)))))
              whats))

(defun ponteggio-snapshot-test--on (id)
  "Put the point of the window of the list on ID, of a garzone, or a space."
  (with-selected-window (get-buffer-window "*Ponteggio*")
    (goto-char (point-min))
    (while (not (or (eobp) (equal (ponteggio-snapshot-test--at) id)))
      (forward-line))))

(defun ponteggio-snapshot-test--at ()
  "The garzone the point of the window of the list is on, or the space, on its title."
  (with-current-buffer "*Ponteggio*"
    (let ((point (window-point (get-buffer-window "*Ponteggio*"))))
      (or (tabulated-list-get-id point) (get-text-property point 'ponteggio-space)))))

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
                 ;; The detail of the first is open, as soon as there is something in it.
                 (let ((opened (seq-take ids 1)))
                   (unless (equal (buffer-local-value 'ponteggio-list--opened (get-buffer "*Ponteggio*"))
                                  opened)
                     (ponteggio-snapshot-test--toggle opened))
                   (and (equal (ponteggio-snapshot-test--read)
                               (ponteggio-snapshot-test--shown
                                (ponteggio-snapshot-sections (ponteggio-snapshot-read)) nil opened))
                        (next (cdr steps) ids))))))))))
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
              (pcase-lambda (`(,id . ,_))
                (ponteggio-snapshot-test--on id)
                (let* ((buffers (buffer-list))
                       (went (save-window-excursion
                               (select-window (get-buffer-window "*Ponteggio*"))
                               (condition-case nil
                                   (progn (ponteggio-list-go) (window-buffer))
                                 (user-error nil)))))
                  (and (eq went (ponteggio-garzone-test--get id))
                       (null (seq-difference (buffer-list) buffers)))))
              (ponteggio-snapshot-test--rows (ponteggio-snapshot-test--read)))))))))
   (sinopia-law
    'list-keeps-what-is-closed
    "Writing the list again opens nothing, and closes nothing: a section, or a detail."
    (list (ponteggio-garzone-test--gen-steps) (ponteggio-garzone-test--gen-steps)
          (sinopia-gen-element '(("/w/api/") ("/w/web/") ("/w/api/" "/w/web/") nil))
          (sinopia-gen-list (sinopia-gen-nat)))
    (lambda (before after close open)
      (ponteggio-snapshot-test--with-list
       (lambda ()
         (let* ((ids (seq-reduce #'ponteggio-garzone-test--step before nil))
                (opened (ponteggio-snapshot-test--toggle
                         (seq-uniq (seq-map (lambda (n) (nth (% n (length ids)) ids)) open))))
                (closed (ponteggio-snapshot-test--toggle close)))
           (named-let next ((steps after) (ids ids) (closed closed))
             (let* ((sections (ponteggio-snapshot-sections (ponteggio-snapshot-read)))
                    ;; One that goes away and comes back is another.
                    (closed (seq-filter (lambda (space) (assoc space sections)) closed)))
               (and (equal (ponteggio-snapshot-test--read)
                           (ponteggio-snapshot-test--shown sections closed opened))
                    (or (null steps)
                        (next (cdr steps) (ponteggio-garzone-test--step ids (car steps)) closed))))))))))
   (sinopia-law
    'list-opens-where-one-is
    "Opened, the list has the point on the garzone one is on, or on the space one is in.
The space is the one that has the directory of the buffer, and of two the inner one.
In a worktree one is in the space of who works there."
    (list (ponteggio-garzone-test--gen-steps) (sinopia-gen-nat)
          (sinopia-gen-element '(garzone "/w/api/" "/w/api/src/" "/w/web/x/y/" "/w/apiary/" "/"
                                 "/w/web.ponteggio/css/x/"))
          ;; One space in another, a worktree, or neither.
          (sinopia-gen-element '(nil ((open 0 testo "/w/api/src/"))
                                     ((open 0 testo "/w/web/" "/w/web.ponteggio/css/")))))
    (lambda (steps n from inner)
      (ponteggio-snapshot-test--with-list
       (lambda ()
         (let* ((ids (seq-reduce #'ponteggio-garzone-test--step (append steps inner) nil))
                (open (seq-filter #'ponteggio-garzone-test--get ids))
                (id (and (eq from 'garzone) open (nth (% n (length open)) open)))
                (spaces (seq-map #'car (ponteggio-snapshot-test--read)))
                (there (cond (id id)
                             ((and (stringp from) (not (string-search ".ponteggio" from)))
                              (seq-some (lambda (space) (car (member space spaces)))
                                        (alist-get from '(("/w/api/" "/w/api/")
                                                          ("/w/api/src/" "/w/api/src/" "/w/api/")
                                                          ("/w/web/x/y/" "/w/web/"))
                                                   nil nil #'equal)))
                             ((and (equal from "/w/web.ponteggio/css/x/") (nth 4 (car inner)))
                              "/w/web/"))))
           (quit-windows-on "*Ponteggio*")
           (delete-other-windows)
           (if id
               (switch-to-buffer (ponteggio-garzone-test--get id))
             (switch-to-buffer "*scratch*"))
           (let ((default-directory (if (stringp from) from default-directory)))
             (ponteggio-list))
           (or (null there) (equal (ponteggio-snapshot-test--at) there)))))))
   (sinopia-law
    'list-keeps-the-garzone-one-is-on
    "Writing the list again leaves the point on its garzone, in the selected window or not."
    (list (ponteggio-garzone-test--gen-steps) (ponteggio-garzone-test--gen-steps)
          (sinopia-gen-nat) (sinopia-gen-element '(t nil)))
    (lambda (before after n selected)
      (ponteggio-snapshot-test--with-list
       (lambda ()
         (let ((ids (seq-reduce #'ponteggio-garzone-test--step before nil)))
           (pcase (ponteggio-snapshot-test--rows (ponteggio-snapshot-test--read))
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
