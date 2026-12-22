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
The names say nothing of the order: they are given from the end.  Some are those
Ponteggio gives, some are made to be taken for one, and some are one's own."
  (sinopia-gen-map
   (pcase-lambda (`(,all ,n))
     (let* ((all (seq-map-indexed
                    (pcase-lambda (`(,agent ,space ,channel ,state ,name) k)
                      (list (ponteggio-what-garzone (format "id-%d" k) agent space channel)
                            (concat (string-replace
                                     "GIVEN" (format "%s: %s" agent (ponteggio-space-name space)) name)
                                    (format "<%d>" (% (* 7 (+ k 3)) 101)))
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
                  (sinopia-gen-element ponteggio-snapshot-test--states)
                  (sinopia-gen-element '("GIVEN" "GIVEN" "GIVEN2" "my GIVEN" "g" "claude: api")))))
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
                 (funcall holds parts (ponteggio-snapshot-sections
                                       (ponteggio-snapshot-test--of parts))))))

(defun ponteggio-snapshot-test--rows (sections)
  "The rows of SECTIONS, one after the other, as one reads them."
  (seq-mapcat (lambda (section) (nth 2 section)) sections))

(defun ponteggio-snapshot-test--part (parts id part)
  "Of the garzone ID in PARTS, its PART: `name', `space', `state'..."
  (seq-some (pcase-lambda (`((garzone ,its ,agent ,space ,channel) ,name ,state))
              (and (equal its id)
                   (pcase-exhaustive part
                     ('name name) ('space space) ('state state) ('agent agent) ('channel channel))))
            (car parts)))

(defun ponteggio-snapshot-test--count (text)
  "How many wait, as TEXT, a title or the line, says at its end."
  (if (string-match "! \\([0-9]+\\)\\'" text) (string-to-number (match-string 1 text)) 0))

(defconst ponteggio-snapshot-test-laws
  (list
   (ponteggio-snapshot-test--law
    'line-counts-who-waits
    "The line counts how many of the list wait, and says nothing if none does."
    (lambda (parts list)
      (let ((count (seq-count (pcase-lambda (`(,_ ,row)) (equal (aref row 3) "! aspetta"))
                              (ponteggio-snapshot-test--rows list))))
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
                                      (`(text ,_) "testo"))))))
       (ponteggio-snapshot-test--rows list))))
   (ponteggio-snapshot-test--law
    'list-section-counts-who-waits
    "Each title says how many wait there, and together they are the line.
It says the space too, by its name and where it is, on a line."
    (lambda (parts list)
      (and (equal (seq-reduce #'+ (seq-map (lambda (section)
                                             (ponteggio-snapshot-test--count (nth 1 section)))
                                           list)
                              0)
                  (ponteggio-snapshot-test--count
                   (ponteggio-snapshot-line (ponteggio-snapshot-test--of parts))))
           (seq-every-p
            (pcase-lambda (`(,space ,title ,rows))
              (let ((count (seq-count (pcase-lambda (`(,_ ,row)) (equal (aref row 3) "! aspetta")) rows)))
                (equal title (concat (ponteggio-space-name space) "  " space
                                     (if (zerop count) "" (format "  ! %d" count))))))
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
                     (or (equal (aref row 3) "! aspetta") (equal (aref row 4) "")))
                   (ponteggio-snapshot-test--rows list))))
   (ponteggio-snapshot-test--law
    'list-row-is-a-line
    "A row is one line, whatever is asked, and what is asked is read in it."
    (lambda (parts list)
      (seq-every-p (pcase-lambda (`(,id ,row))
                     (and (not (seq-some (lambda (cell) (string-search "\n" cell)) row))
                          (pcase (ponteggio-snapshot-test--part parts id 'state)
                            (`(waiting ,(and tool (pred stringp)))
                             (string-prefix-p (aref row 4) (string-trim-left tool)))
                            (_ t))))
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
           (cons 'more-lines (lambda (parts)
                               (seq-some (lambda (one) (string-search "\n" (or (cadr one) "")))
                                         (funcall states parts))))
           (cons 'a-given-name (lambda (parts)
                                 (seq-some (pcase-lambda (`((garzone ,_ ,agent ,space ,_) ,name ,state))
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
  "What `*Ponteggio*' says, read from its text, as the sections of a snapshot."
  (with-current-buffer "*Ponteggio*"
    (save-excursion
      (goto-char (point-max))
      (named-let next ((sections nil) (rows nil))
        (if (bobp)
            sections
          (forward-line -1)
          (pcase (get-text-property (point) 'ponteggio-space)
            ('nil (next sections (cons (list (tabulated-list-get-id) (tabulated-list-get-entry)) rows)))
            (space (next (cons (list space (buffer-substring-no-properties (point) (pos-eol)) rows)
                               sections)
                         nil))))))))

(defun ponteggio-snapshot-test--closed ()
  "The spaces whose section is closed in `*Ponteggio*'."
  (with-current-buffer "*Ponteggio*"
    (seq-filter (lambda (space)
                  (save-excursion
                    (goto-char (point-min))
                    (goto-char (prop-match-beginning
                                (text-property-search-forward 'ponteggio-space space t)))
                    (invisible-p (pos-eol))))
                (seq-map #'car (ponteggio-snapshot-test--read)))))

(defun ponteggio-snapshot-test--on (id)
  "Put the point of the window of the list on the garzone ID."
  (with-selected-window (get-buffer-window "*Ponteggio*")
    (goto-char (point-min))
    (while (not (or (eobp) (equal (tabulated-list-get-id) id)))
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
                 (and (equal (ponteggio-snapshot-test--read)
                             (ponteggio-snapshot-sections (ponteggio-snapshot-read)))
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
              (ponteggio-snapshot-test--rows (ponteggio-snapshot-test--read)))))))))
   (sinopia-law
    'list-keeps-what-is-closed
    "Writing the list again opens no section, and closes none."
    (list (ponteggio-garzone-test--gen-steps) (ponteggio-garzone-test--gen-steps)
          (sinopia-gen-element '(("/w/api/") ("/w/web/") ("/w/api/" "/w/web/") nil)))
    (lambda (before after close)
      (ponteggio-snapshot-test--with-list
       (lambda ()
         (let* ((ids (seq-reduce #'ponteggio-garzone-test--step before nil))
                (there (lambda (spaces) (seq-intersection spaces (seq-map #'car (ponteggio-snapshot-test--read)))))
                (closed (funcall there close)))
           (with-current-buffer "*Ponteggio*"
             (seq-do (lambda (space)
                       (goto-char (point-min))
                       (goto-char (prop-match-beginning
                                   (text-property-search-forward 'ponteggio-space space t)))
                       (call-interactively (key-binding (kbd "TAB"))))
                     closed))
           (named-let next ((steps after) (ids ids) (closed closed))
             (and (equal (ponteggio-snapshot-test--closed)
                         (seq-filter (lambda (space) (member space closed))
                                     (seq-map #'car (ponteggio-snapshot-test--read))))
                  (or (null steps)
                      (let ((ids (ponteggio-garzone-test--step ids (car steps))))
                        ;; One that goes away and comes back is a new one.
                        (next (cdr steps) ids (funcall there closed)))))))))))
   (sinopia-law
    'list-opens-where-one-is
    "Opened, the list has the point on the garzone one is on, or on the space one is in.
The space is the one that has the directory of the buffer, and of two the inner one."
    (list (ponteggio-garzone-test--gen-steps) (sinopia-gen-nat)
          (sinopia-gen-element '(garzone "/w/api/" "/w/api/src/" "/w/web/x/y/" "/w/apiary/" "/"))
          ;; One space in another, or not.
          (sinopia-gen-element '(nil ((open 0 testo "/w/api/src/")))))
    (lambda (steps n from inner)
      (ponteggio-snapshot-test--with-list
       (lambda ()
         (let* ((ids (seq-reduce #'ponteggio-garzone-test--step (append steps inner) nil))
                (open (seq-filter #'ponteggio-garzone-test--get ids))
                (id (and (eq from 'garzone) open (nth (% n (length open)) open)))
                (spaces (seq-map #'car (ponteggio-snapshot-test--read)))
                (there (cond (id id)
                             ((stringp from)
                              (seq-some (lambda (space) (car (member space spaces)))
                                        (alist-get from '(("/w/api/" "/w/api/")
                                                          ("/w/api/src/" "/w/api/src/" "/w/api/")
                                                          ("/w/web/x/y/" "/w/web/"))
                                                   nil nil #'equal))))))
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
