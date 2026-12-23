;;; ponteggio-yard-test.el --- What the words of the claims mean here  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws are the claims of docs/design.org, and ponteggio-laws.el is written from them: it is
;; not to be touched.  Here is what each of their words means, and where the cases come from.
;;
;; What happens to the garzoni happens to Emacs, and is not a value.  So a yard is the steps that
;; lead to it, and a garzone its place among those opened.  The steps are taken once, on real
;; buffers, and all that one can see at the end is kept, a value: each word looks at a part of it.
;;
;; `make test' loads the files by their names, and this one needs three others: its own is after.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sinopia-law)
(require 'ponteggio)
(let ((here (file-name-directory (or load-file-name buffer-file-name))))
  (seq-do (lambda (name) (require name (expand-file-name (symbol-name name) here)))
          '(ponteggio-garzone-test ponteggio-seen-test ponteggio-test ponteggio-laws)))

;;;; The yard

(defun yard--do (ids tokens step)
  "Make STEP happen to the garzoni IDS, and give the ids there are then.
TOKENS are those of the runs so far, the last first: (ID . TOKEN).  Besides the
steps of `ponteggio-seen-test--step' there are (preview) and (to PLACE DO WHAT),
of the garzone at PLACE: nothing, if it is not there."
  (pcase step
    ('(preview)
     (ponteggio-seen-test--choose (seq-keep #'ponteggio-garzone-test--get ids) nil)
     ids)
    (`(to ,place ,do . ,what)
     (when-let* ((id (nth place ids)) (buffer (ponteggio-garzone-test--get id)))
       (pcase-exhaustive do
         ('tell (ponteggio-garzone-test--told buffer (car what)))
         ('late (ponteggio-garzone-test--tell
                 (alist-get id (cdr (member (assoc id tokens) tokens)) nil nil #'equal)
                 (ponteggio-garzone-test--channel buffer) (car what)))
         ('rename (with-current-buffer buffer (rename-buffer (car what) t)))
         ('restart (ponteggio-garzone-test--told buffer '((end) . (end)))
                   (with-current-buffer buffer (ponteggio-garzone-again)))
         ('see (ponteggio-seen-test--show buffer))
         ('choose (ponteggio-seen-test--choose (seq-keep #'ponteggio-garzone-test--get ids) buffer))))
     ids)
    (_ (ponteggio-seen-test--step ids step))))

(defun yard--garzone (id asked tokens programs)
  "All that one can see of the garzone ID, that ASKED opened: an alist, nil if it is closed.
TOKENS are those of the runs, and PROGRAMS the directories whose programs were
asked for, the last first: each (ID . WHAT)."
  (when-let* ((buffer (ponteggio-garzone-test--get id)))
    (pcase-let ((`((,name (garzone ,_ . ,who)) . ,how) (ponteggio-garzone-test--see id))
                (`(open ,_ ,channel ,folder . ,worktree) asked))
      `((id . ,id) (name . ,name) (who . ,who)
        (unnamed . (,who ,how))
        (look . (,name ,who ,how))
        (asked . (quiet ,folder ,(if (eq channel 'testo) '(text "s-1") '(terminal)) ,(car worktree)))
        (works-in . ,(buffer-local-value 'default-directory buffer))
        (programs-of . ,(alist-get id programs nil nil #'equal))
        (runs . ,(seq-count (lambda (run) (equal (car run) id)) tokens))
        (missed . ,(and (member id (ponteggio-seen-test--missed)) t))
        (shown . ,(eq (window-buffer) buffer))
        (works . ,(ponteggio-seen-test--works id))))))

(defun yard--see (steps)
  "All that one can see after STEPS: the garzoni, how many are strangers, and who listens."
  (let ((asked nil))
    (cl-letf (((symbol-function 'ponteggio-garzone-environment-of)
               (lambda (directory) (setq asked directory) nil)))
      (ponteggio-garzone-test--in-a-yard
       (lambda ()
         (switch-to-buffer "*scratch*")
         (delete-other-windows)
         (ponteggio-seen-test--draw)
         (pcase-let
             ((`(,ids ,tokens ,programs)
               (seq-reduce
                (pcase-lambda (`(,ids ,tokens ,programs) step)
                  (setq asked nil)
                  (let* ((ids (yard--do ids tokens step))
                         (runs (seq-keep (lambda (id)
                                           (when-let* ((buffer (ponteggio-garzone-test--get id)))
                                             (cons id (buffer-local-value 'ponteggio-garzone-token buffer))))
                                         ids))
                         (new (seq-difference runs tokens)))
                    (list ids (append new tokens)
                          (if (and asked new) (cons (cons (caar new) asked) programs) programs))))
                steps '(nil nil nil))))
           (list (seq-mapn (lambda (id asked) (yard--garzone id asked tokens programs))
                           ids (seq-filter (lambda (step) (eq (car step) 'open)) steps))
                 (length (seq-difference (seq-map #'ponteggio-garzone-id (ponteggio-garzone-test--all)) ids))
                 (and (memq 'ponteggio-finished--look-after minibuffer-exit-hook) t))))))))

(defvar yard--seen (make-hash-table :test #'equal)
  "What was seen of each yard.  The laws have the same cases, and look at one many times.")

(defun yard--of (yard)
  "What `yard--see' sees of YARD, looked at once."
  (or (gethash yard yard--seen) (puthash yard (yard--see yard) yard--seen)))

(defun yard--part (yard garzone part)
  "PART of what one sees of GARZONE in YARD, or nil if it is not there."
  (alist-get part (nth garzone (car (yard--of yard)))))

(defun yard--then (yard &rest step)
  "YARD, and then STEP."
  (append yard (list step)))

;;;; Il garzone

(defun yard-there-p (yard garzone) (and (yard--part yard garzone 'id) t))
(defun yard-look (yard garzone) (yard--part yard garzone 'look))
(defun yard-name (yard garzone) (yard--part yard garzone 'name))
(defun yard-tells (yard garzone news) (yard--then yard 'to garzone 'tell news))
(defun yard-who (yard garzone) (yard--part yard garzone 'who))
(defun yard-asked (yard garzone) (yard--part yard garzone 'asked))
(defun yard-one-id-p (yard garzone other) (equal (yard--part yard garzone 'id) (yard--part yard other 'id)))
(defun yard-strangers (yard) (nth 1 (yard--of yard)))
(defun yard-space (yard garzone) (nth 1 (yard-who yard garzone)))
(defun yard-worktree (yard garzone) (nth 3 (yard-who yard garzone)))
(defun yard-has-worktree-p (yard garzone) (and (yard-worktree yard garzone) t))
(defun yard-works-in (yard garzone) (yard--part yard garzone 'works-in))
(defun yard-has-programs-p (yard garzone) (and (yard-programs-of yard garzone) t))
(defun yard-programs-of (yard garzone) (yard--part yard garzone 'programs-of))
(defun yard-unnamed (yard garzone) (yard--part yard garzone 'unnamed))
(defun yard-rename (yard garzone new) (yard--then yard 'to garzone 'rename new))
(defun yard-again (yard garzone) (yard--then yard 'to garzone 'restart))
(defun yard-runs (yard garzone) (yard--part yard garzone 'runs))
(defun yard-tells-late (yard garzone news) (yard--then yard 'to garzone 'late news))

;;;; Lo stato

(defun yard--tag-p (events &rest tags) (and (seq-some (lambda (event) (memq (car event) tags)) events) t))

(defconst yard-idle (ponteggio-state-idle))
(defconst yard-gone (ponteggio-state-gone))
(defconst yard-ready (ponteggio-told-ready "s" nil))
(defconst yard-end (ponteggio-told-end))
(defconst yard-note (ponteggio-told-note "x"))
(defalias 'yard-says #'ponteggio-told-said)

(defun yard-state (events) (car (ponteggio-test--after events)))
(defun yard-open (events) (cdr (ponteggio-test--after events)))
(defun yard-waits-p (state) (eq (car state) 'waiting))
(defun yard-asks-p (events) (yard--tag-p events 'ask))
(defun yard-helped-p (events) (yard--tag-p events 'helper))
(defun yard-turn-p (events) (yard--tag-p events 'said))
(defun yard-speaks-p (event) (yard--tag-p (list event) 'said))
(defun yard-closes-p (event) (yard--tag-p (list event) 'done 'end 'ready))
(defun yard-revives-p (events) (yard--tag-p events 'ready 'said))
(defun yard-silent-p (events) (not (yard--tag-p events 'said)))

(defun yard--known (events)
  "What is known after EVENTS."
  (seq-reduce #'ponteggio-known-after events nil))

(defun yard-goals (events) (alist-get 'goals (yard--known events)))
(defun yard-mode (events) (alist-get 'mode (yard--known events)))
(defun yard-said (events) (alist-get 'said (yard--known events)))
(defun yard-rest (events)
  (seq-remove (lambda (fact) (memq (car fact) '(goals mode said))) (yard--known events)))
(defun yard-answer (events) (ponteggio-first-line (or (alist-get 'reply (yard--known events)) "")))
(defun yard-replies (pieces) (seq-map #'ponteggio-told-reply pieces))
(defun yard-whole (pieces) (apply #'concat pieces))
(defalias 'yard-first-line #'ponteggio-first-line)

;;;; Chi ha finito

(defun yard-happens (yard step) (append yard (list step)))
(defun yard-missed-p (yard garzone) (yard--part yard garzone 'missed))
(defun yard-shown-p (yard garzone) (yard--part yard garzone 'shown))
(defun yard-works-p (yard garzone) (yard--part yard garzone 'works))
(defun yard-stops (yard garzone ending) (yard--then yard 'to garzone 'tell ending))
(defun yard-see (yard garzone) (yard--then yard 'to garzone 'see))
(defun yard-preview (yard) (yard--then yard 'preview))
(defun yard-choose (yard garzone) (yard--then yard 'to garzone 'choose))
(defun yard-listens-p (yard) (nth 2 (yard--of yard)))

(defun yard-restarts-p (yard step garzone)
  "Whether STEP, after YARD, starts GARZONE again."
  (let ((opened (seq-count (lambda (step) (eq (car step) 'open)) yard)))
    (and (eq (car step) 'again) (= (% (nth 1 step) opened) garzone))))

;;;; Where the cases come from

(defun yard-gen-garzone ()
  "A generator of places among those opened: the first two are always there."
  (sinopia-gen-element '(0 0 1 1 2 3)))

(defun yard-gen-yard ()
  "A generator of yards: any steps, and then some that finish unseen, and some that begin.
In some, one works in a worktree, and in some one looks at a garzone at the end.
In a few nobody has said anything yet: what happens the first time is seen there."
  (sinopia-gen-map
   (pcase-lambda (`(,opening ,steps ,finish ,begin ,look ,fresh))
     ;; The first two are one in each channel, and what happens knows it.
     (if fresh (append (seq-take steps 2) opening)
       (append (seq-take steps 2) opening (seq-drop steps 2) '((away))
               (seq-mapcat (lambda (place) `((to ,place tell ((prompt "go on") . (said "go on")))
                                             (to ,place tell ((stop "Done.") . (done t)))))
                           finish)
               (seq-map (lambda (place) `(to ,place tell ((prompt "again") . (said "again")))) begin)
               look)))
   (sinopia-gen-tuple
    (list (sinopia-gen-element '(nil ((open 0 testo "/w/api/" "/w/api.ponteggio/pdf/")) ((open 0 terminale "/w/web/" "/w/web.ponteggio/css/"))))
          (ponteggio-seen-test--gen-steps)
          (sinopia-gen-element '(nil (0 1) (0 1) (1 0) (0 1 2)))
          (sinopia-gen-element '(nil nil (0) (1) (0 1) (0 1)))
          (sinopia-gen-element '(nil ((look 0)) ((look 1)) ((look 0))))
          (sinopia-gen-element '(nil nil nil nil nil t))))))

(defun yard-gen-step ()
  "A generator of what can happen next."
  (sinopia-gen-one-of
   (list (sinopia-gen-map (pcase-lambda (`(,place ,news)) `(tell ,place ,news))
                          (sinopia-gen-tuple (list (yard-gen-garzone) (yard-gen-news))))
         (sinopia-gen-tuple (list (sinopia-gen-element '(look again close)) (yard-gen-garzone)))
         (sinopia-gen-element '((away) (nothing) (preview))))))

(defun yard-gen-ending ()
  "A generator of the news with which one stops."
  (sinopia-gen-element '(((stop "Done.") . (done t)) ((end) . (end)))))

(defalias 'yard-gen-news #'ponteggio-garzone-test--gen-event)
(defun yard-gen-name () (sinopia-gen-element '("its new name" "another")))

(defun yard-gen-event ()
  "A generator of what a garzone tells next: often that something has ended."
  (sinopia-gen-one-of
   (list (sinopia-gen-element ponteggio-test--told)
         (sinopia-gen-element '((done t) (done nil) (end) (ready "s" nil))))))

(defun yard-gen-events ()
  "A generator of what a garzone has told: any events, and then, in some, a turn.
It goes on, or it has ended and a helper is not back."
  (sinopia-gen-map
   (lambda (parts) (apply #'append parts))
   (sinopia-gen-tuple
    (list (ponteggio-test--gen-turns)
          (sinopia-gen-element '(nil ((said "x")) ((said "x") (use "Write" "{}")) ((said "x") (reply "y"))
                                      ((said "x") (helper "h" "a") (done t))))))))

(defalias 'yard-gen-late #'ponteggio-test--gen-turns)
(defalias 'yard-gen-later #'ponteggio-test--gen-turns)
(defun yard-gen-order () (sinopia-gen-element '("fix it" "a\nb")))
(defun yard-gen-pieces () (sinopia-gen-list (sinopia-gen-string "ab `\n")))

(seq-do #'ponteggio-laws-ert (ponteggio-laws))

(provide 'ponteggio-yard-test)
;;; ponteggio-yard-test.el ends here
