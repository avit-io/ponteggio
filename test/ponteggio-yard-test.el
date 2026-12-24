;;; ponteggio-yard-test.el --- What the words of the claims mean here  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws are the claims of docs/design.org, and ponteggio-laws.el is written from them: it is
;; not to be touched.  Here is what each of their words means, and where the cases come from.
;;
;; What happens to the garzoni happens to Emacs, and is not a value.  So a yard is the steps that
;; lead to it, and a garzone its place among those opened.  The steps are taken once, on real
;; buffers, and all that one can see at the end is kept, a value: each word looks at a part of it.
;;
;; The words of the claims on looking at a work are in ponteggio-yard-review-test.el.
;;
;; `make test' loads the files by their names, and this one needs some others: its own is after.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'sinopia-law)
(require 'ponteggio)
(let ((here (file-name-directory (or load-file-name buffer-file-name))))
  (seq-do (lambda (name) (require name (expand-file-name (symbol-name name) here)))
          '(ponteggio-garzone-test ponteggio-seen-test ponteggio-snapshot-test ponteggio-test
                                    ponteggio-yard-review-test ponteggio-laws)))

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

(defconst yard-idle (mestiere-state-idle))
(defconst yard-gone (mestiere-state-gone))
(defconst yard-ready (mestiere-told-ready "s" nil))
(defconst yard-end (mestiere-told-end))
(defconst yard-note (mestiere-told-note "x"))
(defconst yard-back (mestiere-told-helped "h" t "ok"))
(defalias 'yard-says #'mestiere-told-said)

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
  (seq-reduce #'mestiere-known-after events nil))

(defun yard-goals (events) (alist-get 'goals (yard--known events)))
(defun yard-mode (events) (alist-get 'mode (yard--known events)))
(defun yard-said (events) (alist-get 'said (yard--known events)))
(defun yard-rest (events)
  (seq-remove (lambda (fact) (memq (car fact) '(goals mode said))) (yard--known events)))
(defun yard-answer (events) (mestiere-first-line (or (alist-get 'reply (yard--known events)) "")))
(defun yard-replies (pieces) (seq-map #'mestiere-told-reply pieces))
(defun yard-whole (pieces) (apply #'concat pieces))
(defalias 'yard-first-line #'mestiere-first-line)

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

;;;; La risposta nel terminale

;; A terminal is what one sees of it, a value: its state, what is open and what is known.

(defun yard--in-terminal (terminal happens)
  "TERMINAL after HAPPENS, called in the buffer of a garzone that is as it says."
  (pcase-let ((`(,state ,pending ,known) terminal))
    (with-temp-buffer
      (setq-local ponteggio-buffer-what (ponteggio-garzone-new 'claude "/w/" '(terminal)))
      (setq-local ponteggio-buffer-state state)
      (setq-local ponteggio-buffer-pending pending)
      (setq-local ponteggio-buffer-known known)
      ;; Who begins to wait says so in the echo area.
      (let ((inhibit-message t)) (funcall happens))
      (list ponteggio-buffer-state ponteggio-buffer-pending ponteggio-buffer-known))))

(defun yard-reports (terminal hook)
  (yard--in-terminal
   terminal (lambda () (ponteggio-state-tell (current-buffer) (mestiere-hook-told hook)))))

(defun yard-press (terminal key)
  (pcase-let ((`(,command ,event ,_) key))
    (yard--in-terminal
     terminal (lambda ()
                (let ((this-command command) (last-command-event event))
                  (ponteggio-garzone-hear-answer))))))

(defconst yard-working (mestiere-state-working))
(defun yard-how (terminal) (nth 0 terminal))
(defun yard-asking-p (terminal) (yard--tag-p (nth 1 terminal) 'ask))
(defun yard-known (terminal) (nth 2 terminal))
(defun yard-responds-p (key) (nth 2 key))
(defun yard-moves-on-p (hook) (not (memq (car hook) '(notice compact))))

(defconst yard-compacting
  (cadr (sinopia-codec-read ponteggio-event-codec
                            "{\"hook_event_name\":\"SessionStart\",\"source\":\"compact\"}")))

;;;; Una modifica, come la manda Claude Code

;; An edit is its places, each (GAP DROPPED ADDED): so many lines that stay, then so many that go
;; and so many that come in their place.  Between two places there are too many lines for one hunk.

(defun yard--edit-places (edit)
  "The places of EDIT with their lines: (KEPT DROPPED ADDED) each, and the lines after the last."
  (let ((lines (lambda (what place count)
                 (seq-map (lambda (n) (format "%s %d.%d" what place n)) (number-sequence 1 count)))))
    (append (seq-map-indexed (pcase-lambda (`(,gap ,dropped ,added) place)
                               (list (funcall lines "stays" place gap) (funcall lines "goes" place dropped)
                                     (funcall lines "comes" place added)))
                             edit)
            (list (list (funcall lines "stays" (length edit) 3) nil nil)))))

(defun yard-old-lines (edit)
  (seq-mapcat (pcase-lambda (`(,kept ,dropped ,_)) (append kept dropped)) (yard--edit-places edit)))
(defun yard-new-lines (edit)
  (seq-mapcat (pcase-lambda (`(,kept ,_ ,added)) (append kept added)) (yard--edit-places edit)))

(defun yard--hunks (edit)
  "The hunks of EDIT, as the structuredPatch of Claude Code: three lines around each place."
  (named-let next ((places (yard--edit-places edit)) (old 0) (new 0) (hunks nil))
    (pcase places
      (`((,kept ,dropped ,added) . ,(and rest `((,after . ,_) . ,_)))
       (let ((from (- (length kept) 3)))
         (next rest (+ old (length kept) (length dropped)) (+ new (length kept) (length added))
               (append hunks
                       (list `((oldStart . ,(+ old from 1)) (oldLines . ,(+ 6 (length dropped)))
                               (newStart . ,(+ new from 1)) (newLines . ,(+ 6 (length added)))
                               (lines . ,(vconcat (seq-map (lambda (line) (concat " " line)) (seq-drop kept from))
                                                  (seq-map (lambda (line) (concat "-" line)) dropped)
                                                  (seq-map (lambda (line) (concat "+" line)) added)
                                                  (seq-map (lambda (line) (concat " " line)) (seq-take after 3))))))))))
      (_ hunks))))

(defun yard-told-of (edit)
  "The patches read in what claude-agent-acp sends of EDIT: a diff a hunk, and all the hunks beside."
  (let* ((hunks (yard--hunks edit))
         (side (lambda (hunk mark)
                 (mapconcat (lambda (line) (substring line 1))
                            (seq-remove (lambda (line) (eq (aref line 0) mark)) (alist-get 'lines hunk))
                            "\n")))
         (update `((sessionUpdate . "tool_call_update") (toolCallId . "t")
                   (_meta (claudeCode (toolName . "Edit")
                                      (toolResponse (filePath . "f") (structuredPatch . ,(vconcat hunks)))))
                   (content . ,(vconcat (seq-map (lambda (hunk)
                                                   `((type . "diff") (path . "f")
                                                     (oldText . ,(funcall side hunk ?+))
                                                     (newText . ,(funcall side hunk ?-))))
                                                 hunks))))))
    (seq-map (pcase-lambda (`(change ,_ ,patch)) patch)
             (mestiere-acp-read `((method . "session/update") (params (update . ,update)))))))

(defun yard-patched (patches lines)
  "LINES after PATCHES, each hunk where it says, or an error if the lines there are not those."
  (pcase-let ((`(,at ,made)
               (seq-reduce
                (pcase-lambda (`(,at ,made) line)
                  (let ((text (substring line 1)))
                    (cond ((string-match "\\`@@ -\\([0-9]+\\)" line)
                           (let ((to (1- (string-to-number (match-string 1 line)))))
                             (list to (append made (seq-subseq lines at to)))))
                          ((eq (aref line 0) ?+) (list at (append made (list text))))
                          ((not (equal text (nth at lines))) (error "Not the line there: %s" text))
                          ((eq (aref line 0) ?-) (list (1+ at) made))
                          (t (list (1+ at) (append made (list text)))))))
                (seq-mapcat (lambda (patch) (seq-drop (split-string patch "\n" t) 2)) patches)
                (list 0 nil))))
    (append made (seq-drop lines at))))

(defconst yard-empty "")

(defun yard-patch (before after)
  (mestiere-acp-patch `((path . "f") (oldText . ,before) (newText . ,after))))

(defun yard-applied (patch before)
  "BEFORE after PATCH: its lines, and whether the last ends with a newline.
The patch says it with a line after the last one of a side, if it changes."
  (let* ((lines (split-string patch "\n" t))
         (bare (lambda (mark)
                 (seq-some #'identity
                           (seq-mapn (lambda (line next) (and (memq (aref line 0) mark) (eq (aref next 0) ?\\)))
                                     lines (cdr lines)))))
         (after (yard-patched
                 (list (mapconcat (lambda (line) (concat line "\n"))
                                  (seq-remove (lambda (line) (eq (aref line 0) ?\\)) lines) ""))
                 (split-string (string-remove-suffix "\n" before) "\n"))))
    (concat (string-join after "\n")
            (cond ((null after) "")
                  ((funcall bare '(?+ ?\s)) "")
                  ((funcall bare '(?-)) "\n")
                  ((string-suffix-p "\n" before) "\n")
                  (t "")))))

;;;; Ciò che si legge in un canale testo

(defun yard--in-session (name then)
  "Call THEN with the buffer of a session called NAME, with no agent behind; it is killed after."
  (let ((buffer (generate-new-buffer name)))
    (unwind-protect
        (save-window-excursion
          (with-current-buffer buffer
            (setq-local default-directory "/")
            (ponteggio-sessione-mode)
            (ponteggio-pontata-mark (ponteggio-garzone-new 'quiet "/" (ponteggio-channel-text "s")))
            (ponteggio-state-begin buffer))
          (funcall then buffer))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))

(defun yard--after-events (events then)
  "What THEN gives, called in the buffer of a session that was told EVENTS."
  (yard--in-session "session"
                    (lambda (buffer)
                      (let ((inhibit-message t))
                        (seq-do (lambda (event) (ponteggio-sessione-event buffer event)) events))
                      (with-current-buffer buffer (funcall then buffer)))))

(defconst yard-aside (mestiere-told-aside "h" (mestiere-told-reply "z")))
(defun yard-read (events)
  (yard--after-events events (lambda (_) (buffer-substring-no-properties (point-min) (point-max)))))

(defun yard--drawn (format)
  "What Emacs draws of FORMAT, a string of a header line: in batch it draws none.
A % is for Emacs, and says something else, but if there are two."
  (replace-regexp-in-string "%." (lambda (two) (if (equal two "%%") "%" "")) format t t))

(defun yard-on-top (texts)
  (yard--after-events (seq-map #'mestiere-told-goal texts)
                      (lambda (_)
                        (and header-line-format
                             (split-string (string-remove-prefix "Goals: [ ] " (yard--drawn header-line-format))
                                           " · \\[ \\] ")))))

(defun yard-reached (texts number)
  (yard--after-events (seq-map #'mestiere-told-goal texts)
                      (lambda (buffer)
                        (ponteggio-sessione-reach buffer number)
                        (seq-map #'cdr (ponteggio-known 'goals buffer)))))
(defun yard-only (texts number)
  (seq-map-indexed (lambda (_ place) (= (1+ place) number)) texts))

;;;; Ciò che scrivi e non dici

(defconst yard-written "fix it")
(defun yard-is-there-p (way) (eq way 'renamed))

(defun yard--written (way)
  "Write to a session and do not say it; it leaves its name, by WAY, and another takes it.
What is there when one writes to the other, and then to the first, and where that
is, and what the first is called: (OTHER FIRST WHERE NAME)."
  (let ((write (lambda (session)
                 (switch-to-buffer session)
                 (call-interactively #'ponteggio-sessione-write)
                 (buffer-string)))
        (before (buffer-list)))
    (unwind-protect
        (yard--in-session
         "claude"
         (lambda (first)
           (funcall write first)
           (insert yard-written)
           (pcase-exhaustive way
             ('closed (kill-buffer first))
             ('renamed (with-current-buffer first (rename-buffer "claude, before"))))
           (yard--in-session
            "claude"
            (lambda (other)
              (let ((for-the-other (funcall write other)))
                (append (list for-the-other)
                        (and (buffer-live-p first)
                             (list (funcall write first) (buffer-name) (buffer-name first)))))))))
      (seq-do #'kill-buffer (seq-filter (lambda (buffer) (string-prefix-p "*say: " (buffer-name buffer)))
                                        (seq-difference (buffer-list) before))))))

(defun yard-found-for-the-other (way) (nth 0 (yard--written way)))
(defun yard-found-again (way) (nth 1 (yard--written way)))
(defun yard-addressed (way) (string-remove-prefix "*say: " (string-remove-suffix "*" (nth 2 (yard--written way)))))
(defun yard-called (way) (nth 3 (yard--written way)))

;;;; Ciò che il modello sente di un comando

(defun yard--model-hears (planned result)
  "What the model hears when the one command of PLANNED ends with RESULT."
  (pcase-let ((`(ok ((,_ ,_ ,then))) planned))
    (mapconcat (pcase-lambda (`(out ,text)) text) (funcall then result) "")))

(defun yard-said-to-fail-p (code printed)
  (string-prefix-p (format "It failed (%d)" code)
                   (yard--model-hears (mestiere-harness-run-command '((command "test" "-f" "x")) "/")
                                      (sinopia-err (list 'exit code printed "")))))

(defun yard-found (lines)
  "LINES, all found by ripgrep in one file of a folder, as the model reads them."
  (let ((folder (file-name-as-directory (file-truename temporary-file-directory))))
    (seq-map (lambda (line) (string-trim-left line "a\\.sh:[0-9]+:"))
             (split-string
              (yard--model-hears
               (mestiere-harness-search '((pattern . ".")) folder)
               (sinopia-ok (apply #'concat (seq-map-indexed
                                            (lambda (line place) (format "%sa.sh:%d:%s\n" folder (1+ place) line))
                                            lines))))
              "\n" t))))

;;;; Il progetto scelto

(defun yard--from (place then)
  "Call THEN from PLACE: on a row of the list, on a title, in a worktree, in a file."
  (let ((work (generate-new-buffer " in the worktree")))
    (unwind-protect
        (ponteggio-snapshot-test--with-list
         (lambda ()
           (with-current-buffer work
             (setq-local default-directory "/w/api.ponteggio/one/lib/")
             (setq-local ponteggio-buffer-what
                         (ponteggio-garzone-new 'quiet "/w/api/" '(terminal) "/w/api.ponteggio/one/")))
           (let ((id (car (ponteggio-garzone-test--step nil '(open 0 testo "/w/api/"))))
                 (on (lambda (at)
                       (ponteggio-snapshot-test--on at)
                       (select-window (get-buffer-window "*Ponteggio*")))))
             (pcase-exhaustive place
               ('row (funcall on id))
               ('title (funcall on "/w/api/"))
               ('worktree (switch-to-buffer work))
               ('file (switch-to-buffer "*scratch*"))))
           (funcall then)))
      (kill-buffer work))))

(defun yard-opens-in (place project opening)
  "Where OPENING opens, or asks if it should, after C-x p p from PLACE to PROJECT."
  (let* ((top (file-name-as-directory (make-temp-file "chosen" t)))
         (chosen (expand-file-name project top))
         (project-list-file (expand-file-name "projects" top))
         (project--list 'unset)
         ;; Emacs can write it with a ~.
         (caught (lambda (directory) (throw 'opens (file-relative-name (expand-file-name directory) top)))))
    (unwind-protect
        (progn
          (make-directory (expand-file-name ".git" chosen) t)
          (yard--from
           place
           (lambda ()
             (catch 'opens
               (cl-letf (((symbol-function 'read-directory-name)
                          (lambda (_ &optional directory &rest _)
                            (funcall caught (or directory default-directory))))
                         ((symbol-function 'ponteggio-garzone)
                          (if (eq opening 'ponteggio-terminal)
                              (lambda (directory _) (funcall caught directory))
                            (symbol-function 'ponteggio-garzone)))
                         (project-switch-commands opening))
                 (project-switch-project chosen))))))
      (delete-directory top t))))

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
(defun yard-gen-text () (sinopia-gen-string "ab\n\n"))
(defun yard-gen-texts ()
  (sinopia-gen-list (sinopia-gen-element '("green tests" "100% coverage" "docs" "docs" "5%d of %b"))))
(defun yard-gen-number () (sinopia-gen-element '(0 1 2 3 4)))
(defun yard-gen-way () (sinopia-gen-element '(closed renamed)))
(defun yard-gen-pieces () (sinopia-gen-list (sinopia-gen-string "ab `\n")))

(defun yard-gen-terminal ()
  "A generator of garzoni in a terminal: after any hooks, and many of them ask."
  (sinopia-gen-map
   (pcase-lambda (`(,hooks ,last))
     (seq-reduce #'yard-reports (append hooks last) (list (mestiere-state-idle) nil nil)))
   (sinopia-gen-tuple
    (list (sinopia-gen-list (ponteggio-test--gen-event))
          (sinopia-gen-element '(nil nil ((prompt "go on") (permission "Bash" ((command . "make"))))
                                     ((prompt "go on") (notice "permission_prompt"))
                                     ((prompt "go on") (permission "Edit" nil) (notice "permission_prompt"))))))))

(defun yard-gen-key ()
  "A generator of keys: the command that takes it, its event, and whether it answers."
  (sinopia-gen-element
   '((eat-self-input ?\r t) (eat-self-input ?1 t) (eat-self-input 27 t) (eat-self-input backtab t)
     (vterm-send-return return t) (vterm--self-insert ?3 t) (term-send-raw ?2 t)
     (eat-self-input up nil) (eat-self-input ?a nil) (eat-self-input ?0 nil)
     (next-line ?\r nil) (undefined ?1 nil) (nil ?\r nil))))

(defalias 'yard-gen-hook #'ponteggio-test--gen-event)
(defun yard-gen-edit ()
  "A generator of edits that change something, in one place or in more."
  (sinopia-gen-map (lambda (places) (or places '((7 1 1))))
                   (sinopia-gen-list
                    (sinopia-gen-tuple (list (sinopia-gen-element '(7 8 12))
                                             (sinopia-gen-element '(1 2)) (sinopia-gen-element '(0 1 2)))))))
(defun yard-gen-printed () (sinopia-gen-element '("" "" "no such file\n")))
(defun yard-gen-code () (sinopia-gen-element '(0 1 1 2 127)))
(defun yard-gen-lines ()
  "A generator of lines of a file, and some name the folder the file is in."
  (let ((folder (file-name-as-directory (file-truename temporary-file-directory))))
    (sinopia-gen-list
     (sinopia-gen-element (list "make" (concat "cd " folder "build") (concat folder "run") "x = 1")))))
(defun yard-gen-place () (sinopia-gen-element '(row title worktree file)))
(defun yard-gen-folder () (sinopia-gen-element '("dagger/" "api/")))
(defun yard-gen-opening ()
  (sinopia-gen-element '(ponteggio-garzone ponteggio-sessione ponteggio-worktree-garzone
                                           ponteggio-worktree-sessione ponteggio-terminal)))

(seq-do #'ponteggio-laws-ert (ponteggio-laws))

(provide 'ponteggio-yard-test)
;;; ponteggio-yard-test.el ends here
