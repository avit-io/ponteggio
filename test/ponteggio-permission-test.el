;;; ponteggio-permission-test.el --- The laws of leave, of the space, and of the tools  -*- lexical-binding: t; -*-

;;; Commentary:
;; What a model may do through the loop, and a garzone through the tools: the laws that
;; docs/design.org names under « I permessi e gli strumenti ».
;;
;; A plan has functions in it, which do not read as a counterexample.  What is generated is a
;; recipe, a value, and the plan is made of it.  What a plan does is a list of steps, in order,
;; walked here and not by who carries it out: who asks and who does are both seen.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'sinopia-law)
(require 'ponteggio-harness)

;;;; Plans, as recipes

(defconst ponteggio-permission-test--programs
  '("git" "make" "/usr/bin/make" "sh" "/bin/sh" "python3.13" "sh -c ls" "git\tstatus" "my \"prog\"")
  "Programs: some run others, and some have a name that reads as a command.")

(defconst ponteggio-permission-test--words '("-c" "ls" "a b" "" "x\ty" "say \"hi\"" "è\n" "\\" "\e1")
  "Arguments: some are easily taken for two, or for none.")

(defun ponteggio-permission-test--gen-command ()
  "A generator of commands, lists of strings: the program, and up to two arguments."
  (sinopia-gen-map
   (pcase-lambda (`(,program ,words ,many)) (cons program (seq-take words many)))
   (sinopia-gen-tuple
    (list (sinopia-gen-element ponteggio-permission-test--programs)
          (sinopia-gen-tuple (list (sinopia-gen-element ponteggio-permission-test--words)
                                   (sinopia-gen-element ponteggio-permission-test--words)))
          (sinopia-gen-element '(0 1 2))))))

(defun ponteggio-permission-test--gen-change ()
  "A generator of what changes the world: a write or a command, as a recipe."
  (sinopia-gen-one-of
   (list (sinopia-gen-map (lambda (path) (list 'write path "text"))
                          (sinopia-gen-element '("/w/a" "/w/a b" "/w/\"c\"")))
         (sinopia-gen-map (pcase-lambda (`(,tag ,command)) (list tag command nil))
                          (sinopia-gen-tuple (list (sinopia-gen-element '(run live))
                                                   (ponteggio-permission-test--gen-command)))))))

(defun ponteggio-permission-test--gen-near (change)
  "A generator of changes that CHANGE could be taken for, and of any other."
  (sinopia-gen-one-of
   (cons (ponteggio-permission-test--gen-change)
         (pcase change
           (`(,(and tag (or 'run 'live)) ,command ,_)
            (list (sinopia-gen-element
                   (seq-map (lambda (command) (list tag command nil))
                            (list command
                                  (list (string-join command " "))
                                  (or (split-string (string-join command " ") "[ \t\n]+" t) command)
                                  (list (car command) "other")
                                  (append command '("")))))))))))

(defun ponteggio-permission-test--gen-recipe (changing)
  "A generator of recipes of plans; of plans that only read, unless CHANGING.
What a reading, a command or a question goes on with is a recipe too."
  (lambda (seed size)
    (sinopia-gen-run
     (sinopia-gen-list
      (sinopia-gen-one-of
       (append
        (list (sinopia-gen-map (lambda (text) (list 'out text)) (sinopia-gen-string "ab"))
              (sinopia-gen-map
               (pcase-lambda (`(,tag ,then)) (list tag (if (eq tag 'read) "/w/a" '("ls")) then))
               (sinopia-gen-tuple (list (sinopia-gen-element '(read ask))
                                        (lambda (seed _)
                                          (sinopia-gen-run
                                           (ponteggio-permission-test--gen-recipe changing)
                                           seed (/ size 3)))))))
        ;; More changes than readings, so that an always meets what it is leave for.
        (and changing
             (make-list 4 (sinopia-gen-map
                           (pcase-lambda (`(,change ,then))
                             (pcase change
                               (`(write . ,_) change)
                               (`(,tag ,command ,_) (list tag command then))))
                           (sinopia-gen-tuple
                            (list (ponteggio-permission-test--gen-change)
                                  (lambda (seed _)
                                    (sinopia-gen-run (ponteggio-permission-test--gen-recipe changing)
                                                     seed (/ size 3)))))))))))
     seed (min size 6))))

(defun ponteggio-permission-test--plan (recipe)
  "The plan RECIPE says."
  (seq-map (pcase-lambda (`(,tag ,what ,then))
             (pcase tag
               ('out (sinopia-effect-out what))
               ('write (sinopia-effect-write what then))
               (_ (list tag what (lambda (_) (ponteggio-permission-test--plan then))))))
           recipe))

(defun ponteggio-permission-test--steps (plan answers)
  "What PLAN does, in order, when a person gives ANSWERS and then is not there.
Each step is an effect without what it goes on with; a question has its answer."
  (named-let next ((plan plan) (answers answers) (done nil))
    (pcase plan
      ('nil (reverse done))
      (`((prompt ,question ,k) . ,rest)
       (next (append (funcall k (if answers (sinopia-ok (car answers)) (sinopia-err 'no-person))) rest)
             (cdr answers) (cons (list 'prompt question (car answers)) done)))
      ((and `((,tag ,what ,k) . ,rest) (guard (memq 'k (assq tag sinopia-effect-kinds))))
       (next (append (funcall k (sinopia-ok "")) rest) answers (cons (list tag what) done)))
      (`(,effect . ,rest) (next rest answers (cons effect done))))))

(defun ponteggio-permission-test--change-p (step)
  "Whether STEP changes the world."
  (memq (car step) '(write run live)))

(defun ponteggio-permission-test--covers (said change)
  "Whether always, said to the change SAID, is leave for CHANGE.
The rule of the design, said here again: a write is for every write; a command
is for its program, or for itself if the program runs others."
  (pcase (list said change)
    (`((write . ,_) (write . ,_)) t)
    (`((,(or 'run 'live) ,said . ,_) (,(or 'run 'live) ,command . ,_))
     (or (equal said command)
         (and (equal (car said) (car command))
              (not (member (car said) '("sh" "/bin/sh" "python3.13"))))))))

(defun ponteggio-permission-test--gen-answers ()
  "A generator of what a person answers: yes, always, no, and what is none of these."
  (sinopia-gen-list (sinopia-gen-element '("y" "y" "a" "a" "a" "n" "yes"))))

;;;; Leave

(sinopia-law-ert
 (sinopia-law 'permission-reading-asks-nothing
              "A plan that changes nothing is done as it is, and asks nothing."
              (list (ponteggio-permission-test--gen-recipe nil))
              (lambda (recipe)
                (let ((plan (ponteggio-permission-test--plan recipe)))
                  (equal (ponteggio-permission-test--steps (ponteggio-harness-guard plan nil) nil)
                         (ponteggio-permission-test--steps plan nil))))))

(sinopia-law-ert
 (sinopia-law 'permission-no-change-without-a-yes
              "Each change comes right after a yes to it, or after an always that is leave for it.
A no, or no answer, is no change, and the model is told; and with a yes to all,
the plan does what it did."
              (list (ponteggio-permission-test--gen-recipe t) (ponteggio-permission-test--gen-answers))
              (lambda (recipe answers)
                (let* ((plan (ponteggio-permission-test--plan recipe))
                       (guarded (ponteggio-harness-guard plan nil)))
                  (and (named-let next ((steps (ponteggio-permission-test--steps guarded answers))
                                        (always nil))
                         (pcase steps
                           ('nil t)
                           (`((prompt ,question ,(or "y" "a")) ,change . ,rest)
                            (and (ponteggio-permission-test--change-p change)
                                 (equal question
                                        (concat (ponteggio-harness-question
                                                 (append change (and (not (cddr change)) '(nil))))
                                                "\n"))
                                 (next rest (if (equal (nth 2 (car steps)) "a")
                                                (cons change always)
                                              always))))
                           (`((prompt ,question ,_) (out ,told) . ,rest)
                            (and (equal told (concat "The user said no to: " question))
                                 (next rest always)))
                           (`((prompt . ,_) . ,_) nil)
                           (`(,step . ,rest)
                            (and (or (not (ponteggio-permission-test--change-p step))
                                     (seq-some (lambda (said)
                                                 (ponteggio-permission-test--covers said step))
                                               always))
                                 (next rest always)))))
                       (equal (seq-remove (lambda (step) (eq (car step) 'prompt))
                                          (ponteggio-permission-test--steps
                                           guarded (make-list 1000 "y")))
                              (ponteggio-permission-test--steps plan nil)))))))

;; Effects that Sinopia has not, one for each thing an effect can do.  They are added to its sum
;; and to its kinds, as it would add them, and Ponteggio is told nothing.
(defconst ponteggio-permission-test--added
  '((erase changes) (move changes k) (look reads k) (note says) (quit leaves))
  "Rows as those of `sinopia-effect-kinds', of effects that are not there.")

(defun ponteggio-permission-test--with-added (thunk)
  "Call THUNK where Sinopia has the effects of `ponteggio-permission-test--added' too."
  (let ((sinopia-effect-kinds (append sinopia-effect-kinds ponteggio-permission-test--added))
        (sinopia-effect
         (sinopia-data 'sinopia-effect
                       (append '((out text) (say text) (write path text) (read path k) (ask argv k)
                                 (run argv k) (live argv k) (prompt text k) (exit code))
                               (seq-map (pcase-lambda (`(,tag ,_ . ,k)) (append (list tag 'what) k))
                                        ponteggio-permission-test--added)))))
    (funcall thunk)))

(sinopia-law-ert
 (sinopia-law 'permission-goes-by-the-kind
              "What changes the world Sinopia says, and it is asked, also of an effect not there yet.
Of every effect there is, and of some that could be: a change is done after a
yes and not after a no, and nothing else is asked; and so for what follows it.
An always, said to a change nobody knows, is for that one."
              (list (sinopia-gen-element (append sinopia-effect-kinds ponteggio-permission-test--added))
                    (sinopia-gen-element '("y" "a" "n" nil)))
              (pcase-lambda (`(,tag ,kind . ,k) answer)
                (ponteggio-permission-test--with-added
                 (lambda ()
                   (let* ((command (memq tag '(ask run live)))
                          (what (cond (command '("ls")) ((eq tag 'exit) 0) (t "/w/a b")))
                          (words (cond (command "run ls")
                                       ((eq tag 'write) "write /w/a b")
                                       (t (format "%s \"/w/a b\"" tag))))
                          (step (append (list tag what) (and (eq tag 'write) '("x"))))
                          (yes (member answer '("y" "a")))
                          (after '((erase "/w/b")))
                          (asked (lambda (words does)
                                   (cons (list 'prompt (concat words "\n") answer)
                                         (if yes does
                                           (list (list 'out (format "The user said no to: %s\n" words)))))))
                          (follows (and k (funcall asked "erase /w/b" after)))
                          (steps (ponteggio-permission-test--steps
                                  (ponteggio-harness-guard
                                   (list (append step (and k (list (lambda (_) after))))) nil)
                                  (list answer answer))))
                     (and (equal steps
                                 (pcase tag
                                   ('prompt (cons (list 'prompt what answer) follows))
                                   ((guard (eq kind 'changes)) (funcall asked words (cons step follows)))
                                   (_ (cons step follows))))
                          (or (not (memq tag '(erase move)))
                              (equal (ponteggio-harness-always-of words) words)))))))))

(sinopia-law-ert
 (sinopia-law 'permission-always-is-no-wider
              "After an always, what is done without asking is what that always says, and no more.
In the plan it is said in, and in the plans that come after it in the garzone,
which know it by its question: so the question reads back as that command."
              (list (sinopia-gen-bind
                     (ponteggio-permission-test--gen-change)
                     (lambda (change)
                       (sinopia-gen-map (lambda (other) (list change other))
                                        (ponteggio-permission-test--gen-near change)))))
              (pcase-lambda (`(,said ,then))
                (let* ((asks (lambda (steps) (seq-count (lambda (step) (eq (car step) 'prompt)) steps)))
                       (plan #'ponteggio-permission-test--plan)
                       (question (ponteggio-harness-question (car (funcall plan (list said)))))
                       (asked (if (ponteggio-permission-test--covers said then) 0 1)))
                  (and (pcase said
                         (`(write . ,_) t)
                         (`(,_ ,command ,_)
                          (equal (split-string-and-unquote (string-trim question) " +")
                                 (cons "run" command))))
                       (equal (funcall asks (ponteggio-permission-test--steps
                                             (ponteggio-harness-guard (funcall plan (list said then)) nil)
                                             '("a")))
                              (1+ asked))
                       (equal (funcall asks (ponteggio-permission-test--steps
                                             (ponteggio-harness-guard
                                              (funcall plan (list then))
                                              (list (ponteggio-harness-always-of (string-trim question))))
                                             nil))
                              asked))))))

;;;; The space

(defun ponteggio-permission-test--touched (plan)
  "The paths PLAN touches, whatever is answered to what it asks of the world."
  (named-let next ((plan plan))
    (seq-mapcat (lambda (effect)
                  (pcase effect
                    (`(write ,path ,_) (list path))
                    (`(read ,path ,k)
                     (cons path (append (next (funcall k (sinopia-ok "old")))
                                        (next (funcall k (sinopia-err 'missing))))))
                    (`(,(or 'ask 'run) ,argv ,k)
                     (cons (car (last argv))
                           (append (next (funcall k (sinopia-ok "")))
                                   (next (funcall k (sinopia-err '(exit 1 "" "")))))))))
                plan)))

(defun ponteggio-permission-test--with-far (thunk)
  "Call THUNK, and give what it gives, or `far' if it went to another machine.
A name that begins with /far: is of one, as those of Tramp: to handle the name
is no going, and to look at the file is."
  (let* ((went nil)
         (far (lambda (operation &rest arguments)
                (let ((inhibit-file-name-handlers file-name-handler-alist)
                      (inhibit-file-name-operation operation))
                  (cond ((eq operation 'file-remote-p) "/far:")
                        ((string-match-p "\\`\\(expand-file-name\\|.*file-name-.*\\|.*-file-name\\)\\'"
                                         (symbol-name operation)))
                        (t (setq went t)))
                  (if (eq operation 'file-remote-p)
                      "/far:"
                    (let ((file-name-handler-alist nil)) (apply operation arguments))))))
         (given (let ((file-name-handler-alist (cons (cons "\\`/far:" far) file-name-handler-alist)))
                  (funcall thunk))))
    (if went 'far given)))

(defun ponteggio-permission-test--gen-path ()
  "A generator of paths a model could say: where they begin, and their parts.
ROOT is the folder one works in, and BESIDE one whose name begins as its."
  (sinopia-gen-map
   (pcase-lambda (`(,beginning ,parts)) (concat beginning (string-join parts "/")))
   (sinopia-gen-tuple
    (list (sinopia-gen-element '("" "" "" "" "/" "~/" "ROOT/" "ROOT" "/far:h:/" "../../../../far:h:/"
                                 "../BESIDE/" "../"))
          (sinopia-gen-map (lambda (parts) (seq-take parts 3))
                           (sinopia-gen-list
                            (sinopia-gen-element '("a" "sub" "b" "in" "out" "leak" ".." "." "new"))))))))

(sinopia-law-ert
 (sinopia-law 'space-is-the-boundary
              "No tool makes a plan that touches what is outside the folder, however it is named.
Not up, not by a link, not in a folder whose name begins the same, and not on
another machine, which is not even called."
              (list (sinopia-gen-element (seq-filter
                                          (lambda (tool) (assq 'path (alist-get 'properties (nth 3 tool))))
                                          (append ponteggio-harness-tools-reading
                                                  ponteggio-harness-tools-changing)))
                    (ponteggio-permission-test--gen-path))
              (lambda (tool path)
                (let* ((top (file-truename (file-name-as-directory (make-temp-file "space" t))))
                       (root (expand-file-name "w" top))
                       (path (string-replace "BESIDE" "w2" (string-replace "ROOT" root path)))
                       (arguments `((path . ,path) (pattern . "x") (content . "x")
                                    (old . "old") (new . "x"))))
                  (unwind-protect
                      (progn
                        (seq-do (lambda (folder) (make-directory (expand-file-name folder top) t))
                                '("w/sub" "w2" "elsewhere"))
                        (seq-do (lambda (file) (write-region "old" nil (expand-file-name file top) nil 'quiet))
                                '("w/a" "w/sub/b" "w2/a" "elsewhere/b"))
                        (make-symbolic-link "sub" (expand-file-name "in" root))
                        (make-symbolic-link "../elsewhere" (expand-file-name "out" root))
                        (make-symbolic-link "../elsewhere/b" (expand-file-name "leak" root))
                        (pcase (ponteggio-permission-test--with-far
                                (lambda ()
                                  (condition-case nil (funcall (nth 4 tool) arguments root)
                                    (error '(err "as `ponteggio-harness-plan' says it")))))
                          (`(ok ,plan)
                           (seq-every-p
                            (lambda (path)
                              (string-prefix-p (file-name-as-directory root)
                                               (file-name-as-directory (file-truename path))))
                            (ponteggio-permission-test--touched plan)))
                          (`(err ,_) t)))
                    (delete-directory top t))))))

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
