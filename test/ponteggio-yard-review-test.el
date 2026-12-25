;;; ponteggio-yard-review-test.el --- What the words of looking at a work mean here  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws are claims of docs/design.org, under « Il worktree », and ponteggio-yard-test.el makes
;; tests of them.  Here is what the words of those that are of looking mean, and where the cases
;; come from.
;;
;; A work is the steps that lead to it.  They are taken once, on a repository of git that is made
;; for them and thrown away, and all that the claims ask of it is kept, a value.  What the two had
;; when they parted is not asked of git: it is what was written down when it happened.

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)
(require 'ponteggio)
(require 'ponteggio-worktree-test
         (expand-file-name "ponteggio-worktree-test"
                           (file-name-directory (or load-file-name buffer-file-name))))

;;;; The files

(defconst review-test--files '("a" "d" "sub/b" "è nuovo" "build/o" "build/t")
  "The files of a work.  Of build/ git is told to ignore all, and it has t already.")

(defun review-test--content (file)
  "How FILE is: (TEXT RUNS), its bytes and whether it runs, (link WHERE), or nil if it is not there."
  (pcase (file-attributes file)
    ('nil nil)
    (`(t . ,_) nil)
    (`(,(and (pred stringp) where) . ,_) (list 'link where))
    (_ (list (with-temp-buffer
               (set-buffer-multibyte nil)
               (insert-file-contents-literally file)
               (buffer-string))
             (file-executable-p file)))))

(defun review-test--put (file content)
  "Make FILE as CONTENT is."
  (when (file-attributes file) (delete-file file))
  (pcase content
    ('nil nil)
    (`(link ,where) (make-directory (file-name-directory file) t) (make-symbolic-link where file))
    (`(,text ,runs)
     (make-directory (file-name-directory file) t)
     (let ((coding-system-for-write 'no-conversion)) (write-region text nil file nil 'silent))
     (set-file-modes file (if runs #o755 #o644)))))

(defun review-test--contents (top &optional files)
  "How FILES are in TOP, or all: each (NAME . CONTENT)."
  (seq-map (lambda (name) (cons name (review-test--content (expand-file-name name top))))
           (or files review-test--files)))

;;;; What one reads

(defun review-test--with-patch (patch then)
  "What THEN gives, called with a folder, not of git, and the name of a file in it that has PATCH."
  (let ((folder (file-name-as-directory (make-temp-file "patched" t))))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region patch nil (expand-file-name "the patch" folder) nil 'silent))
          (funcall then folder "the patch"))
      (delete-directory folder t))))

(defun review-test--names (patch)
  "The files that are in PATCH, as git itself reads it."
  (unless (equal patch "")
    (review-test--with-patch
     patch (lambda (folder file)
             (seq-map (lambda (line) (string-join (seq-drop (split-string line "\t") 2) "\t"))
                      (split-string (ponteggio-worktree-test--git folder "apply" "--numstat" "-z" file)
                                    "\0" t))))))

;;;; What happens to a work

(defun review-test--commit (top)
  "Commit all there is in TOP, and give how its files are in that commit."
  (ponteggio-worktree-test--git top "add" "-A")
  (ponteggio-worktree-test--git top "commit" "-q" "--allow-empty" "-m" "more")
  (review-test--contents top (split-string (ponteggio-worktree-test--git top "ls-files" "-z") "\0" t)))

(defun review-test--merge (top commit)
  "Join COMMIT to what TOP has; where the two clash, COMMIT is right."
  (condition-case nil
      (ponteggio-worktree-test--git top "merge" "-q" "--no-edit" "-X" "theirs" commit)
    (error
     (seq-do (lambda (file)
               (condition-case nil
                   (ponteggio-worktree-test--git top "checkout" "--theirs" "--" file)
                 (error (ponteggio-worktree-test--git top "rm" "-q" "-f" "--ignore-unmatch" "--" file))))
             (split-string (ponteggio-worktree-test--git top "diff" "--name-only" "--diff-filter=U" "-z")
                           "\0" t))))
  (review-test--commit top))

(defun review-test--step (yours his known step)
  "Make STEP happen to YOURS and HIS, two folders, and give what is KNOWN then.
KNOWN is an alist: how the files were as the two parted, in your last commit and
in his, and the names he has touched."
  (let ((now (lambda (&rest more) (append more known))))
    (pcase-exhaustive step
      (`(he ,name ,content)
       (review-test--put (expand-file-name name his) content)
       (funcall now (cons 'touched (cons name (alist-get 'touched known)))))
      ;; The text is as it was, and only whether it runs is not.
      (`(he-turns ,name)
       (pcase (review-test--content (expand-file-name name his))
         (`(,(and (pred stringp) text) ,runs) (review-test--step yours his known `(he ,name (,text ,(not runs)))))
         (_ known)))
      (`(you ,name ,content) (review-test--put (expand-file-name name yours) content) known)
      (`(both ,name ,content)
       (review-test--step yours his (review-test--step yours his known `(he ,name ,content)) `(you ,name ,content)))
      ('(he-adds) (ponteggio-worktree-test--git his "add" "-A") known)
      ('(you-add) (ponteggio-worktree-test--git yours "add" "-A") known)
      ('(he-commits) (funcall now (cons 'his (review-test--commit his))))
      ('(you-commit) (funcall now (cons 'yours (review-test--commit yours))))
      ;; Who takes has committed first, as git wants; and then the two part from what was taken.
      ('(he-takes)
       (review-test--commit his)
       (let ((made (review-test--merge his (string-trim (ponteggio-worktree-test--git yours "rev-parse" "HEAD")))))
         (funcall now (cons 'his made) (cons 'parted (alist-get 'yours known)))))
      ('(you-take)
       (review-test--commit yours)
       (let ((made (review-test--merge yours (string-trim (ponteggio-worktree-test--git his "rev-parse" "HEAD")))))
         (funcall now (cons 'yours made) (cons 'parted (alist-get 'his known)))))
      ('(review) (ponteggio-worktree-changes yours his) known))))

(defun review-test--objects (top)
  "The names of all that git keeps for TOP: what it writes there has a new one."
  (let ((objects (expand-file-name "objects" (expand-file-name
                                              (string-trim (ponteggio-worktree-test--git
                                                            top "rev-parse" "--git-common-dir"))
                                              top))))
    (seq-map (lambda (file) (file-relative-name file objects)) (directory-files-recursively objects ""))))

(defun review-test--everything (top)
  "All that one can see in TOP: files, branch, index, commits, and what git keeps."
  (append (list (review-test--contents top) (review-test--objects top))
          (seq-map (lambda (arguments) (apply #'ponteggio-worktree-test--git top arguments))
                   '(("status" "--porcelain=v2" "--branch") ("ls-files" "-s") ("for-each-ref")
                     ("stash" "list")))))

(defun review-test--after (work)
  "All that the claims ask of WORK, the steps that lead to it: an alist."
  ;; The same steps give the same commits, whenever they are taken.
  (let ((process-environment (append '("GIT_AUTHOR_DATE=2026-01-01T00:00:00Z"
                                       "GIT_COMMITTER_DATE=2026-01-01T00:00:00Z")
                                     process-environment)))
    (ponteggio-worktree-test--in-a-repository nil (lambda (yours) (review-test--play yours work)))))

(defun review-test--play (yours work)
  "What `review-test--after' gives of WORK, whose steps are taken in YOURS, a repository."
  (review-test--put (expand-file-name "build/t" yours) '("one\n" nil))
  (ponteggio-worktree-test--git yours "add" "-f" "build/t")
  (let* ((first (review-test--commit yours))
         (his (cadr (ponteggio-worktree-make yours "pdf")))
         (known (seq-reduce (lambda (known step) (review-test--step yours his known step)) work
                            `((touched) (parted . ,first) (yours . ,first) (his . ,first))))
         (both (list (review-test--everything yours) (review-test--everything his))))
    `((yours-now . ,(review-test--contents yours)) (his-now . ,(review-test--contents his))
      (ignored . ,(split-string (ponteggio-worktree-test--git
                                 his "ls-files" "-z" "--others" "--ignored" "--exclude-standard")
                                "\0" t))
      (both . ,both)
      (commits . ,(ponteggio-worktree-test--git
                   his "rev-list" (concat (string-trim (ponteggio-worktree-test--git yours "rev-parse" "HEAD"))
                                          "..HEAD")))
      ,@(pcase-exhaustive (ponteggio-worktree-changes yours his)
          (`(ok ,patch) `((patch . ,patch) (reviewed . ,(review-test--names patch)))))
      . ,known)))

(defvar review-test--works (make-hash-table :test 'equal)
  "The works that were tried, each with what `review-test--after' gives of it.")

(defun review-test--of (work what)
  "WHAT of WORK, a key of `review-test--after'."
  (alist-get what (or (gethash work review-test--works)
                      (puthash work (review-test--after work) review-test--works))))

(defun review-test--in (work what file)
  "How FILE is in WHAT of WORK."
  (alist-get file (review-test--of work what) nil nil #'equal))

;;;; The words

(defun yard-yours (work file) (review-test--in work 'yours-now file))
(defun yard-his (work file) (review-test--in work 'his-now file))
(defun yard-parted (work file) (review-test--in work 'parted file))
(defun yard-committed (work file) (review-test--in work 'his file))
(defun yard-you-saved (work file) (review-test--in work 'yours file))
(defun yard-ignored-p (work file) (and (member file (review-test--of work 'ignored)) t))
(defun yard-touched-p (work file) (and (member file (review-test--of work 'touched)) t))
(defun yard-both (work) (review-test--of work 'both))
(defun yard-has-commits-p (work) (not (string-empty-p (review-test--of work 'commits))))

(defun yard-take-commits (work) (append work '((you-take))))
(defun yard-realign (work) (append work '((he-takes))))
(defun yard-review (work) (append work '((review))))
(defun yard-you-write (work file content) (append work (list (list 'you file content))))

(defun yard-reviewed-p (work file) (and (member file (review-test--of work 'reviewed)) t))

(defun yard-with-review (work file content)
  "CONTENT with what the review of WORK has of FILE, as git itself applies a patch."
  (review-test--with-patch
   (review-test--of work 'patch)
   (lambda (folder patch)
     (review-test--put (expand-file-name file folder) content)
     (condition-case failure
         (progn
           (ponteggio-worktree-test--git folder "apply" "--whitespace=nowarn" (concat "--include=" file) patch)
           (review-test--content (expand-file-name file folder)))
       (error (list 'failed failure))))))

;;;; The cases

(defun yard-gen-file () (sinopia-gen-element review-test--files))

(defun yard-gen-content ()
  "A generator of how a file is: not there, or of a few lines, of bytes, one that runs, a link."
  (sinopia-gen-element
   '(nil ("one\ntwo\nthree\n" nil) ("ONE\ntwo\nthree\n" nil) ("one\ntwo\nTHREE\n" nil)
         ("ONE\ntwo\nTHREE\n" nil) ("one\ntwo\nthree\n" t) ("one\ntwo" nil) ("" nil) ("caf\351\n" nil)
         ("a\0\377" nil) (link "a"))))

(defun review-test--gen-step ()
  "A generator of what happens to a work."
  (let ((writes (lambda (who)
                  (sinopia-gen-map (lambda (what) (cons who what))
                                   (sinopia-gen-tuple (list (yard-gen-file) (yard-gen-content)))))))
    (sinopia-gen-one-of
     (list (funcall writes 'he) (funcall writes 'he) (funcall writes 'you) (funcall writes 'both)
           (sinopia-gen-map (lambda (content) (list 'he "build/o" content)) (yard-gen-content))
           (sinopia-gen-map (lambda (name) (list 'he-turns name)) (yard-gen-file))
           (sinopia-gen-element '((he-commits) (he-commits) (you-commit) (you-commit)
                                  (he-takes) (you-take) (he-adds) (you-add)))))))

(defconst review-test--stories
  (let ((gen (sinopia-gen-list (review-test--gen-step))))
    (seq-map (lambda (seed) (sinopia-gen-run gen seed 12)) (number-sequence 1 150)))
  "The works the laws are tried on: the same for all, so that each is made once.")

(defun yard-gen-work () (sinopia-gen-element review-test--stories))

;;;; The commands

(defun review-test--with-garzone (channel worktree then)
  "Call THEN with the buffer of a garzone spoken to by CHANNEL, its folder, and yours.
With WORKTREE it is on one of its own, in a folder of a repository that is not
the top, and has changed files there."
  (ponteggio-worktree-test--in-a-repository
   nil
   (lambda (top)
     (let* ((yours (expand-file-name "sub/" top))
            (his (if worktree (cadr (ponteggio-worktree-make yours "pdf")) yours))
            (buffer (generate-new-buffer "pdf")))
       (unwind-protect
           (save-window-excursion
             (with-current-buffer buffer
               (setq-local default-directory his)
               (ponteggio-sessione-mode)
               (ponteggio-pontata-mark (ponteggio-garzone-new 'quiet yours channel (and worktree his))))
             (ponteggio-state-begin buffer)
             (funcall then buffer his top))
         (seq-do (lambda (name) (when (get-buffer name) (kill-buffer name))) '("*review: pdf*" "*Ponteggio*"))
         (kill-buffer buffer))))))

(ert-deftest ponteggio-review-goes-to-the-file-of-the-garzone ()
  "The key = shows its work from its buffer and from the list, and there RET is its file.
All of the repository is looked at, and not only the folder one works in."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer his top)
     (review-test--put (expand-file-name "b" his) '("one\ntwo\n" nil))
     (review-test--put (expand-file-name "../è nuovo" his) '("new\n" nil))
     (ponteggio-list)
     (with-current-buffer "*Ponteggio*"
       (goto-char (point-min))
       (search-forward "pdf")
       (call-interactively (keymap-lookup ponteggio-list-mode-map "=")))
     (with-current-buffer "*review: pdf*"
       (should (derived-mode-p 'diff-mode))
       (should buffer-read-only)
       (seq-do (pcase-lambda (`(,line ,file))
                 (goto-char (point-min))
                 (search-forward line)
                 (should (file-equal-p (diff-find-file-name nil t) (expand-file-name file his)))
                 (should-not (file-in-directory-p (diff-find-file-name nil t) top)))
               '(("+two" "b") ("+new" "../è nuovo"))))
     (kill-buffer "*review: pdf*")
     (with-current-buffer buffer (ponteggio-review))
     (should (get-buffer "*review: pdf*")))))

(ert-deftest ponteggio-review-says-why-there-is-nothing ()
  "Nothing changed, no worktree in a terminal, a worktree that is gone: each is said."
  (let ((why (lambda (buffer)
               (cadr (should-error (with-current-buffer buffer (ponteggio-review)) :type 'user-error)))))
    (review-test--with-garzone
     '(text nil) t
     (lambda (buffer his _top)
       (should (string-search "Nothing" (funcall why buffer)))
       (delete-directory (file-name-directory (directory-file-name his)) t)
       (should (string-search his (funcall why buffer)))))
    (review-test--with-garzone
     '(terminal) nil
     (lambda (buffer _his _top) (should (string-search "no worktree" (funcall why buffer)))))
    ;; In text what it tells is looked at, and it has told nothing.
    (review-test--with-garzone
     '(text nil) nil
     (lambda (buffer _his _top) (should (string-search "No change" (funcall why buffer)))))))

(ert-deftest ponteggio-review-sees-what-changes-as-git-looks ()
  "A file changed at once after git has looked, and as long as it was, is seen.
Git knows it by the time of its index, and here the index is a copy."
  (review-test--with-garzone
   '(terminal) t
   (lambda (_buffer his top)
     (let ((index (expand-file-name (string-trim (ponteggio-worktree-test--git
                                                  his "rev-parse" "--git-path" "index"))
                                    his))
           (file (expand-file-name "b" his)))
       ;; Of a file it looks at the length and the time only, and the time is of an hour ago:
       ;; so it is at every run, as it is by chance when a second ends between the two.
       (ponteggio-worktree-test--git his "config" "core.trustctime" "false")
       (ponteggio-worktree-test--git his "config" "core.checkStat" "minimal")
       (let ((time (time-subtract nil 3600)))
         ;; As it was when the two have parted: or the text would be right all the same, for
         ;; git takes it from the disk.
         (review-test--put file '("one\n" nil))
         (set-file-times file time)
         (ponteggio-worktree-test--git his "add" "b")
         ;; What is written after, and the index, at the same time.
         (review-test--put file '("six\n" nil))
         (set-file-times file time)
         (set-file-times index time))
       (pcase-let ((`(ok ,patch) (ponteggio-worktree-changes top his)))
         (should (equal (review-test--names patch) '("sub/b")))
         (should (string-search "+six" patch)))))))

(ert-deftest ponteggio-review-does-not-say-gone-what-is-ignored-now ()
  "A file that git had and is told to ignore now is there: it is not shown as deleted."
  (review-test--with-garzone
   '(terminal) t
   (lambda (_buffer his top)
     (review-test--put (expand-file-name ".gitignore" his) '("b\n" nil))
     (ponteggio-worktree-test--git his "rm" "-q" "--cached" "b")
     (review-test--put (expand-file-name "b" his) '("two\n" nil))
     (pcase-let ((`(ok ,patch) (ponteggio-worktree-changes top his)))
       (should (equal (review-test--names patch) '("sub/.gitignore")))))))

(ert-deftest ponteggio-review-leaves-out-a-name-and-not-a-pattern ()
  "A file you have already, whose name git could read as a pattern, takes no other with it."
  (review-test--with-garzone
   '(terminal) t
   (lambda (_buffer his top)
     (review-test--put (expand-file-name "sub/*" top) '("one\n" nil))
     (review-test--put (expand-file-name "*" his) '("one\n" nil))
     (review-test--put (expand-file-name "b" his) '("two\n" nil))
     (pcase-let ((`(ok ,patch) (ponteggio-worktree-changes top his)))
       (should (equal (review-test--names patch) '("sub/b")))))))

(ert-deftest ponteggio-review-of-a-repository-with-a-colon ()
  "Where the objects of git are is told to git in a list whose names a colon ends."
  (let ((yard (file-name-as-directory (make-temp-file "a:b\"c" t))))
    (unwind-protect
        (let ((top (expand-file-name "api/" yard)))
          (make-directory top)
          (ponteggio-worktree-test--git top "init" "-q" "-b" "main")
          (review-test--put (expand-file-name "a" top) '("one\n" nil))
          (review-test--commit top)
          (let ((his (cadr (ponteggio-worktree-make top "pdf"))))
            (review-test--put (expand-file-name "a" his) '("two\n" nil))
            (should (equal (review-test--names (cadr (ponteggio-worktree-changes top his))) '("a")))))
      (delete-directory yard t))))

(provide 'ponteggio-yard-review-test)
;;; ponteggio-yard-review-test.el ends here
