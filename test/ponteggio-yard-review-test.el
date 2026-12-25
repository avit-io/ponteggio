;;; ponteggio-yard-review-test.el --- What the words of a work on a worktree mean  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; The laws are claims of docs/design.org, under « Il worktree », and ponteggio-yard-test.el makes
;; tests of them.  Here is what the words of those that are of looking, bringing and cleaning mean, and
;; where the cases come from.
;;
;; A work is the steps that lead to it.  They are taken once, on a repository of git that is made
;; for them and thrown away, and all that the claims ask of it is kept, a value.  What the two had
;; when they parted is not asked of git: it is what was written down when it happened.

;;; Code:

(require 'cl-lib)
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
  ;; With the name of who does: two that make the same at one time would have one commit.
  (ponteggio-worktree-test--git top "commit" "-q" "--allow-empty" "-m"
                                (file-name-nondirectory (directory-file-name top)))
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

(defun review-test--takes-p (top commit)
  "Whether TOP has something to take from COMMIT: it has not got it yet."
  (condition-case nil
      (progn (ponteggio-worktree-test--git top "merge-base" "--is-ancestor" commit "HEAD") nil)
    (error t)))

(defun review-test--head (top) (string-trim (ponteggio-worktree-test--git top "rev-parse" "HEAD")))

(defun review-test--meet (known files)
  "KNOWN, when the two part again from FILES: what was brought before is of the past."
  (append `((base . ,files) (brought) (left)) known))

(defun review-test--parted (known now)
  "How the files were as the two parted, by what is KNOWN, when yours are NOW.
It is what was brought last; but a file put back as it was at one of the points
before is parted from there."
  (let ((at (lambda (files name) (alist-get name files nil nil #'equal)))
        (brought (alist-get 'brought known))
        (base (alist-get 'base known)))
    (seq-map (lambda (name)
               (let ((mine (funcall at now name))
                     (last (funcall at (or (car brought) base) name)))
                 (cons name
                       (if (and brought
                                (not (equal mine (funcall at (alist-get 'left known) name)))
                                (seq-some (lambda (files) (equal mine (funcall at files name)))
                                          (append (cdr brought) (list base))))
                           mine
                         last))))
             review-test--files)))

(defun review-test--end (content line)
  "CONTENT with LINE after it."
  (pcase content
    (`(,(and (pred stringp) text) ,runs)
     (list (concat text (if (or (equal text "") (string-suffix-p "\n" text)) "" "\n") line "\n") runs))
    (_ (list (concat line "\n") nil))))

(defun review-test--start (content line)
  "CONTENT with LINE before it."
  (pcase content
    (`(,(and (pred stringp) text) ,runs) (list (concat line "\n" text) runs))
    (_ (list (concat line "\n") nil))))

(defun review-test--buffer (yours name)
  "The buffer you have opened the file NAME of YOURS in, or nil."
  (get-file-buffer (expand-file-name name yours)))

(defun review-test--open (yours name)
  "Open the file NAME of YOURS in Emacs, as it is now; give its buffer, or nil if it is no file."
  (let ((file (expand-file-name name yours))
        (here (review-test--buffer yours name)))
    (cond ((and here (or (buffer-modified-p here) (not (file-regular-p file)))) here)
          (here (with-current-buffer here (revert-buffer t t t)) here)
          ((and (file-regular-p file) (not (file-symlink-p file)))
           ;; It asks nobody, whatever is of the file.
           (let ((vc-handled-backends nil) (enable-local-variables nil))
             (find-file-noselect file t))))))

(defun review-test--step (yours his known step)
  "Make STEP happen to YOURS and HIS, two folders, and give what is KNOWN then.
KNOWN is an alist: how the files were as the two parted, and at each time you
brought them since, the last first; how yours were left then; how they were in
your last commit and in his; and the names he has touched."
  (let ((now (lambda (&rest more) (append more known)))
        (steps (lambda (known steps)
                 (seq-reduce (lambda (known step) (review-test--step yours his known step)) steps known))))
    (pcase-exhaustive step
      (`(he ,name ,content)
       (review-test--put (expand-file-name name his) content)
       (funcall now (cons 'touched (cons name (alist-get 'touched known)))))
      ;; The text is as it was, and only whether it runs is not.
      (`(he-turns ,name)
       (pcase (review-test--content (expand-file-name name his))
         (`(,(and (pred stringp) text) ,runs) (funcall steps known `((he ,name (,text ,(not runs))))))
         (_ known)))
      (`(you ,name ,content) (review-test--put (expand-file-name name yours) content) known)
      (`(both ,name ,content) (funcall steps known `((he ,name ,content) (you ,name ,content))))
      ;; From how it was as the two parted: far lines, that are the same or not, the same place,
      ;; one alone, or what one has written the other has too.  Of what is no text no line is far.
      ;; Alone he can also take a file away: it is d.
      (`(,(and how (or 'far 'over 'near 'alone 'same)) ,name)
       (let* ((parted (alist-get name (review-test--parted known (review-test--contents yours))
                                 nil nil #'equal))
              (how (if (and (memq how '(far over)) (not (yard-has-line-p parted "one"))) 'alone how)))
         (funcall steps known
                  `((you ,name ,(pcase how
                                  ((or 'far 'over) (review-test--start parted "mine"))
                                  ('near (review-test--end parted "one"))
                                  ('same (review-test--end parted "mine"))
                                  (_ parted)))
                    (he ,name ,(unless (and (eq how 'alone) (equal name "d"))
                                 (review-test--end parted (if (eq how 'over) "one" "mine"))))))))
      (`(open ,name) (review-test--open yours name) known)
      (`(type ,name)
       (when-let* ((buffer (review-test--open yours name)))
         (with-current-buffer buffer
           (let ((create-lockfiles nil))
             ;; What is on the disk may be of after: Emacs would ask.
             (set-visited-file-modtime)
             (goto-char (point-max))
             (insert "typed\n"))))
       known)
      ('(he-adds) (ponteggio-worktree-test--git his "add" "-A") known)
      ('(you-add) (ponteggio-worktree-test--git yours "add" "-A") known)
      ('(he-commits) (funcall now (cons 'his (review-test--commit his))))
      ('(you-commit) (funcall now (cons 'yours (review-test--commit yours))))
      ;; Who takes has committed first, as git wants; and then the two part from what was taken.
      ('(he-takes)
       (let ((known (funcall steps known '((he-commits))))
             (commit (review-test--head yours)))
         (if (review-test--takes-p his commit)
             (cons (cons 'his (review-test--merge his commit))
                   (review-test--meet known (alist-get 'yours known)))
           known)))
      ;; He ends what he was at, first: or you would take a commit of before.
      ('(you-take)
       (let* ((merging (ignore-errors (ponteggio-worktree-test--git his "rev-parse" "-q" "--verify" "MERGE_HEAD")))
              (known (funcall steps known (append (and merging '((he-commits))) '((you-commit)))))
              (commit (review-test--head his)))
         (if (review-test--takes-p yours commit)
             (cons (cons 'yours (review-test--merge yours commit))
                   (review-test--meet known (alist-get 'his known)))
           known)))
      ;; The same, but where the two clash it is left at the half, with the marks of git.
      ('(he-stops)
       (let ((known (funcall steps known '((he-commits))))
             (commit (review-test--head yours)))
         (if (review-test--takes-p his commit)
             (let ((whole (ignore-errors (ponteggio-worktree-test--git his "merge" "-q" "--no-edit" commit))))
               (append (and whole `((his . ,(review-test--commit his))))
                       (review-test--meet known (alist-get 'yours known))))
           known)))
      ('(you-stop)
       (let ((known (funcall steps known '((you-commit))))
             (commit (review-test--head his)))
         (if (review-test--takes-p yours commit)
             (let ((whole (ignore-errors (ponteggio-worktree-test--git yours "merge" "-q" "--no-edit" commit))))
               (append (and whole `((yours . ,(review-test--commit yours))))
                       (review-test--meet known (alist-get 'his known))))
           known)))
      ('(review) (ponteggio-worktree-changes yours his) known)
      ;; It is on a branch of its own making, or on none; what it has done is sent elsewhere.
      ('(he-branches) (ponteggio-worktree-test--git his "checkout" "-q" "-b" "fix") known)
      ('(he-is-on-none) (ponteggio-worktree-test--git his "checkout" "-q" "--detach") known)
      ('(he-sends) (ponteggio-worktree-test--git his "update-ref" "refs/remotes/origin/pdf" "HEAD") known)
      (`(type-his ,name) (review-test--step his his known `(type ,name)))
      ('(clean)
       (pcase (ponteggio-worktree-only-there yours his)
         (`(ok ,only) (should (equal (ponteggio-worktree-clean yours his only) '(ok nil)))))
       known)
      ('(bring)
       (pcase (ponteggio-worktree-bring yours his)
         (`(ok ,(pred consp))
          ;; What git ignores is not of the work.
          (let ((names (split-string (ponteggio-worktree-test--git
                                      his "ls-files" "-z" "--cached" "--others" "--exclude-standard")
                                     "\0" t)))
            (funcall now
                     (cons 'brought (cons (review-test--contents his (seq-intersection review-test--files names))
                                          (alist-get 'brought known)))
                     (cons 'left (review-test--contents yours)))))
         (_ known))))))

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

(defun review-test--history (top)
  "The commits, the branches and what is staged in TOP."
  (seq-map (lambda (arguments) (apply #'ponteggio-worktree-test--git top arguments))
           '(("ls-files" "-s") ("rev-parse" "HEAD" "--symbolic-full-name" "HEAD") ("for-each-ref")
             ("log" "--all" "--format=%H") ("stash" "list"))))

(defun review-test--in-emacs (yours)
  "The files of YOURS that are open in Emacs: each (NAME CONTENT UNSAVED)."
  (seq-keep (lambda (name)
              (when-let* ((buffer (review-test--buffer yours name)))
                (with-current-buffer buffer
                  (list name
                        (list (encode-coding-string (buffer-substring-no-properties (point-min) (point-max))
                                                    buffer-file-coding-system)
                              (file-executable-p buffer-file-name))
                        (buffer-modified-p)))))
            review-test--files))

(defun review-test--after (work)
  "All that the claims ask of WORK, the steps that lead to it: an alist."
  ;; The same steps give the same commits, whenever they are taken.
  (let ((process-environment (append '("GIT_AUTHOR_DATE=2026-01-01T00:00:00Z"
                                       "GIT_COMMITTER_DATE=2026-01-01T00:00:00Z")
                                     process-environment)))
    (ponteggio-worktree-test--in-a-repository
     nil
     (lambda (yours)
       (unwind-protect (review-test--play yours work)
         (seq-do (lambda (buffer)
                   (when (string-prefix-p (directory-file-name (expand-file-name yours))
                                          (or (buffer-file-name buffer) ""))
                     (with-current-buffer buffer (set-buffer-modified-p nil))
                     (kill-buffer buffer)))
                 (buffer-list)))))))

(defvar review-test--blobs (make-hash-table :test 'equal)
  "What the objects of git have, by their names: the same name is the same everywhere.")

(defun review-test--committed (top commit)
  "How the files are in COMMIT of the repository TOP: each (NAME . CONTENT)."
  (seq-map
   (lambda (line)
     (pcase-let* ((`(,how ,name) (split-string line "\t"))
                  (`(,mode ,_ ,object) (split-string how))
                  (text (or (gethash object review-test--blobs)
                            (puthash object
                                     (with-temp-buffer
                                       (set-buffer-multibyte nil)
                                       (let ((default-directory top) (coding-system-for-read 'no-conversion))
                                         (call-process "git" nil t nil "cat-file" "blob" object))
                                       (buffer-string))
                                     review-test--blobs))))
       (cons name (if (equal mode "120000") (list 'link text) (list text (equal mode "100755"))))))
   (split-string (ponteggio-worktree-test--git top "ls-tree" "-r" "-z" commit) "\0" t)))

(defun review-test--all-commits (yours his)
  "All the commits of YOURS and HIS that are somewhere: in a branch, or where one is at work."
  (split-string (apply #'ponteggio-worktree-test--git yours "rev-list" "--all" "HEAD"
                       (and (file-directory-p his) (list (review-test--head his))))
                "\n" t))

(defun review-test--your-history (yours)
  "Where YOURS is, what is staged there, and the branches, but for those of his that go."
  (list (ponteggio-worktree-test--git yours "ls-files" "-s")
        (ponteggio-worktree-test--git yours "rev-parse" "HEAD" "--symbolic-full-name" "HEAD")
        (seq-remove (lambda (line) (string-match-p "refs/heads/\\(pdf\\|fix\\)\\'" line))
                    (split-string (ponteggio-worktree-test--git yours "for-each-ref") "\n"))
        (ponteggio-worktree-test--git yours "stash" "list")))

(defun review-test--play (yours work)
  "What `review-test--after' gives of WORK, whose steps are taken in YOURS, a repository."
  (review-test--put (expand-file-name "build/t" yours) '("one\n" nil))
  (ponteggio-worktree-test--git yours "add" "-f" "build/t")
  (let* ((first (review-test--commit yours))
         (his (cadr (ponteggio-worktree-make yours "pdf")))
         (known (seq-reduce (lambda (known step) (review-test--step yours his known step)) work
                            `((touched) (base . ,first) (brought) (left) (yours . ,first) (his . ,first))))
         (gone (not (file-directory-p his)))
         (both (list (review-test--everything yours) (unless gone (review-test--everything his))))
         (now (review-test--contents yours))
         (commits (review-test--all-commits yours his)))
    `((yours-now . ,now) (his-now . ,(review-test--contents his))
      (all-commits . ,commits)
      (your-history . ,(review-test--your-history yours))
      (still-there . ,(or (not gone)
                          (not (string-empty-p (ponteggio-worktree-test--git
                                                yours "for-each-ref" "refs/heads/pdf" "refs/heads/fix")))))
      (both . ,both)
      ;; Only who asks for it needs it: of what is after one has cleaned.
      ,@(when (member '(clean) work)
          `((kept . ,(cons now (seq-map (lambda (commit) (review-test--committed yours commit)) commits)))))
      ,@(unless gone (review-test--while-there yours his known))
      ,@(when (member work review-test--stories) (review-test--before-one-acts yours his))
      . ,known)))

(defun review-test--while-there (yours his known)
  "What `review-test--play' gives of YOURS and HIS, with what is KNOWN, if HIS is there."
  `((parted . ,(review-test--parted known (review-test--contents yours)))
    (in-emacs . ,(review-test--in-emacs yours))
    (his-in-emacs . ,(review-test--in-emacs his))
    (half . ,(seq-mapcat (lambda (top)
                           (split-string (ponteggio-worktree-test--git top "diff" "--name-only" "-z"
                                                                       "--diff-filter=U")
                                         "\0" t))
                         (list yours his)))
    (history . ,(list (review-test--history yours) (review-test--history his)))
    ,@(pcase-exhaustive (ponteggio-worktree-changes yours his)
        (`(ok ,patch) `((patch . ,patch) (reviewed . ,(review-test--names patch)))))))

(defun review-test--before-one-acts (yours his)
  "What the claims ask of YOURS and HIS only as the story leaves them, and not of what is after."
  `((his-head . ,(review-test--head his))
    (to-bring . ,(ponteggio-worktree-to-bring yours his))
    (only-there . ,(ponteggio-worktree-only-there yours his))
    (ignored . ,(split-string (ponteggio-worktree-test--git
                               his "ls-files" "-z" "--others" "--ignored" "--exclude-standard")
                              "\0" t))
    (commits . ,(ponteggio-worktree-test--git
                 his "rev-list" (concat (review-test--head yours) "..HEAD")))))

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

(defun yard-bring (work) (append work '((bring))))
(defun yard-you-commit (work) (append work '((you-commit))))

(defun yard-brings-p (work)
  (pcase-exhaustive (review-test--of work 'to-bring) (`(ok ,names) (and names t)) (`(stopped ,_) nil)))

(defun yard-blocks-p (work file)
  (pcase-exhaustive (review-test--of work 'to-bring)
    (`(ok ,_) nil)
    (`(stopped ,files) (and (assoc file files) t))))

(defun yard-which-and-it-says-which (work _file)
  (seq-find (lambda (file) (yard-blocks-p work file)) review-test--files))

(defun yard-has-line-p (content line)
  (pcase content
    ;; What git takes for text, and a line is one that has an end.
    (`(,(and (pred stringp) text (guard (not (string-search "\0" text)))) ,_)
     (and (member line (butlast (split-string text "\n"))) t))))
(defun yard-above (content line) (review-test--start content line))
(defun yard-below (content line) (review-test--end content line))

(defun yard-half-merged-p (work file) (and (member file (review-test--of work 'half)) t))
(defun yard-opened-p (work file) (and (assoc file (review-test--of work 'in-emacs)) t))
(defun yard-in-emacs (work file) (nth 1 (assoc file (review-test--of work 'in-emacs))))
(defun yard-unsaved-p (work file) (nth 2 (assoc file (review-test--of work 'in-emacs))))
(defun yard-history (work) (review-test--of work 'history))

(defun yard-clean (work) (append work '((clean))))
(defun yard-cleans-p (work) (eq (car (review-test--of work 'only-there)) 'ok))

(defun yard-listed-p (work file)
  "Whether FILE is said, by its name or by that of a folder it is in."
  (pcase-exhaustive (review-test--of work 'only-there)
    (`(stopped ,_) nil)
    (`(ok ,only)
     (let-alist only
       (seq-some (lambda (name) (or (equal name file)
                                    (and (string-suffix-p "/" name) (string-prefix-p name file))))
                 (append .files .ignored))))))

(defun review-test--commit-of (work commit)
  "The name git has for COMMIT, a number: one of those there are before WORK cleans."
  (if (stringp commit)
      commit
    (let ((commits (review-test--of (seq-remove (lambda (step) (equal step '(clean))) work) 'all-commits)))
      (seq-elt commits (% commit (length commits))))))

(defun yard-has-p (work commit)
  (and (member (review-test--commit-of work commit) (review-test--of work 'all-commits)) t))
(defun yard-counted-p (work commit)
  (pcase-exhaustive (review-test--of work 'only-there)
    (`(stopped ,_) nil)
    (`(ok ,only) (and (member (review-test--commit-of work commit) (alist-get 'commits only)) t))))
(defun yard-last-commit (work) (review-test--of work 'his-head))

(defun yard-kept-so-p (work file content)
  (seq-some (lambda (files) (equal (alist-get file files nil nil #'equal) content)) (review-test--of work 'kept)))
(defun yard-still-there-p (work) (review-test--of work 'still-there))
(defun yard-your-history (work) (review-test--of work 'your-history))
(defun yard-being-written-p (work file) (nth 2 (assoc file (review-test--of work 'his-in-emacs))))
(defun yard-which-nothing-else-does (work)
  (seq-find (lambda (file) (yard-being-written-p work file)) review-test--files))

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

(defun yard-gen-file ()
  "A generator of files: more of those that are there from the beginning."
  (sinopia-gen-element (append '("a" "d" "sub/b" "build/t") review-test--files)))

(defun yard-gen-content ()
  "A generator of how a file is: not there, or of a few lines, of bytes, one that runs, a link."
  (sinopia-gen-element
   '(nil ("one\ntwo\nthree\n" nil) ("ONE\ntwo\nthree\n" nil) ("one\ntwo\nTHREE\n" nil)
         ("ONE\ntwo\nTHREE\n" nil) ("one\ntwo\nthree\n" t) ("one\ntwo" nil) ("" nil) ("caf\351\n" nil)
         ("a\0\377" nil) (link "a"))))

(defun yard-gen-line ()
  "A generator of lines: one that some files have, and one that who writes adds."
  (sinopia-gen-element '("mine" "mine" "mine" "one" "one")))

(defun yard-gen-commit ()
  "A generator of commits: each is a number, for they have a name only when they are made."
  (sinopia-gen-element (number-sequence 0 11)))

(defun review-test--gen-step ()
  "A generator of what happens to a work."
  (let ((writes (lambda (who)
                  (sinopia-gen-map (lambda (what) (cons who what))
                                   (sinopia-gen-tuple (list (yard-gen-file) (yard-gen-content))))))
        (with (lambda (who) (sinopia-gen-map (lambda (name) (list who name)) (yard-gen-file)))))
    (sinopia-gen-one-of
     (list (funcall writes 'he) (funcall writes 'he) (funcall writes 'you) (funcall writes 'both)
           (sinopia-gen-map (lambda (content) (list 'he "build/o" content)) (yard-gen-content))
           (funcall with 'he-turns) (funcall with 'open)
           (sinopia-gen-element '((he-commits) (he-commits) (you-commit) (you-commit)
                                  (he-takes) (you-take) (he-adds) (you-add)))
           (sinopia-gen-element '((bring)))))))

(defun review-test--gen-scene ()
  "A generator of how all the files end: a list of steps, some for each file.
What the claims speak of is rare if it is left to chance: two that write in the
same place, or far from each other, one that writes alone.  Either nothing is
to stop who brings, or something is."
  (let ((each (lambda (ways)
                (sinopia-gen-tuple
                 (seq-map (lambda (name)
                            (sinopia-gen-map (lambda (way) (if way (list way name) '(review)))
                                             (sinopia-gen-element ways)))
                          review-test--files))))
        (joined (lambda (gens) (sinopia-gen-map (lambda (parts) (apply #'append parts)) (sinopia-gen-tuple gens))))
        (opened (sinopia-gen-element (seq-map (lambda (name) (list (list 'open name))) review-test--files)))
        (typed (sinopia-gen-element (seq-map (lambda (name) (list (list 'type name))) review-test--files))))
    (let ((free (funcall joined (list opened opened opened (funcall each '(far far far far over over over alone same nil))
                                      (sinopia-gen-element '(((he-commits)) nil)))))
          (stopped (funcall joined (list (funcall each '(near near near near far nil)) typed typed)))
          (half (funcall joined (list (funcall each '(near near far))
                                      (sinopia-gen-one-of
                                       ;; When it is you that are at the half, he goes on.
                                       (list (sinopia-gen-element '(((you-commit) (he-stops))))
                                             (funcall joined (list (sinopia-gen-element '(((he-commits) (you-stop))))
                                                                   (funcall each '(alone alone nil))))))
                                      typed))))
      (sinopia-gen-one-of (list free free free free free free stopped stopped stopped stopped half half
                                (sinopia-gen-element '(nil)))))))

(defconst review-test--stories
  (let ((gen (sinopia-gen-map (lambda (parts) (apply #'append parts))
                              (sinopia-gen-tuple (list (sinopia-gen-list (review-test--gen-step))
                                                       (review-test--gen-scene))))))
    (seq-map-indexed
     (lambda (seed n)
       ;; Where its commits are, and what you write there, is nothing to who looks or brings.
       `(,@(pcase (% n 4) (1 '((he-branches))) (3 '((he-is-on-none))))
         ,@(sinopia-gen-run gen seed 8)
         ,@(when (eql 0 (% n 3)) '((he-sends)))
         ,@(when (eql 5 (% n 7)) (seq-map (lambda (name) (list 'type-his name)) review-test--files))))
     (number-sequence 1131001 1131150)))
  "The works the laws are tried on: the same for all, so that each is made once.
Where the numbers start is one of the places where no law speaks of too few: some
speak of a file, and of three lines, that have to be those of the work.")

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

;;;; Bringing, where no law says it

(defun review-test--press (key buffer answer)
  "Press KEY in BUFFER, and answer what ANSWER, a function, gives when it is asked.
It gives (ASKED SAID WHOLE): what it asks, what one reads then, and whether it
wants the whole word."
  (let* ((asked (make-hash-table))
         (asks (lambda (whole)
                 (lambda (question)
                   (puthash 'question question asked)
                   (puthash 'whole whole asked)
                   (funcall answer))))
         (said (cl-letf (((symbol-function 'y-or-n-p) (funcall asks nil))
                         ((symbol-function 'yes-or-no-p) (funcall asks t)))
                 (with-current-buffer buffer
                   (condition-case failure
                       (call-interactively (keymap-lookup (current-local-map) key))
                     (user-error (cadr failure)))))))
    (list (gethash 'question asked) said (gethash 'whole asked))))

(defun review-test--press-a (buffer yes)
  "Press a in BUFFER, and answer YES or not: (ASKED SAID), as `review-test--press'."
  (seq-take (review-test--press "a" buffer (lambda () yes)) 2))

(ert-deftest ponteggio-bring-asks-and-does-what-one-says ()
  "The key a, from the list and from its buffer, says how many files; with no nothing changes."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer his top)
     (review-test--put (expand-file-name "b" his) '("one\ntwo\n" nil))
     (review-test--put (expand-file-name "../è nuovo" his) '("new\n" nil))
     (let ((was (review-test--everything top)))
       (ponteggio-list)
       (with-current-buffer "*Ponteggio*" (goto-char (point-min)) (search-forward "pdf"))
       (should (equal (review-test--press-a "*Ponteggio*" nil)
                      '("pdf: bring 2 files to your folder? " nil)))
       (should (equal (review-test--everything top) was)))
     (review-test--put (expand-file-name "../a" his) '("more\n" nil))
     (with-current-buffer buffer (setq-local ponteggio-buffer-state '(working)))
     (pcase-let ((`(,asked ,said) (review-test--press-a "*Ponteggio*" t)))
       (should (equal asked "pdf is still working: bring 3 files to your folder? "))
       (should (string-search "3 files" said)))
     (should (equal (review-test--content (expand-file-name "sub/b" top)) '("one\ntwo\n" nil)))
     (should (equal (review-test--content (expand-file-name "è nuovo" top)) '("new\n" nil)))
     ;; There is no more, and it is said.
     (pcase-let ((`(,asked ,said) (review-test--press-a buffer t)))
       (should-not asked)
       (should (string-search "Nothing is there" said))))))

(ert-deftest ponteggio-bring-says-what-stops-it ()
  "Each file that stops it is named, with why; and who has no worktree has nothing to bring."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer his top)
     (seq-do (pcase-lambda (`(,top ,name ,text)) (review-test--put (expand-file-name name top) (list text nil)))
             `((,his "../a" "his\n") (,top "a" "yours\n") (,his "../d" "his\n") (,top "d" "yours\n")
               (,his "b" "his\n")))
     (review-test--step top his nil '(type "sub/b"))
     (unwind-protect
         (pcase-let ((`(,asked ,said) (review-test--press-a buffer t)))
           (should-not asked)
           (should (string-search "Nothing is brought" said))
           (should (string-search "a, d: you have both" said))
           (should (string-search "sub/b: not saved" said)))
       (with-current-buffer (review-test--buffer top "sub/b") (set-buffer-modified-p nil) (kill-buffer)))))
  (review-test--with-garzone
   '(terminal) nil
   (lambda (buffer _his _top)
     (should (string-search "no worktree" (cadr (review-test--press-a buffer t)))))))

(ert-deftest ponteggio-bring-that-fails-leaves-nothing ()
  "If a file cannot be written, or git cannot remember, those before it are as they were."
  (review-test--with-garzone
   '(terminal) t
   (lambda (_buffer his top)
     (review-test--put (expand-file-name "../a" his) '("his\n" nil))
     (review-test--put (expand-file-name "../d" his) nil)
     (review-test--put (expand-file-name "../new" his) '("his\n" t))
     (let ((was (review-test--everything top))
           (put (symbol-function 'ponteggio-worktree--put)))
       (cl-letf (((symbol-function 'ponteggio-worktree--put)
                  (lambda (file new)
                    (when (string-suffix-p "/new" file) (error "The disk is full"))
                    (funcall put file new))))
         (should (equal (ponteggio-worktree-bring top his) '(err "The disk is full"))))
       (should (equal (seq-elt (review-test--everything top) 0) (seq-elt was 0)))
       (cl-letf (((symbol-function 'ponteggio-worktree--remember) (lambda (_work) (error "No"))))
         (should (equal (ponteggio-worktree-bring top his) '(err "No"))))
       (should (equal (seq-elt (review-test--everything top) 0) (seq-elt was 0))))
     ;; And it can be done again.
     (should (equal (length (cadr (ponteggio-worktree-bring top his))) 3)))))

(ert-deftest ponteggio-bring-leaves-who-can-read-a-file ()
  "A file only you can read is so after, and one that is to run is run by who can read it."
  (review-test--with-garzone
   '(terminal) t
   (lambda (_buffer his top)
     (set-file-modes (expand-file-name "a" top) #o600)
     (review-test--put (expand-file-name "../a" his) '("his\n" nil))
     (should (equal (car (ponteggio-worktree-bring top his)) 'ok))
     (should (equal (file-modes (expand-file-name "a" top)) #o600))
     (review-test--put (expand-file-name "../a" his) '("his\n" t))
     (should (equal (car (ponteggio-worktree-bring top his)) 'ok))
     (should (equal (file-modes (expand-file-name "a" top)) #o700)))))

(ert-deftest ponteggio-bring-joins-the-text-and-whether-it-runs ()
  "One has changed the text and the other whether it runs: it has both, whoever did which."
  (seq-do
   (lambda (who)
     (review-test--with-garzone
      '(terminal) t
      (lambda (_buffer his top)
        (pcase-let ((`(,writes ,turns) (if (eq who 'he) (list (expand-file-name "../a" his) (expand-file-name "a" top))
                                         (list (expand-file-name "a" top) (expand-file-name "../a" his)))))
          (review-test--put writes '("two\n" nil))
          (review-test--put turns '("one\n" t))
          (should (equal (car (ponteggio-worktree-bring top his)) 'ok))
          (should (equal (review-test--content (expand-file-name "a" top)) '("two\n" t)))))))
   '(he you)))

(ert-deftest ponteggio-bring-of-a-link-is-not-of-the-file-it-leads-to ()
  "What a link becomes is written in its place, and the file is as it was: also what you write in it."
  (review-test--with-garzone
   '(terminal) t
   (lambda (_buffer his top)
     (seq-do (lambda (file) (review-test--put file '(link "a")))
             (list (expand-file-name "d" top) (expand-file-name "../d" his)))
     (review-test--commit top)
     (review-test--commit his)
     (ponteggio-worktree-test--git his "merge" "-q" "--no-edit" (review-test--head top))
     (review-test--put (expand-file-name "../d" his) '("his\n" nil))
     (review-test--step top his nil '(type "a"))
     (let ((buffer (review-test--buffer top "a")))
       (unwind-protect
           (progn
             (should (equal (car (ponteggio-worktree-bring top his)) 'ok))
             (should (equal (review-test--content (expand-file-name "d" top)) '("his\n" nil)))
             (should (equal (review-test--content (expand-file-name "a" top)) '("one\n" nil)))
             ;; And it can become a link to what you are writing in.
             (review-test--put (expand-file-name "../d" his) '(link "a"))
             (should (equal (car (ponteggio-worktree-bring top his)) 'ok))
             (should (equal (review-test--content (expand-file-name "d" top)) '(link "a")))
             (should (buffer-modified-p buffer))
             (should (string-search "typed" (with-current-buffer buffer (buffer-string)))))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))))))

(ert-deftest ponteggio-bring-does-not-write-where-no-file-can-be ()
  "Where he has a file and you a folder, or a folder and you a file or a link, it stops."
  (review-test--with-garzone
   '(terminal) t
   (lambda (_buffer his top)
     (review-test--put (expand-file-name "../x" his) '("his\n" nil))
     (review-test--put (expand-file-name "x/mine" top) '("mine\n" nil))
     (review-test--put (expand-file-name "../y/z" his) '("his\n" nil))
     (review-test--put (expand-file-name "y" top) '("mine\n" nil))
     (review-test--put (expand-file-name "../l/z" his) '("his\n" nil))
     (review-test--put (expand-file-name "l" top) '(link "sub"))
     (review-test--put (expand-file-name "../w/y/z" his) '("his\n" nil))
     (review-test--put (expand-file-name "w/y" top) '("mine\n" nil))
     (should (equal (ponteggio-worktree-bring top his)
                    '(stopped (("l/z" . clash) ("w/y/z" . clash) ("x" . clash) ("y/z" . clash)))))
     (should-not (file-exists-p (expand-file-name "sub/z" top))))))

(ert-deftest ponteggio-bring-remembers-when-git-cleans ()
  "Git throws away what is in no history: also a commit of his that he has made again.
What was brought is remembered all the same, and no command of git shows it."
  (review-test--with-garzone
   '(terminal) t
   (lambda (_buffer his top)
     (review-test--put (expand-file-name "../a" his) '("his\n" nil))
     (ponteggio-worktree-test--git his "commit" "-qam" "his")
     (review-test--put (expand-file-name "../d" his) '("his\n" nil))
     (ponteggio-worktree-bring top his)
     (review-test--put (expand-file-name "a" top) '("his\nand yours\n" nil))
     (review-test--put (expand-file-name "../a" his) '("his\n\n\n\nagain\n" nil))
     (ponteggio-worktree-test--git his "commit" "-qa" "--amend" "-m" "again")
     (ponteggio-worktree-test--git his "reflog" "expire" "--expire=now" "--all")
     (seq-do (lambda (folder)
               (ponteggio-worktree-test--git folder "gc" "-q" "--prune=now")
               (ponteggio-worktree-test--git folder "fsck"))
             (list top his))
     (pcase-let ((`(ok ,patch) (ponteggio-worktree-changes top his)))
       (should (equal (review-test--names patch) '("a")))
       (should (string-search "\n his\n" patch))
       (should-not (string-search "ponteggio" (ponteggio-worktree-test--git his "for-each-ref")))))))

(ert-deftest ponteggio-bring-counts-again-if-he-undoes-a-merge ()
  "He begins to take your commits and leaves it: what you had brought is brought still."
  (review-test--with-garzone
   '(terminal) t
   (lambda (_buffer his top)
     (let ((names (lambda () (review-test--names (cadr (ponteggio-worktree-changes top his))))))
       (review-test--put (expand-file-name "../a" his) '("his\n" nil))
       (review-test--put (expand-file-name "../d" his) '("his\n" nil))
       (review-test--commit his)
       (ponteggio-worktree-bring top his)
       (review-test--put (expand-file-name "a" top) '("his\nand yours\n" nil))
       (review-test--put (expand-file-name "d" top) '("yours\n" nil))
       (review-test--commit top)
       (review-test--put (expand-file-name "b" his) '("his\n" nil))
       (should (equal (funcall names) '("sub/b")))
       (should-error (ponteggio-worktree-test--git his "merge" "-q" (review-test--head top)))
       ;; It is the marks that he has now, and they are not to be brought.
       (should (equal (ponteggio-worktree-to-bring top his) '(stopped (("a" . half) ("d" . half)))))
       (ponteggio-worktree-test--git his "merge" "--abort")
       (should (equal (funcall names) '("sub/b")))))))

(ert-deftest ponteggio-bring-joins-to-what-was-before ()
  "Joined, a file can be as it was at the beginning: it is brought all the same."
  (review-test--with-garzone
   '(terminal) t
   (lambda (_buffer his top)
     (let ((lines (lambda (first last) (list (concat first "\n2\n3\n4\n5\n" last "\n") nil)))
           (yours (expand-file-name "a" top))
           (his-own (expand-file-name "../a" his)))
       (seq-do (lambda (file) (review-test--put file (funcall lines "one" "six"))) (list yours his-own))
       (review-test--commit top)
       (ponteggio-worktree-test--git his "merge" "-q" "--autostash" (review-test--head top))
       (review-test--put his-own (funcall lines "ONE" "SIX"))
       (ponteggio-worktree-bring top his)
       ;; You do not want one, and he takes away the other.
       (review-test--put yours (funcall lines "ONE" "six"))
       (review-test--put his-own (funcall lines "one" "SIX"))
       (should (equal (car (ponteggio-worktree-bring top his)) 'ok))
       (should (equal (review-test--content yours) (funcall lines "one" "six")))
       (should (equal (ponteggio-worktree-changes top his) '(ok "")))))))

;;;; Cleaning, where no law says it

(defun review-test--press-d (buffer answer)
  "Press D in BUFFER, and answer with ANSWER: (ASKED SAID WHOLE), as `review-test--press'."
  (review-test--press "D" buffer answer))

(ert-deftest ponteggio-clean-asks-as-much-as-is-lost ()
  "With nothing to lose, or commits you have the files of, y is enough; if not, the whole word."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer his top)
     (let ((asks (lambda () (review-test--press-d buffer #'ignore)))
           (was (review-test--everything top)))
       (should (equal (funcall asks) '("pdf: nothing is only there.  Take it away? " nil nil)))
       (review-test--put (expand-file-name "../a" his) '("his\n" nil))
       (should (equal (funcall asks)
                      '("pdf: 1 file is only there, and is lost (a).  Take it away? " nil t)))
       (ponteggio-worktree-test--git his "commit" "-qam" "his")
       (should (equal (funcall asks)
                      '("pdf: 1 commit and 1 file are only there, and are lost (a).  Take it away? " nil t)))
       ;; With no, nothing has changed.
       (should (equal (seq-elt (review-test--everything top) 0) (seq-elt was 0)))
       (should (buffer-live-p buffer))
       (ponteggio-worktree-bring top his)
       (should (equal (funcall asks)
                      '("pdf: 1 commit is only there, but you have the files.  Take it away? " nil nil)))
       ;; You have changed it since: it is not there as he had it.
       (review-test--put (expand-file-name "a" top) '("his\nand yours\n" nil))
       (should (nth 2 (funcall asks)))))))

(ert-deftest ponteggio-clean-takes-it-all-away ()
  "From the list, with yes, there is no buffer, no folder and no branch; what is beside stays."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer _his top)
     (ponteggio-list)
     (with-current-buffer "*Ponteggio*" (goto-char (point-min)) (search-forward "pdf"))
     (should (string-search "not there any more" (nth 1 (review-test--press-d "*Ponteggio*" #'always))))
     (should-not (buffer-live-p buffer))
     (should (equal (directory-files (ponteggio-worktree--beside top) nil directory-files-no-dot-files-regexp)
                    '("there")))
     (should (string-empty-p (ponteggio-worktree-test--git top "for-each-ref" "refs/heads/pdf")))
     (should (equal (length (split-string (ponteggio-worktree-test--git top "worktree" "list") "\n" t)) 1)))))

(ert-deftest ponteggio-clean-says-the-branches ()
  "It names the branches that go, if it is not that of its name alone: one can be yours."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer his top)
     (ponteggio-worktree-test--git top "branch" "yours")
     (ponteggio-worktree-test--git his "checkout" "-q" "yours")
     (should (string-search "with the branches pdf and yours?" (car (review-test--press-d buffer #'ignore))))
     ;; A commit of the one it is not on has files that nobody sees there.
     (review-test--put (expand-file-name "../a" his) '("his\n" nil))
     (ponteggio-worktree-test--git his "commit" "-qam" "his")
     (ponteggio-worktree-test--git his "checkout" "-q" "pdf")
     (should (string-search "nothing is only there" (car (review-test--press-d buffer #'ignore))))
     (ponteggio-worktree-test--git his "merge" "-q" "yours")
     (ponteggio-worktree-test--git top "branch" "-D" "yours")
     (ponteggio-worktree-test--git his "checkout" "-q" "-b" "other" "HEAD~1")
     (pcase-let ((`(,asked ,_ ,whole) (review-test--press-d buffer #'ignore)))
       (should whole)
       (should (string-search "1 commit is only there, and is lost." asked))))))

(ert-deftest ponteggio-clean-stops-who-is-at-work ()
  "It asks, stops it and looks again: if it has gone on meanwhile, nothing goes."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer his _top)
     (with-current-buffer buffer (setq-local ponteggio-buffer-state '(working)))
     (let ((process (make-process :name "pdf" :buffer buffer :command '("sleep" "60") :noquery t)))
       (pcase-let ((`(,asked ,said ,_)
                    (review-test--press-d
                     buffer (lambda ()
                              (should (process-live-p process))
                              (review-test--put (expand-file-name "late" his) '("late\n" nil))
                              t))))
         (should (string-prefix-p "pdf is still working: " asked))
         (should (string-search "has gone on meanwhile" said)))
       (should-not (process-live-p process))
       (should (file-exists-p (expand-file-name "late" his)))
       (should (buffer-live-p buffer))
       (should (string-search "sub/late" (car (review-test--press-d buffer #'always))))
       (should-not (file-exists-p his))
       (should-not (buffer-live-p buffer))))))

(ert-deftest ponteggio-clean-does-not-go-if-one-is-there ()
  "A file of his that is not saved stops it, and so does another garzone in there."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer his top)
     (review-test--step his his nil '(type "b"))
     (unwind-protect
         (pcase-let ((`(,asked ,said ,_) (review-test--press-d buffer #'always)))
           (should-not asked)
           (should (string-search "Not saved: sub/b" said)))
       (with-current-buffer (review-test--buffer his "b") (set-buffer-modified-p nil) (kill-buffer)))
     (let ((other (generate-new-buffer "helper")))
       (unwind-protect
           (progn
             (with-current-buffer other
               (ponteggio-pontata-mark (ponteggio-garzone-new 'quiet his '(terminal))))
             (should (string-search "there is also helper" (nth 1 (review-test--press-d buffer #'always)))))
         (kill-buffer other)))
     (should (file-exists-p his))
     (should (file-exists-p top))))
  (review-test--with-garzone
   '(terminal) nil
   (lambda (buffer _his top)
     (should (string-search "no worktree" (nth 1 (review-test--press-d buffer #'always))))
     (should (file-exists-p top)))))

(ert-deftest ponteggio-clean-says-what-one-has-not-seen ()
  "What git ignores is named, a folder by its name, if yours is not the same; and so is a repository."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer his top)
     (seq-do (lambda (folder)
               (review-test--put (expand-file-name "build/deep/x" folder) '("same\n" nil)))
             (list top (expand-file-name "../" his)))
     (should (string-search "nothing is only there" (car (review-test--press-d buffer #'ignore))))
     (review-test--put (expand-file-name "../build/deep/x" his) '("his\n" nil))
     (should (string-search "lost (build/)" (car (review-test--press-d buffer #'ignore))))
     (delete-directory (expand-file-name "../build" his) t)
     (let ((inside (expand-file-name "inside/" his)))
       (make-directory inside)
       (ponteggio-worktree-test--git inside "init" "-q")
       (review-test--put (expand-file-name "x" inside) '("x\n" nil))
       (review-test--commit inside)
       (should (string-search "sub/inside/" (car (review-test--press-d buffer #'ignore))))))))

(ert-deftest ponteggio-clean-that-fails-keeps-the-branch ()
  "If git does not take the folder away, because one has locked it, its commits are there still."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer his top)
     (ponteggio-worktree-test--git top "worktree" "lock" (string-remove-suffix "/sub/" his))
     (should (string-search "locked" (nth 1 (review-test--press-d buffer #'always))))
     (should (file-exists-p his))
     (should (buffer-live-p buffer))
     (should-not (string-empty-p (ponteggio-worktree-test--git top "for-each-ref" "refs/heads/pdf")))
     (ponteggio-worktree-test--git top "worktree" "unlock" (string-remove-suffix "/sub/" his)))))

(ert-deftest ponteggio-clean-knows-who-else-has-a-commit ()
  "A commit that is where another works, or in a tag, or in what is put aside, does not go."
  (review-test--with-garzone
   '(terminal) t
   (lambda (buffer his top)
     (review-test--put (expand-file-name "../a" his) '("his\n" nil))
     (ponteggio-worktree-test--git his "commit" "-qam" "his")
     (let ((nothing (lambda () (string-search "nothing is only there" (car (review-test--press-d buffer #'ignore)))))
           (other (cadr (ponteggio-worktree-make top "other"))))
       (should-not (funcall nothing))
       (ponteggio-worktree-test--git other "checkout" "-q" "--detach" "pdf")
       (should (funcall nothing))
       (ponteggio-worktree-test--git other "checkout" "-q" "other")
       (should-not (funcall nothing))
       (ponteggio-worktree-test--git top "tag" "kept" "pdf")
       (should (funcall nothing))))))

(provide 'ponteggio-yard-review-test)
;;; ponteggio-yard-review-test.el ends here
