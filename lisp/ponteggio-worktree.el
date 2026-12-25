;;; ponteggio-worktree.el --- A garzone on a worktree of its own  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;; Package-Requires: ((emacs "31.1") (sinopia "0.1.0"))

;;; Commentary:
;; A worktree is another directory of the same repository.  A garzone that works in one does not
;; touch yours: you give it a work, look at it, and keep it or throw it away.  One says so when
;; one opens it, with `ponteggio-worktree-map', and the others are opened as always.
;;
;; Ponteggio asks for git, and not for a way to use it: it knows no main branch, and speaks to
;; no other computer.  A worktree begins from the last commit of your directory, whatever branch
;; that is on.  It is beside the repository, in REPOSITORY.ponteggio/NAME, and on a branch of its
;; name, so that its commits are somewhere.
;;
;; To look at a work is to ask what is there that yours has not: `ponteggio-worktree-changes'.  It
;; is read from the disk, so what a command has changed is there too, and nothing is written.
;; To bring it, `ponteggio-worktree-bring', is to write that in yours, as if you had: all of it or
;; nothing, and with no commit.  What was brought is remembered, where git keeps what is of that
;; worktree, so that after it one looks at the rest, and brings the rest.
;; To clean, `ponteggio-worktree-clean', is to take the worktree away, with its branches; and first
;; to say what is there and nowhere else, `ponteggio-worktree-only-there'.
;;
;; shortcut: git is waited for; not waiting, when a repository is so large that one notices.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'ponteggio-pontata)
(require 'ponteggio-garzone)
(require 'ponteggio-sessione)

;;;; Git

(defun ponteggio-worktree--output (directory &rest arguments)
  "Run git in DIRECTORY with ARGUMENTS: (ok OUTPUT), all of it, or (err TEXT)."
  (apply #'ponteggio-worktree--feed "" directory arguments))

(defun ponteggio-worktree--feed (input directory &rest arguments)
  "Run git in DIRECTORY with ARGUMENTS, and give it INPUT to read.
The result is as that of `ponteggio-worktree--output'."
  (let ((errors (make-temp-file "ponteggio-git"))
        ;; What a file has is not to be guessed, nor the ends of its lines, nor its name.
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix))
    (unwind-protect
        (with-temp-buffer
          (setq-local default-directory directory)
          (insert input)
          (pcase (condition-case failure
                     (apply #'call-process-region (point-min) (point-max) "git" t (list t errors) nil
                            arguments)
                   (file-error (error-message-string failure)))
            (0 (sinopia-ok (buffer-string)))
            ((and (pred stringp) why) (sinopia-err why))
            (_ (sinopia-err (with-temp-buffer
                              (insert-file-contents errors)
                              (string-trim (string-remove-prefix "fatal: " (buffer-string))))))))
      (delete-file errors))))

(defun ponteggio-worktree--git (directory &rest arguments)
  "Run git in DIRECTORY with ARGUMENTS: (ok OUTPUT), or (err TEXT), what it says.
OUTPUT is without the ends of line after it."
  (pcase (apply #'ponteggio-worktree--output directory arguments)
    (`(ok ,output) (sinopia-ok (string-trim-right output "\n")))
    (failed failed)))

(defun ponteggio-worktree--ask (directory &rest arguments)
  "What git answers in DIRECTORY to ARGUMENTS, or nil if it fails."
  (pcase (apply #'ponteggio-worktree--git directory arguments) (`(ok ,output) output)))

(defun ponteggio-worktree--top (space)
  "The top of the repository SPACE is in: (ok DIRECTORY), or (err WHY)."
  (pcase (ponteggio-worktree--git space "rev-parse" "--show-toplevel")
    (`(ok ,top) (sinopia-ok (file-name-as-directory top)))
    (`(err ,_) (sinopia-err (format "No git repository in %s: a worktree is of one" space)))))

(defun ponteggio-worktree--beside (top)
  "Where the worktrees of the repository TOP are: beside it, and not in it.
Git, and who looks for files, would find a repository in the repository."
  (file-name-as-directory (concat (directory-file-name top) ".ponteggio")))

;;;; The name of a work

(defun ponteggio-worktree-name (agent taken)
  "A name for the next work of AGENT that is not one of TAKEN: AGENT-1, AGENT-2..."
  (named-let next ((n 1))
    (let ((name (format "%s-%d" agent n)))
      (if (member name taken) (next (1+ n)) name))))

(defun ponteggio-worktree--taken (top)
  "The names a work of the repository TOP cannot have: branches, and files beside."
  (let ((beside (ponteggio-worktree--beside top)))
    (append (split-string (or (ponteggio-worktree--ask top "for-each-ref" "--format=%(refname:short)"
                                                       "refs/heads")
                              "")
                          "\n" t)
            (and (file-directory-p beside)
                 (directory-files beside nil directory-files-no-dot-files-regexp)))))

;;;; Making one

(defun ponteggio-worktree--forget (top folder branches)
  "Take away BRANCHES of the repository TOP, now that FOLDER, a worktree, is gone.
And the directories made to hold it, if there is nothing else in them."
  (seq-do (lambda (branch) (ponteggio-worktree--git top "branch" "-D" "--" branch)) branches)
  (let ((beside (ponteggio-worktree--beside top)))
    (named-let up ((directory (file-name-directory (directory-file-name folder))))
      (when (and (string-prefix-p beside directory) (file-directory-p directory)
                 (directory-empty-p directory))
        (delete-directory directory)
        (up (file-name-directory (directory-file-name directory)))))))

(defun ponteggio-worktree--unmake (top folder name)
  "Take away FOLDER, a worktree of TOP that was just made, and its branch NAME.
Nobody has worked there: nothing is lost."
  (ponteggio-worktree--git top "worktree" "remove" "--force" (directory-file-name folder))
  (ponteggio-worktree--git top "worktree" "prune")
  (ponteggio-worktree--forget top folder (list name)))

(defun ponteggio-worktree-make (space name)
  "Make a worktree NAME of the repository SPACE is in, from its last commit.
\(ok FOLDER), where one works in it: the directory that SPACE is there.  Or
\(err WHY), and then nothing of it is left."
  (pcase (ponteggio-worktree--top space)
    (`(ok ,top)
     (let* ((folder (file-name-as-directory (expand-file-name name (ponteggio-worktree--beside top))))
            (inside (or (ponteggio-worktree--ask space "rev-parse" "--show-prefix") "")))
       (cond ((not (ponteggio-worktree--ask top "check-ref-format" "--branch" name))
              (sinopia-err (format "Git takes no branch named \"%s\"" name)))
             ((ponteggio-worktree--ask top "rev-parse" "--verify" "--quiet" (concat "refs/heads/" name))
              (sinopia-err (format "There is a branch %s already" name)))
             ((file-exists-p folder)
              (sinopia-err (format "There is something already in %s" folder)))
             (t (pcase (ponteggio-worktree--git top "worktree" "add" "--quiet" "-b" name
                                                (directory-file-name folder) "HEAD")
                  ((and `(ok ,_) (guard (file-directory-p (expand-file-name inside folder))))
                   (sinopia-ok (file-name-as-directory (expand-file-name inside folder))))
                  (failed
                   (ponteggio-worktree--unmake top folder name)
                   (pcase failed
                     (`(err ,why) (sinopia-err why))
                     (_ (sinopia-err (format "%s is not in the last commit" inside))))))))))
    (failed failed)))

(defun ponteggio-worktree-with (space name open)
  "Make a worktree NAME of SPACE, and call OPEN with where one works in it.
If OPEN fails, or is quit, the worktree goes."
  (pcase (ponteggio-worktree-make space name)
    (`(err ,why) (user-error "%s" why))
    (`(ok ,folder)
     (condition-case failure
         (funcall open folder)
       ((error quit)
        (pcase (ponteggio-worktree--top space)
          (`(ok ,top)
           (ponteggio-worktree--unmake
            top (file-name-as-directory (expand-file-name name (ponteggio-worktree--beside top))) name)))
        (signal (car failure) (cdr failure)))))))

;;;; What is there that yours has not

;; Here one function calls another with what git has said, and any of them can fail.  So that each
;; does not have to say what to do then, a failure is an error, and those that are called from
;; outside give it as a value: `ponteggio-worktree--with-work'.

(define-error 'ponteggio-worktree-failed "Git has failed")

(defun ponteggio-worktree--must (result)
  "The value of RESULT, (ok VALUE), or the error that it is."
  (pcase-exhaustive result
    (`(ok ,value) value)
    (`(err ,why) (signal 'ponteggio-worktree-failed (list why)))))

(defun ponteggio-worktree--names (output)
  "The names in OUTPUT of git, which has a null after each."
  (split-string output "\0" t))

(defun ponteggio-worktree--parted (yours his)
  "The commit from which YOURS and HIS, two folders, have parted.
Who is merging has the commits of the other already, also before the merge has
ended: git is asked of the commit that it will be."
  (let* ((head (lambda (top)
                 (ponteggio-worktree--must (ponteggio-worktree--git top "rev-parse" "--verify" "HEAD"))))
         (merging (lambda (top)
                    (when-let* ((other (ponteggio-worktree--ask top "rev-parse" "--quiet" "--verify"
                                                                "MERGE_HEAD")))
                      (list (funcall head top) other))))
         (mine (list (funcall head yours)))
         (his-own (list (funcall head his))))
    (or (apply #'ponteggio-worktree--ask his "merge-base"
               (if-let* ((ours (funcall merging yours)))
                   (append his-own ours)
                 (append mine (or (funcall merging his) his-own))))
        (signal 'ponteggio-worktree-failed '("The two have no commit in common")))))

;; What was brought is remembered in a folder of Ponteggio, among what git keeps for the worktree:
;; it goes when the worktree goes.  It is not a name of git, as a branch is: who looks at the
;; history would see it, and git throws away what only another worktree has a name for.

(defun ponteggio-worktree--store (his parted name)
  "The file NAME of what is remembered of HIS, a worktree, since the commit PARTED."
  (expand-file-name (format "ponteggio/%s/%s" parted name)
                    (ponteggio-worktree--must (ponteggio-worktree--git his "rev-parse" "--absolute-git-dir"))))

(defun ponteggio-worktree--points (his parted)
  "Where the work of HIS can be taken from: (KEPT POINT...), the last first.
Each POINT is a tree of git, what was brought one time after the other since
PARTED, or PARTED, the commit.  What was brought before the two have parted
there counts no more.  KEPT are the files that are brought even if yours are as
they were at a point before."
  (let ((file (ponteggio-worktree--store his parted "brought")))
    (pcase-let ((`(,kept . ,trees)
                 (when (file-exists-p file)
                   (with-temp-buffer (insert-file-contents file) (read (current-buffer))))))
      `(,kept ,@trees ,parted))))

(defun ponteggio-worktree--with-tree (his more then)
  "Call THEN with a tree of git, the files of HIS as they are, and a folder.
Git keeps what is staged in an index, and files in its objects: here both are
in the folder, that goes after with all that is there, so that nothing is
written in HIS or in its repository.  MORE is a list of folders that have other
objects, if they are there."
  (let* ((aside (file-name-as-directory (make-temp-file "ponteggio-work" t)))
         (path (lambda (name) (expand-file-name (ponteggio-worktree--ask his "rev-parse" "--git-path" name)
                                                his)))
         (index (funcall path "index"))
         (objects (seq-filter #'file-directory-p
                              (cons (funcall path "objects") more)))
         (process-environment
          (append (list (concat "GIT_INDEX_FILE=" aside "index")
                        (concat "GIT_OBJECT_DIRECTORY=" aside "objects")
                        (concat "GIT_ALTERNATE_OBJECT_DIRECTORIES="
                                ;; In quotes, as a colon would end the name.
                                (mapconcat (lambda (folder)
                                             (format "\"%s\"" (replace-regexp-in-string "[\"\\]" "\\\\\\&" folder)))
                                           objects ":")))
                  process-environment)))
    (unwind-protect
        (progn
          (make-directory (concat aside "objects"))
          ;; Its own index knows which files have not changed: only the others are read.  With its
          ;; time: a file as old as the index is read too, for it can have changed just after.
          (when (file-exists-p index) (copy-file index (concat aside "index") nil t))
          (ponteggio-worktree--must (ponteggio-worktree--git his "add" "--all"))
          (funcall then (ponteggio-worktree--must (ponteggio-worktree--git his "write-tree")) aside))
      (delete-directory aside t))))

;; How a file is, for git, is (MODE OBJECT), or nil if it is not there: two that are equal are the
;; same file.  MODE says if it runs, or is a link; OBJECT is the name of what it has.

(defun ponteggio-worktree--differences (his point tree)
  "How the files of TREE were at POINT, if not as they are: (NAME WAS IS)."
  (seq-map
   (pcase-lambda (`(,how ,name))
     (pcase-let ((`(,was-mode ,mode ,was-object ,object ,_) (split-string (substring how 1)))
                 (file (lambda (mode object) (unless (equal mode "000000") (list mode object)))))
       (list name (funcall file was-mode was-object) (funcall file mode object))))
   (seq-partition (ponteggio-worktree--names
                   (ponteggio-worktree--must
                    (ponteggio-worktree--output his "diff-tree" "-r" "-z" "--raw" "--no-abbrev" "--no-renames"
                                                point tree)))
                  2)))

(defun ponteggio-worktree--place-p (top name)
  "Whether a file can be at NAME in TOP: no folder is there, and it is in folders."
  (named-let there ((folder top) (parts (split-string name "/")))
    (let ((type (file-attribute-type (file-attributes (expand-file-name (car parts) folder)))))
      (if (null (cdr parts))
          (not (eq type t))
        (or (null (file-attributes (expand-file-name (car parts) folder)))
            (and (eq type t)
                 (there (expand-file-name (car parts) folder) (cdr parts))))))))

(defun ponteggio-worktree--now (top names aside)
  "How the files NAMES of TOP are now: a table of those that are there.
A name where no file can be is `no-place' there.  ASIDE is a folder for what git
writes to know it."
  (let ((process-environment (cons (concat "GIT_INDEX_FILE=" (make-temp-name (concat aside "now")))
                                   process-environment))
        (places (seq-group-by (lambda (name) (ponteggio-worktree--place-p top name)) names))
        (table (make-hash-table :test 'equal)))
    (seq-do (lambda (name) (puthash name 'no-place table)) (alist-get nil places))
    ;; The names are said one by one: also one that git is told to ignore is read.
    (ponteggio-worktree--must
     (ponteggio-worktree--feed (mapconcat (lambda (name) (concat name "\0")) (alist-get t places) "")
                               top "update-index" "-z" "--add" "--remove" "--stdin"))
    (seq-do (lambda (line)
              (pcase-let ((`(,mode ,object ,_) (split-string (substring line 0 (string-search "\t" line)))))
                (puthash (substring line (1+ (string-search "\t" line))) (list mode object) table)))
            (ponteggio-worktree--names
             (ponteggio-worktree--must (ponteggio-worktree--output top "ls-files" "--stage" "-z"))))
    table))

(defun ponteggio-worktree--history (his points tree)
  "The files of TREE that were not so at one of POINTS, at least.
Each is (NAME IS WAS...): how it is there, and how it was at each point."
  (let* ((tables (seq-map (lambda (point)
                            (let ((table (make-hash-table :test 'equal)))
                              (seq-do (pcase-lambda (`(,name . ,how)) (puthash name how table))
                                      (ponteggio-worktree--differences his point tree))
                              table))
                          points))
         (is (make-hash-table :test 'equal)))
    (seq-do (lambda (table) (maphash (lambda (name how) (puthash name (nth 1 how) is)) table)) tables)
    (seq-map (lambda (name)
               (let ((now (gethash name is)))
                 `(,name ,now ,@(seq-map (lambda (table) (car (gethash name table (list now)))) tables))))
             (seq-sort #'string< (hash-table-keys is)))))

(defun ponteggio-worktree--with-work (yours his then)
  "Call THEN with the work of HIS that YOURS has not; what it gives, or (err WHY).
YOURS and HIS are two folders, and all of the repository is looked at.  THEN is
called with an alist:

  yours his  the top of each
  tree       the files of HIS, as they are now, as a tree of git
  parted     the commit the two have parted from
  points     all that the work can be taken from: `ponteggio-worktree--points'
  history    the files that are not as they were: `ponteggio-worktree--history'
  changes    those that yours has not: (NAME WAS MINE IS), how the file was, how
             it is in YOURS, and how in HIS
  aside      a folder for what is thrown away after"
  (condition-case failure
      (let* ((yours (ponteggio-worktree--must (ponteggio-worktree--top yours)))
             (his (ponteggio-worktree--must (ponteggio-worktree--top his)))
             (parted (ponteggio-worktree--parted yours his)))
        (ponteggio-worktree--with-tree
         his (list (ponteggio-worktree--store his parted "objects"))
         (lambda (tree aside)
           (pcase-let* ((`(,kept . ,points) (ponteggio-worktree--points his parted))
                        (history (ponteggio-worktree--history his points tree))
                        (mine (ponteggio-worktree--now yours (seq-map #'car history) aside)))
             (funcall
              then
              `((yours . ,yours) (his . ,his) (tree . ,tree) (parted . ,parted) (points . ,points)
                (history . ,history) (aside . ,aside)
                (changes
                 . ,(seq-keep
                     (pcase-lambda (`(,name ,is . ,were))
                       (let* ((mine (gethash name mine))
                              ;; Put back as it was at a point, it is to be taken again from there.
                              (was (if (and (member mine were) (not (member name kept))) mine (car were))))
                         (unless (or (equal is was) (equal is mine)
                                     ;; Git had it, and is told to ignore it now: gone, and it is there.
                                     (and (null is) (file-regular-p (expand-file-name name his))))
                           (list name was mine is))))
                     history))))))))
    (ponteggio-worktree-failed (sinopia-err (cadr failure)))))

;;;; Looking at a work

(defun ponteggio-worktree--patch (work)
  "The changes of WORK, as a patch."
  (let-alist work
    (if (null .changes)
        ""
      ;; The tree that is as his, but for what has changed: and that is all there is between them.
      (let ((line (pcase-lambda (`(,name ,was ,_ ,is))
                    (pcase was
                      ('nil (format "0 %s\t%s\0" (make-string (length (nth 1 is)) ?0) name))
                      (`(,mode ,object) (format "%s %s\t%s\0" mode object name))))))
        (ponteggio-worktree--must (ponteggio-worktree--git .his "read-tree" .tree))
        (ponteggio-worktree--must
         ;; First who goes: a folder can be there in place of a file.
         (ponteggio-worktree--feed (mapconcat line (append (seq-remove #'cadr .changes) (seq-filter #'cadr .changes)) "")
                                   .his "update-index" "-z" "--index-info"))
        (ponteggio-worktree--must
         (ponteggio-worktree--output
          .his "-c" "core.quotePath=false" "diff-tree" "-r" "-p" "--binary" "--no-renames"
          (ponteggio-worktree--must (ponteggio-worktree--git .his "write-tree")) .tree))))))

(defun ponteggio-worktree-changes (yours his)
  "What HIS, a worktree, has and YOURS, your folder, has not.
\(ok PATCH), how its files have changed since the two parted, empty if there is
nothing; or (err WHY).  All the worktree is looked at, whatever folder of it HIS
is, but for what git is told to ignore.  Nothing is written, on either side."
  (ponteggio-worktree--with-work yours his (lambda (work) (sinopia-ok (ponteggio-worktree--patch work)))))

(defun ponteggio-worktree-review (buffer)
  "Show what the garzone in BUFFER has done in its worktree, as a diff.
What you have already is not in it: see `ponteggio-worktree-changes'."
  (pcase-let ((`(garzone ,_ ,_ ,space ,_ ,worktree) (buffer-local-value 'ponteggio-buffer-what buffer)))
    (pcase (ponteggio-worktree-changes space worktree)
      (`(err ,why) (user-error "%s" why))
      (`(ok "") (user-error "Nothing is there that you have not"))
      (`(ok ,patch)
       (pcase-let ((`(ok ,top) (ponteggio-worktree--top worktree)))
         (ponteggio-review-show (buffer-name buffer) top patch))))))

;;;; Bringing a work

(defun ponteggio-worktree--unsaved-p (file)
  "Whether FILE is open in Emacs with something that is not saved."
  (if (file-symlink-p file)
      ;; It is the link that would change, and not the file it leads to.
      (when-let* ((buffer (get-file-buffer file))) (buffer-modified-p buffer))
    (and (find-buffer-visiting file #'buffer-modified-p) t)))

(defun ponteggio-worktree--object (work name object &optional link)
  "A file, of those of WORK that go after, with what OBJECT of git has.
It is as git writes it in a folder at NAME; or as it is, if it is of a LINK."
  (let-alist work
    (let ((file (make-temp-file (concat .aside "part")))
          (default-directory .yours)
          (coding-system-for-write 'utf-8-unix))
      (unless (eql 0 (apply #'call-process "git" nil (list :file file) nil "cat-file"
                            (if link (list "blob" object) (list "--filters" (concat "--path=" name) object))))
        (signal 'ponteggio-worktree-failed (list (concat "Git does not give " name))))
      file)))

(defun ponteggio-worktree--join (work change)
  "What CHANGE, one of WORK, makes of your file: (ok NEW), or (err clash).
NEW is nil if it goes, or (MODE FILE), with FILE that has what it is to have."
  (pcase-let* ((`(,name ,was ,mine ,is) change)
               (all (list was mine is))
               (files-p (lambda (modes) (seq-every-p (lambda (how) (member (car-safe how) modes)) all)))
               (his (lambda () (ponteggio-worktree--object work name (nth 1 is) (equal (car is) "120000")))))
    (cond
     ;; A repository in the repository is not a file.
     ((or (eq mine 'no-place) (equal (car is) "160000")) (sinopia-err 'clash))
     ((equal mine was) (sinopia-ok (and is (list (car is) (funcall his)))))
     ((not (funcall files-p '("100644" "100755"))) (sinopia-err 'clash))
     (t
      (let ((mode (car (if (equal (car is) (car was)) mine is)))
            (yours (make-temp-file (concat (alist-get 'aside work) "part"))))
        (copy-file (expand-file-name name (alist-get 'yours work)) yours t)
        (cond
         ((equal (nth 1 is) (nth 1 was)) (sinopia-ok (list mode yours)))
         ((equal (nth 1 mine) (nth 1 was)) (sinopia-ok (list mode (funcall his))))
         ;; It says how many times they clash, or that it cannot: of either nothing is to be had.
         ((ponteggio-worktree--ask (alist-get 'yours work) "merge-file" "--quiet" yours
                                   (ponteggio-worktree--object work name (nth 1 was)) (funcall his))
          (sinopia-ok (list mode yours)))
         (t (sinopia-err 'clash))))))))

(defun ponteggio-worktree--half (top)
  "The files of TOP that are in the middle of a conflict of git."
  (seq-uniq (seq-map (lambda (line) (substring line (1+ (string-search "\t" line))))
                     (ponteggio-worktree--names
                      (ponteggio-worktree--must
                       (ponteggio-worktree--output top "ls-files" "--unmerged" "-z"))))))

(defun ponteggio-worktree--plan (work half)
  "What it is to bring WORK.
\(ok ((NAME . NEW)...)), all of it, or (stopped ((NAME . WHY)...)), what stops it.
NEW is as in `ponteggio-worktree--join'; WHY is `half', if NAME is in HALF,
`unsaved' or `clash'."
  (let* ((ways (seq-map
                (lambda (change)
                  (let ((name (car change)))
                    (cons name
                          (cond ((member name half) (sinopia-err 'half))
                                ((ponteggio-worktree--unsaved-p (expand-file-name name (alist-get 'yours work)))
                                 (sinopia-err 'unsaved))
                                (t (ponteggio-worktree--join work change))))))
                (alist-get 'changes work)))
         (stopped (seq-keep (pcase-lambda (`(,name . ,way)) (pcase way (`(err ,why) (cons name why)))) ways)))
    (if stopped
        (list 'stopped stopped)
      (sinopia-ok (seq-map (pcase-lambda (`(,name . (ok ,new))) (cons name new)) ways)))))

(defun ponteggio-worktree--with-plan (yours his then)
  "Call THEN with the work of HIS for YOURS and what it is to bring it, a list.
What stops it is given as `ponteggio-worktree--plan' does, with no call of THEN."
  (condition-case failure
      ;; Before: with the work, git reads another index.
      (let ((half (seq-mapcat (lambda (folder)
                                (ponteggio-worktree--half
                                 (ponteggio-worktree--must (ponteggio-worktree--top folder))))
                              (list yours his))))
        (ponteggio-worktree--with-work
         yours his
         (lambda (work)
           (pcase (ponteggio-worktree--plan work half)
             (`(ok ,plan) (funcall then work plan))
             (stopped stopped)))))
    (ponteggio-worktree-failed (sinopia-err (cadr failure)))))

(defun ponteggio-worktree-to-bring (yours his)
  "What there is to bring from HIS, a worktree, to YOURS, your folder.
\(ok NAMES), the files; (stopped ((NAME . WHY)...)), those that stop it all, and
WHY is `clash', if you have both changed the same lines, `unsaved' or `half', in
the middle of a conflict; or (err WHY).  Nothing is written."
  (ponteggio-worktree--with-plan yours his (lambda (_work plan) (sinopia-ok (seq-map #'car plan)))))

(defun ponteggio-worktree--put (file new)
  "Make FILE as NEW is: (MODE HAS), a file with what it is to have, or nil."
  (let ((there (file-attributes file)))
    (when (and there (or (null new) (equal (car new) "120000") (file-symlink-p file)))
      (delete-file file))
    (pcase new
      ('nil nil)
      (`("120000" ,has)
       (make-directory (file-name-directory file) t)
       (make-symbolic-link (with-temp-buffer
                             (let ((coding-system-for-read 'utf-8-unix)) (insert-file-contents has))
                             (buffer-string))
                           file))
      (`(,mode ,has)
       (make-directory (file-name-directory file) t)
       ;; Who can read it, or write it, is as it was.
       (let ((modes (if (file-regular-p file) (file-modes file) (logand (default-file-modes) #o666))))
         (copy-file has file t)
         (set-file-modes file (if (equal mode "100755")
                                  (logior modes (ash (logand modes #o444) -2))
                                (logand modes (lognot #o111)))))))))

(defun ponteggio-worktree--as-it-is (file aside)
  "A function that makes FILE as it is now, whatever happens to it.
ASIDE is a folder to keep it in."
  (pcase (file-attribute-type (file-attributes file))
    ((and (pred stringp) where)
     (lambda ()
       (when (file-attributes file) (delete-file file))
       (make-symbolic-link where file)))
    ((guard (file-attributes file))
     (let ((kept (make-temp-file (concat aside "kept"))))
       (copy-file file kept t t t t)
       (lambda ()
         (when (file-symlink-p file) (delete-file file))
         (copy-file kept file t t t t))))
    (_ (lambda () (when (file-attributes file) (delete-file file))))))

(defun ponteggio-worktree--remember (work)
  "Remember that WORK is brought, now that your files have it.
What git has thrown away by then is not to be missed, so that what is of the
work, and not of the commit the two have parted from, is kept here too."
  (let-alist work
    (let* ((mine (ponteggio-worktree--now .yours (seq-map #'car .history) .aside))
           ;; What is joined can be by chance as it was at a point before.
           (kept (seq-keep (pcase-lambda (`(,name ,is . ,were))
                             (let ((mine (gethash name mine)))
                               (and (member mine were) (not (equal mine is)) name)))
                           .history))
           (before (butlast .points))
           (file (ponteggio-worktree--store .his .parted "brought"))
           (objects (ponteggio-worktree--store .his .parted "objects"))
           (new (concat .aside "brought"))
           (print-length nil)
           (print-level nil)
           (coding-system-for-write 'utf-8-unix))
      (make-directory (expand-file-name "pack" objects) t)
      (ponteggio-worktree--must
       (ponteggio-worktree--feed (format "%s\n^%s\n" .tree .parted) .his
                                 "pack-objects" "--quiet" "--revs" (expand-file-name "pack/pack" objects)))
      (write-region (prin1-to-string `(,kept ,.tree ,@before)) nil new nil 'silent)
      (rename-file new file t))))

(defun ponteggio-worktree--read-again (file)
  "Read FILE again in the buffer it is open in, if any: it has changed on the disk."
  (when-let* (((file-exists-p file))
              (buffer (or (get-file-buffer file) (find-buffer-visiting file)))
              ((not (buffer-modified-p buffer))))
    (with-current-buffer buffer (revert-buffer t t t))))

(defun ponteggio-worktree-bring (yours his)
  "Bring to YOURS, your folder, what HIS, a worktree, has and it has not.
It gives what `ponteggio-worktree-to-bring' does, and if that is (ok NAMES) your
files have it: all of them, or none if one cannot be written.  What you have
changed stays, nothing is staged, and those you have open are read again."
  (pcase (ponteggio-worktree--with-plan
          yours his
          (lambda (work plan)
            (let-alist work
              (let* ((file (lambda (name) (expand-file-name name .yours)))
                     (undo (seq-map (pcase-lambda (`(,name . ,_))
                                      (ponteggio-worktree--as-it-is (funcall file name) .aside))
                                    plan))
                     ;; Not to be left at the half.
                     (inhibit-quit t))
                (when plan
                  (condition-case failure
                      (progn
                        (seq-do (pcase-lambda (`(,name . ,new)) (ponteggio-worktree--put (funcall file name) new))
                                plan)
                        (ponteggio-worktree--remember work))
                    (error
                     (seq-do #'funcall undo)
                     (signal 'ponteggio-worktree-failed
                             (list (if (eq (car failure) 'ponteggio-worktree-failed)
                                       (cadr failure)
                                     (error-message-string failure)))))))
                (sinopia-ok (seq-map (lambda (it) (funcall file (car it))) plan))))))
    (`(ok ,files)
     (seq-do #'ponteggio-worktree--read-again files)
     (sinopia-ok files))
    (other other)))

(defun ponteggio-worktree--files (names)
  "How one says that there are NAMES."
  (if (cdr names) (format "%d files" (length names)) "1 file"))

(defun ponteggio-worktree--stopped (files)
  "What one reads when FILES, each (NAME . WHY), stop who brings."
  (concat
   "Nothing is brought.  "
   (mapconcat (pcase-lambda (`(,why . ,files))
                (concat (string-join (seq-map #'car files) ", ")
                        (pcase-exhaustive why
                          ('clash ": you have both changed it there")
                          ('unsaved ": not saved")
                          ('half ": in the middle of a conflict"))))
              (seq-group-by #'cdr files)
              "; ")))

(defun ponteggio-worktree-take (buffer)
  "Bring the work of the garzone in BUFFER to your folder, if you say so.
See `ponteggio-worktree-bring'."
  (pcase-let ((`(garzone ,_ ,_ ,space ,_ ,worktree) (buffer-local-value 'ponteggio-buffer-what buffer))
              (name (buffer-name buffer))
              (refused (lambda (result)
                         (pcase-exhaustive result
                           (`(err ,why) (user-error "%s" why))
                           (`(stopped ,files) (user-error "%s" (ponteggio-worktree--stopped files)))
                           ('(ok nil) (user-error "Nothing is there that you have not"))))))
    (pcase (ponteggio-worktree-to-bring space worktree)
      (`(ok ,(and (pred consp) names))
       (when (y-or-n-p (format "%s%s: bring %s to your folder? " name
                               (if (eq (car (buffer-local-value 'ponteggio-buffer-state buffer)) 'working)
                                   " is still working"
                                 "")
                               (ponteggio-worktree--files names)))
         ;; What is there now, and not when it was asked.
         (pcase (ponteggio-worktree-bring space worktree)
           (`(ok ,(and (pred consp) files))
            (message "%s from %s: in your folder, with no commit" (ponteggio-worktree--files files) name))
           (other (funcall refused other)))))
      (other (funcall refused other)))))

;;;; Cleaning

(defun ponteggio-worktree--branches (yours his)
  "The branches that go with the worktree HIS of YOURS, the tops of the two.
It is the one it was given, if it is there still, and the one it is on."
  (let ((beside (ponteggio-worktree--beside yours)))
    (seq-filter (lambda (branch)
                  (ponteggio-worktree--ask yours "rev-parse" "--quiet" "--verify" (concat "refs/heads/" branch)))
                (seq-uniq
                 (append (and (string-prefix-p beside his)
                              (list (directory-file-name (string-remove-prefix beside his))))
                         (when-let* ((on (ponteggio-worktree--ask his "symbolic-ref" "--quiet" "HEAD")))
                           (list (string-remove-prefix "refs/heads/" on))))))))

(defun ponteggio-worktree--elsewhere (yours his branches)
  "What makes git leave out the commits that stay when HIS and BRANCHES go.
It is a list of arguments, for a git in YOURS: all that has a name but for
BRANCHES, a tag or what was sent elsewhere too, and where others are at work."
  ;; By itself --all is also where the worktrees are, and HIS is one.
  (append '("--single-worktree" "--not")
          (seq-map (lambda (branch) (concat "--exclude=refs/heads/" branch)) branches)
          '("--all")
          (seq-keep (lambda (worktree)
                      (let ((lines (split-string worktree "\n" t)))
                        (unless (member (concat "worktree " (directory-file-name his)) lines)
                          (seq-some (lambda (line)
                                      (and (string-prefix-p "HEAD " line) (string-remove-prefix "HEAD " line)))
                                    lines))))
                    (split-string (ponteggio-worktree--must
                                   (ponteggio-worktree--git yours "worktree" "list" "--porcelain"))
                                  "\n\n"))))

(defun ponteggio-worktree--commits (yours his branches)
  "The commits that go with HIS and BRANCHES, and those they were made on.
\(GO OTHER POINTS): GO are all those that go, OTHER those of them that the files
of HIS do not come from, for they are of a branch it is not on; and POINTS those
that stay, and that the files of HIS come from."
  (let* ((elsewhere (ponteggio-worktree--elsewhere yours his branches))
         (commits (lambda (&rest arguments)
                    (split-string (ponteggio-worktree--must
                                   (apply #'ponteggio-worktree--git yours "rev-list" (append arguments elsewhere)))
                                  "\n" t)))
         (his-own (cons (ponteggio-worktree--must (ponteggio-worktree--git his "rev-parse" "--verify" "HEAD"))
                        (when-let* ((other (ponteggio-worktree--ask his "rev-parse" "--quiet" "--verify"
                                                                    "MERGE_HEAD")))
                          (list other))))
         (from (apply commits "--boundary" his-own))
         (go (apply commits (append his-own (seq-map (lambda (branch) (concat "refs/heads/" branch)) branches)))))
    (list go
          (seq-difference go from)
          (append (seq-difference his-own go)
                  (seq-keep (lambda (line) (and (string-prefix-p "-" line) (substring line 1))) from)))))

(defun ponteggio-worktree--files-only-there (yours his points)
  "The files of HIS that are neither as in YOURS nor as at one of POINTS, commits."
  (ponteggio-worktree--with-tree
   his nil
   (lambda (tree aside)
     (let* ((history (ponteggio-worktree--history
                      his
                      ;; Made on nothing, all of it is new.
                      (or points (list (ponteggio-worktree--must (ponteggio-worktree--git his "mktree"))))
                      tree))
            (mine (ponteggio-worktree--now yours (seq-map #'car history) aside)))
       (append
        (seq-keep (pcase-lambda (`(,name ,is . ,were))
                    (unless (or (member is were) (equal is (gethash name mine))
                                ;; Git is told to ignore it now: it is there, and is said with those.
                                (and (null is) (file-regular-p (expand-file-name name his))))
                      name))
                  history)
        ;; Of a repository in the repository git knows a commit, and not what is there.
        (seq-keep (lambda (line)
                    (let ((name (substring line (1+ (string-search "\t" line)))))
                      (and (string-prefix-p "160000 " line)
                           (file-directory-p (expand-file-name name his))
                           (not (directory-empty-p (expand-file-name name his)))
                           (file-name-as-directory name))))
                  (ponteggio-worktree--names
                   (ponteggio-worktree--must (ponteggio-worktree--output his "ls-files" "--stage" "-z")))))))))

(defun ponteggio-worktree--ignored-only-there (yours his)
  "What git is told to ignore, and is in HIS and not so in YOURS.
It is of files, or of whole folders."
  (seq-remove (lambda (name)
                (ponteggio-worktree--ask yours "diff" "--no-index" "--quiet" "--no-ext-diff" "--no-textconv" "--"
                                         (directory-file-name (expand-file-name name yours))
                                         (directory-file-name (expand-file-name name his))))
              (ponteggio-worktree--names
               (ponteggio-worktree--must
                (ponteggio-worktree--output his "ls-files" "--others" "--ignored" "--exclude-standard"
                                            "--directory" "--no-empty-directory" "-z")))))

(defun ponteggio-worktree-only-there (yours his)
  "What would be lost if HIS, a worktree of YOURS, your folder, were taken away.
\(ok ONLY), an alist:

  commits  those that no other branch has, nor what was sent elsewhere
  other    those of them that are of a branch HIS is not on
  files    those that are neither as yours nor as in a commit that stays
  ignored  what git is told to ignore, and you have not
  branches that go with it

Or (stopped NAMES), files of HIS that you are writing in Emacs, and have not
saved; or (err WHY)."
  (condition-case failure
      (let* ((yours (ponteggio-worktree--must (ponteggio-worktree--top yours)))
             (his (ponteggio-worktree--must (ponteggio-worktree--top his)))
             (written (seq-keep (lambda (buffer)
                                  (when-let* ((file (buffer-local-value 'buffer-file-truename buffer))
                                              (file (expand-file-name file)))
                                    (and (buffer-modified-p buffer) (string-prefix-p his file)
                                         (string-remove-prefix his file))))
                                (buffer-list))))
        (if written
            (list 'stopped written)
          (pcase-let* ((branches (ponteggio-worktree--branches yours his))
                       (`(,commits ,other ,points) (ponteggio-worktree--commits yours his branches)))
            (sinopia-ok `((commits . ,commits)
                          (other . ,other)
                          (files . ,(ponteggio-worktree--files-only-there yours his points))
                          (ignored . ,(ponteggio-worktree--ignored-only-there yours his))
                          (branches . ,branches))))))
    (ponteggio-worktree-failed (sinopia-err (cadr failure)))))

(defun ponteggio-worktree-clean (yours his said)
  "Take away HIS, a worktree of YOURS, your folder, with its branches.
SAID is what one was told that is lost, as `ponteggio-worktree-only-there' has
it: if it is no more so nothing is done.  Give (ok nil), or (changed ONLY), what
is there now, or (stopped NAMES), or (err WHY)."
  (pcase (ponteggio-worktree-only-there yours his)
    (`(ok ,(and only (pred (not (equal said))))) (list 'changed only))
    (`(ok ,only)
     (condition-case failure
         (let ((top (ponteggio-worktree--must (ponteggio-worktree--top yours)))
               (folder (ponteggio-worktree--must (ponteggio-worktree--top his))))
           (ponteggio-worktree--must
            (ponteggio-worktree--git top "worktree" "remove" "--force" (directory-file-name folder)))
           (ponteggio-worktree--forget top folder (alist-get 'branches only))
           (sinopia-ok nil))
       (ponteggio-worktree-failed (sinopia-err (cadr failure)))))
    (other other)))

(defun ponteggio-worktree--how-many (things one)
  "How one says how many THINGS there are, each ONE; nil if there is none."
  (pcase (length things)
    (0 nil)
    (1 (format "1 %s" one))
    (n (format "%d %ss" n one))))

(defun ponteggio-worktree--question (name working only)
  "What is asked to clean NAME, who may be WORKING, when ONLY is lost: (ASK TEXT).
ASK is the function to ask with: one that wants the whole word, if there is what
is nowhere else."
  (let-alist only
    (let* ((files (append .files .ignored))
           (lost (or files .other))
           (many (string-join (seq-filter #'identity (list (ponteggio-worktree--how-many .commits "commit")
                                                           (ponteggio-worktree--how-many files "file")))
                              " and "))
           (are (if (cdr (append .commits files)) "are" "is")))
      (list (if lost #'yes-or-no-p #'y-or-n-p)
            (concat name (if working " is still working: " ": ")
                    (cond (lost (format "%s %s only there, and %s lost%s.  "
                                        many are are
                                        (if files
                                            (format " (%s%s)" (string-join (seq-take files 5) ", ")
                                                    (if (nthcdr 5 files) ", ..." ""))
                                          "")))
                          (.commits (format "%s %s only there, but you have the files.  " many are))
                          (t "nothing is only there.  "))
                    "Take it away"
                    (if (equal .branches (list name))
                        ""
                      (pcase .branches
                        ('nil "")
                        (`(,branch) (format ", with the branch %s" branch))
                        (_ (format ", with the branches %s" (string-join .branches " and ")))))
                    "? ")))))

(defun ponteggio-worktree--others (buffer top)
  "The names of the garzoni that work in TOP, but for that of BUFFER."
  (seq-keep (lambda (other)
              (pcase (buffer-local-value 'ponteggio-buffer-what other)
                ((and `(garzone . ,_) (guard (not (eq other buffer))))
                 (and (string-prefix-p top (file-name-as-directory (file-truename (ponteggio-folder-of other))))
                      (buffer-name other)))))
            (buffer-list)))

(defun ponteggio-worktree-put-away (buffer)
  "Take away the garzone in BUFFER and its worktree, if you say so.
What is only there is said first; and if meanwhile it has changed, it is stopped
but nothing goes.  See `ponteggio-worktree-clean'."
  (pcase-let* ((`(garzone ,_ ,_ ,space ,_ ,worktree) (buffer-local-value 'ponteggio-buffer-what buffer))
               (name (buffer-name buffer))
               (refused (lambda (result)
                          (pcase-exhaustive result
                            (`(err ,why) (user-error "%s" why))
                            (`(changed ,_)
                             (user-error "%s has gone on meanwhile, and is stopped: nothing is taken away" name))
                            (`(stopped ,names) (user-error "Nothing is taken away.  Not saved: %s"
                                                           (string-join names ", ")))))))
    (when-let* ((others (ponteggio-worktree--others
                         buffer (pcase (ponteggio-worktree--top worktree) (`(ok ,top) top) (_ worktree)))))
      (user-error "In its worktree there is also %s" (string-join others ", ")))
    (pcase (ponteggio-worktree-only-there space worktree)
      (`(ok ,only)
       (pcase-let ((`(,ask ,question)
                    (ponteggio-worktree--question
                     name (eq (car (buffer-local-value 'ponteggio-buffer-state buffer)) 'working) only)))
         (when (funcall ask question)
           ;; First it stops: or it could write after one has looked.
           (when-let* ((process (get-buffer-process buffer))) (delete-process process))
           (pcase (ponteggio-worktree-clean space worktree only)
             ('(ok nil)
              (when (buffer-live-p buffer) (kill-buffer buffer))
              (message "%s is not there any more" name))
             (other (funcall refused other))))))
      (other (funcall refused other)))))

;;;; The command

(defun ponteggio-worktree--read-name (space agent)
  "Ask for the name of a work of AGENT in SPACE; a free one is proposed."
  (pcase (ponteggio-worktree--top space)
    (`(err ,why) (user-error "%s" why))
    (`(ok ,top)
     (let ((free (ponteggio-worktree-name agent (ponteggio-worktree--taken top))))
       (string-trim (read-string (format-prompt "Name of the work" free) nil nil free))))))

(defun ponteggio-worktree-open (directory name agent channel)
  "Open a garzone of AGENT for DIRECTORY on a worktree of its own, NAME; go to it.
CHANNEL is how one speaks to it.  Its files are those of the last commit, and
yours are not touched; how many you have changed since is said."
  (let ((space (file-name-as-directory (expand-file-name directory))))
    (ponteggio-worktree-with
     space name
     (lambda (folder)
       (let ((what (ponteggio-garzone-new agent space channel folder)))
         (if (ponteggio-text-p what)
             (ponteggio-go (ponteggio-sessione-open name what))
           (ponteggio-garzone-open name what #'ponteggio-go)))))
    (let ((mine (length (split-string (or (ponteggio-worktree--ask space "status" "--porcelain"
                                                                   "--untracked-files=all")
                                          "")
                                      "\n" t))))
      (message "%s is from your last commit%s" name
               (pcase mine
                 (0 "")
                 (1 ": 1 file you have changed is not in it")
                 (_ (format ": %d files you have changed are not in it" mine)))))))

(defun ponteggio-worktree--read ()
  "Ask what one asks to open a garzone, and the name of its work: a list."
  (let ((directory (ponteggio-read-directory))
        (agent (ponteggio-read-agent)))
    (list directory (ponteggio-worktree--read-name directory agent) agent)))

;;;###autoload
(defun ponteggio-worktree-garzone (directory name &optional agent)
  "As `ponteggio-garzone' in DIRECTORY, but on a worktree of its own, NAME.
NAME is that of the work: of the worktree, of its branch and of the garzone.
AGENT is a name of `ponteggio-agents'.  Interactively it asks what
`ponteggio-garzone' does, and the name: a free one is proposed."
  (interactive (ponteggio-worktree--read))
  (ponteggio-worktree-open directory name (or agent ponteggio-garzone-agent)
                           (ponteggio-channel-terminal)))

;;;###autoload
(defun ponteggio-worktree-sessione (directory name &optional agent)
  "As `ponteggio-sessione' in DIRECTORY, but on a worktree of its own, NAME.
NAME and AGENT are as in `ponteggio-worktree-garzone'."
  (interactive (ponteggio-worktree--read))
  (ponteggio-worktree-open directory name (or agent ponteggio-garzone-agent)
                           (ponteggio-channel-text nil)))

(defvar-keymap ponteggio-worktree-map
  :doc "The commands that open a garzone, on a worktree of its own: the same letters.
It is a prefix, as \\`C-x 4' is for another window and \\`C-x t' for another tab."
  "g" #'ponteggio-worktree-garzone
  "S" #'ponteggio-worktree-sessione)

(keymap-set ponteggio-command-map "w" ponteggio-worktree-map)

(provide 'ponteggio-worktree)
;;; ponteggio-worktree.el ends here
