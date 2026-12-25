;;; ponteggio-worktree.el --- A garzone on a worktree of its own  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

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
  (let ((errors (make-temp-file "ponteggio-git"))
        ;; What a file has is not to be guessed, nor the ends of its lines.
        (coding-system-for-read 'utf-8-unix))
    (unwind-protect
        (with-temp-buffer
          (setq-local default-directory directory)
          (pcase (condition-case failure
                     (apply #'call-process "git" nil (list t errors) nil arguments)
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

(defun ponteggio-worktree--unmake (top folder name)
  "Take away FOLDER, a worktree of TOP that was just made, and its branch NAME.
Nobody has worked there: nothing is lost."
  (ponteggio-worktree--git top "worktree" "remove" "--force" (directory-file-name folder))
  (ponteggio-worktree--git top "worktree" "prune")
  (ponteggio-worktree--git top "branch" "-D" "--" name)
  ;; The directories made to hold it, if there is nothing else in them.
  (let ((beside (ponteggio-worktree--beside top)))
    (named-let up ((directory (file-name-directory (directory-file-name folder))))
      (when (and (string-prefix-p beside directory) (file-directory-p directory)
                 (directory-empty-p directory))
        (delete-directory directory)
        (up (file-name-directory (directory-file-name directory)))))))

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

;;;; Looking at a work

(defun ponteggio-worktree--parted (yours his)
  "Where YOURS and HIS, two folders, have parted: (ok COMMIT), or (err WHY)."
  (pcase (ponteggio-worktree--git yours "rev-parse" "--verify" "HEAD")
    (`(ok ,commit)
     (if-let* ((parted (ponteggio-worktree--ask his "merge-base" "HEAD" commit)))
         (sinopia-ok parted)
       (sinopia-err "The two have no commit in common")))
    (failed failed)))

(defun ponteggio-worktree--with-tree (his then)
  "Call THEN with a tree of git that has the files of HIS, a folder, as they are.
Or give (err WHY).  Git keeps what is staged in an index, and files in its
objects: here both are a copy that goes after, so that nothing is written in HIS
or in its repository."
  (let* ((aside (file-name-as-directory (make-temp-file "ponteggio-look" t)))
         (path (lambda (name) (expand-file-name (ponteggio-worktree--ask his "rev-parse" "--git-path" name)
                                                his)))
         (index (funcall path "index"))
         (process-environment
          (append (list (concat "GIT_INDEX_FILE=" aside "index")
                        (concat "GIT_OBJECT_DIRECTORY=" aside "objects")
                        ;; In quotes, as a colon would end the name.
                        (format "GIT_ALTERNATE_OBJECT_DIRECTORIES=\"%s\""
                                (replace-regexp-in-string "[\"\\]" "\\\\\\&"
                                                          (funcall path "objects"))))
                  process-environment)))
    (unwind-protect
        (progn
          (make-directory (concat aside "objects"))
          ;; Its own index knows which files have not changed: only the others are read.  With its
          ;; time: a file as old as the index is read too, for it can have changed just after.
          (when (file-exists-p index) (copy-file index (concat aside "index") nil t))
          (pcase (ponteggio-worktree--git his "add" "--all")
            (`(ok ,_) (pcase (ponteggio-worktree--git his "write-tree")
                        (`(ok ,tree) (funcall then tree))
                        (failed failed)))
            (failed failed)))
      (delete-directory aside t))))

(defun ponteggio-worktree--bytes (file)
  "The bytes of FILE."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun ponteggio-worktree--same-p (one other)
  "Whether ONE and OTHER are the same file, for git: its bytes, and if it runs.
Two that are not there are the same, and so two links to one place."
  (let ((here (file-attributes one))
        (there (file-attributes other)))
    (and (eq (null here) (null there))
         (equal (file-attribute-type here) (file-attribute-type there))
         (or (not (null (file-attribute-type here)))
             (null here)
             (and (eql (file-attribute-size here) (file-attribute-size there))
                  (eq (file-executable-p one) (file-executable-p other))
                  (equal (ponteggio-worktree--bytes one) (ponteggio-worktree--bytes other)))))))

(defun ponteggio-worktree--between (parted tree yours his)
  "The changes from PARTED, a commit, to TREE, that HIS is, and that YOURS has not.
As `ponteggio-worktree-changes' gives them."
  (pcase (ponteggio-worktree--output his "diff-tree" "-r" "-z" "--no-renames" "--name-status" parted tree)
    (`(ok ,changes)
     (let ((left-out (seq-filter
                      (pcase-lambda (`(,how ,name))
                        (let ((file (expand-file-name name his)))
                          (or (ponteggio-worktree--same-p file (expand-file-name name yours))
                              ;; Git had it, and is told to ignore it now: gone, and it is there.
                              (and (equal how "D") (file-attributes file) (not (file-directory-p file))))))
                      (seq-partition (split-string changes "\0" t) 2))))
       (apply #'ponteggio-worktree--output his
              "-c" "core.quotePath=false" "diff-tree" "-r" "-p" "--binary" "--no-renames" parted tree
              "--" "." (seq-map (pcase-lambda (`(,_ ,name)) (concat ":(exclude,literal)" name)) left-out))))
    (failed failed)))

(defun ponteggio-worktree-changes (yours his)
  "What HIS, a worktree, has and YOURS, your folder, has not.
\(ok PATCH), how its files have changed since the two parted, empty if there is
nothing; or (err WHY).  All the worktree is looked at, whatever folder of it HIS
is, but for what git is told to ignore.  Nothing is written, on either side."
  (pcase (list (ponteggio-worktree--top yours) (ponteggio-worktree--top his))
    (`((ok ,yours) (ok ,his))
     (pcase (ponteggio-worktree--parted yours his)
       (`(ok ,parted)
        (ponteggio-worktree--with-tree
         his (lambda (tree) (ponteggio-worktree--between parted tree yours his))))
       (failed failed)))
    ((or `(,(and failed `(err ,_)) ,_) `(,_ ,failed)) failed)))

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
