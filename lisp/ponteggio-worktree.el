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
;; shortcut: git is waited for; not waiting, when a repository is so large that one notices.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'ponteggio-pontata)
(require 'ponteggio-garzone)
(require 'ponteggio-sessione)

;;;; Git

(defun ponteggio-worktree--git (directory &rest arguments)
  "Run git in DIRECTORY with ARGUMENTS: (ok OUTPUT), or (err TEXT), what it says."
  (let ((errors (make-temp-file "ponteggio-git")))
    (unwind-protect
        (with-temp-buffer
          (setq-local default-directory directory)
          (pcase (condition-case failure
                     (apply #'call-process "git" nil (list t errors) nil arguments)
                   (file-error (error-message-string failure)))
            (0 (sinopia-ok (string-trim-right (buffer-string) "\n")))
            ((and (pred stringp) why) (sinopia-err why))
            (_ (sinopia-err (with-temp-buffer
                              (insert-file-contents errors)
                              (string-trim (string-remove-prefix "fatal: " (buffer-string))))))))
      (delete-file errors))))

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
