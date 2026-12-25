;;; ponteggio-worktree-test.el --- The laws of the worktree of a garzone  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; The laws of docs/design.org, « Il worktree ».  They are of what git does, so git is here: a
;; repository is made for each case, in a state one could have it in, and thrown away.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'seq)
(require 'sinopia-law)
(require 'ponteggio)

;;;; A repository

(defun ponteggio-worktree-test--git (directory &rest arguments)
  "What git says in DIRECTORY with ARGUMENTS; an error if it fails."
  (with-temp-buffer
    (setq-local default-directory directory)
    ;; Names are not to be guessed: with a null among them Emacs would take them for bytes.
    (unless (zerop (let ((coding-system-for-read 'utf-8-unix))
                     (apply #'call-process "git" nil t nil "-c" "user.name=a" "-c" "user.email=a@b"
                            "-c" "commit.gpgsign=false" arguments)))
      (error "git %S: %s" arguments (buffer-string)))
    (buffer-string)))

(defun ponteggio-worktree-test--write (file text)
  "Write TEXT in FILE, and the directories it is in."
  (make-directory (file-name-directory file) t)
  (write-region text nil file nil 'silent))

(defconst ponteggio-worktree-test--states
  '((edit) (stage) (untracked) (delete) (branch) (detach) (commit) (ignored))
  "What one can have done in a repository, before.")

(defun ponteggio-worktree-test--do (top state)
  "Have the repository TOP in STATE too."
  (let ((git (lambda (&rest arguments) (apply #'ponteggio-worktree-test--git top arguments)))
        (write (lambda (name text)
                 (ponteggio-worktree-test--write (expand-file-name name top) text))))
    (pcase-exhaustive (car state)
      ('edit (funcall write "a" "edited\n"))
      ('stage (funcall write "sub/b" "staged\n") (funcall git "add" "sub/b"))
      ('untracked (funcall write "new/c" "new\n"))
      ('delete (delete-file (expand-file-name "d" top)))
      ('branch (funcall git "checkout" "-q" "-B" "mine"))
      ('detach (funcall git "checkout" "-q" "--detach"))
      ('commit (funcall write "e" "more\n") (funcall git "add" "e")
               (funcall git "commit" "-q" "-m" "more" "--" "e"))
      ('ignored (funcall write "build/o" "o\n")))))

(defun ponteggio-worktree-test--in-a-repository (states then)
  "What THEN gives of a repository in STATES, called with its directory."
  (let* ((yard (file-truename (file-name-as-directory (make-temp-file "yard" t))))
         (top (file-name-as-directory (expand-file-name "api" yard))))
    (unwind-protect
        (progn
          (make-directory top)
          (ponteggio-worktree-test--git top "init" "-q" "-b" "main")
          (seq-do (lambda (name) (ponteggio-worktree-test--write (expand-file-name name top) "one\n"))
                  '("a" "d" "sub/b"))
          (ponteggio-worktree-test--write (expand-file-name ".gitignore" top) "build/\n")
          (ponteggio-worktree-test--git top "add" ".")
          (ponteggio-worktree-test--git top "commit" "-q" "-m" "one")
          (ponteggio-worktree-test--git top "branch" "taken")
          (ponteggio-worktree-test--write (expand-file-name "api.ponteggio/there/x" yard) "x\n")
          (seq-do (lambda (state) (ponteggio-worktree-test--do top state)) states)
          (funcall then top))
      (delete-directory yard t))))

(defun ponteggio-worktree-test--files (directory)
  "The files under DIRECTORY, without those of git, each (NAME . TEXT)."
  (seq-map (lambda (file)
             (cons (file-relative-name file directory)
                   (with-temp-buffer (insert-file-contents file) (buffer-string))))
           (seq-remove (lambda (file) (string-match-p "/\\.git\\(/\\|\\'\\)" file))
                       (directory-files-recursively directory ""))))

(defun ponteggio-worktree-test--see (top)
  "All one can see of one's own in the repository TOP: files, branch, index, last commit."
  (list (ponteggio-worktree-test--files top)
        (ponteggio-worktree-test--git top "status" "--porcelain=v2" "--branch")
        (ponteggio-worktree-test--git top "ls-files" "-s")
        (ponteggio-worktree-test--git top "stash" "list")))

(defun ponteggio-worktree-test--there (top)
  "What there is of worktrees in the repository TOP: git's, the branches, the files beside."
  (list (ponteggio-worktree-test--git top "worktree" "list" "--porcelain")
        (ponteggio-worktree-test--git top "for-each-ref" "refs/heads")
        (directory-files-recursively (concat (directory-file-name top) ".ponteggio") "" t)))

(defun ponteggio-worktree-test--gen-states ()
  "A generator of what one has done before."
  (sinopia-gen-map (lambda (states) (seq-uniq (seq-take states 4)))
                   (sinopia-gen-list (sinopia-gen-element ponteggio-worktree-test--states))))

(defun ponteggio-worktree-test--gen-name ()
  "A generator of names of a work; more than half are good."
  (sinopia-gen-element '("pdf" "pdf" "fix/pdf" "claude-1" "è" "main" "taken" "there" "a b" "-x" "../up" "")))

(defun ponteggio-worktree-test--good-p (name)
  "Whether a worktree can have NAME, in the repositories made here."
  (and (member name '("pdf" "fix/pdf" "claude-1" "è")) t))

;;;; The laws

(sinopia-law-ert
 (sinopia-law 'worktree-leaves-yours-alone
              "Making a worktree, or not being able to, changes nothing of one's own directory.
Not a file, nor the branch one is on, nor what is staged."
              (list (ponteggio-worktree-test--gen-states) (ponteggio-worktree-test--gen-name)
                    (sinopia-gen-element '("" "" "sub/" "new/")))
              (lambda (states name in)
                (ponteggio-worktree-test--in-a-repository
                 states
                 (lambda (top)
                   (let ((before (ponteggio-worktree-test--see top)))
                     (make-directory (expand-file-name in top) t)
                     (ponteggio-worktree-make (expand-file-name in top) name)
                     (equal (ponteggio-worktree-test--see top) before)))))))

(sinopia-law-ert
 (sinopia-law 'worktree-is-your-last-commit
              "It has the files of the last commit, on a branch of its name, and one works in it.
In the same directory of the repository as one's own, if that is not its top."
              (list (ponteggio-worktree-test--gen-states) (ponteggio-worktree-test--gen-name)
                    (sinopia-gen-element '("" "" "sub/")))
              (lambda (states name in)
                (ponteggio-worktree-test--in-a-repository
                 states
                 (lambda (top)
                   (let ((commit (ponteggio-worktree-test--git top "rev-parse" "HEAD")))
                     (pcase (ponteggio-worktree-make (expand-file-name in top) name)
                       (`(err ,why) (and (stringp why) (not (string-blank-p why))
                                         (not (ponteggio-worktree-test--good-p name))))
                       (`(ok ,folder)
                        (let ((root (substring folder 0 (- (length folder) (length in)))))
                          (and (ponteggio-worktree-test--good-p name)
                               (equal root (concat (directory-file-name top) ".ponteggio/" name "/"))
                               (file-directory-p folder)
                               (equal (ponteggio-worktree-test--git root "status" "--porcelain") "")
                               (equal (ponteggio-worktree-test--git root "rev-parse" "HEAD") commit)
                               (equal (ponteggio-worktree-test--git root "symbolic-ref" "--short" "HEAD")
                                      (concat name "\n"))
                               (null (assoc "build/o" (ponteggio-worktree-test--files root)))))))))))))

(sinopia-law-ert
 (sinopia-law 'worktree-is-whole-or-not-there
              "If it cannot be made, or nobody can work in it, nothing of it is left."
              (list (ponteggio-worktree-test--gen-states) (ponteggio-worktree-test--gen-name)
                    ;; new/ is not in the commit; and a garzone can fail to open.
                    (sinopia-gen-element '("" "new/")) (sinopia-gen-element '(nil t)))
              (lambda (states name in fails)
                (ponteggio-worktree-test--in-a-repository
                 states
                 (lambda (top)
                   (make-directory (expand-file-name in top) t)
                   (let* ((before (ponteggio-worktree-test--there top))
                          (made (condition-case nil
                                    (progn
                                      (ponteggio-worktree-with (expand-file-name in top) name
                                                               (lambda (_) (when fails (user-error "No"))))
                                      t)
                                  (user-error nil)))
                          (can (and (ponteggio-worktree-test--good-p name) (equal in "") (not fails))))
                     (and (equal made can)
                          (or can (equal (ponteggio-worktree-test--there top) before)))))))))

(sinopia-law-ert
 (sinopia-law 'worktree-name-is-free
              "The name that is proposed is of the agent, and nobody has it: the first there is."
              (list (sinopia-gen-element '(claude qwen))
                    (sinopia-gen-list
                     (sinopia-gen-map (pcase-lambda (`(,agent ,n)) (format "%s-%d" agent n))
                                      (sinopia-gen-tuple (list (sinopia-gen-element '(claude qwen))
                                                               (sinopia-gen-nat))))))
              (lambda (agent taken)
                (let* ((name (ponteggio-worktree-name agent taken))
                       (n (string-to-number (string-remove-prefix (format "%s-" agent) name))))
                  (and (equal name (format "%s-%d" agent n))
                       (>= n 1)
                       (not (member name taken))
                       (seq-every-p (lambda (k) (member (format "%s-%d" agent k) taken))
                                    (number-sequence 1 (1- n))))))))

(ert-deftest ponteggio-worktree-opens-a-garzone-there ()
  "The command makes it, and a garzone works in it: it has the name of the work, and one is on it.
Out of git there is none, and it is said."
  (ponteggio-worktree-test--in-a-repository
   '((edit) (untracked))
   (lambda (top)
     (let ((ponteggio-agents
            (list (cons 'quiet (ponteggio-agent '("true") #'ponteggio-agent-plain-launch nil))))
           (ponteggio-garzone-agent 'quiet)
           (ponteggio-garzone-terminal #'ignore)
           (said nil))
       (cl-letf (((symbol-function 'message)
                  (lambda (format &rest args) (setq said (and format (apply #'format format args))))))
         (save-window-excursion
           (unwind-protect
               (progn
                 (ponteggio-worktree-garzone top "pdf")
                 (should (equal (buffer-name (window-buffer)) "pdf"))
                 (should (equal (cddr (buffer-local-value 'ponteggio-buffer-what (window-buffer)))
                                (list 'quiet top '(terminal)
                                      (concat (directory-file-name top) ".ponteggio/pdf/"))))
                 (should (string-search "2 files" said)))
             (when (get-buffer "pdf") (kill-buffer "pdf")))
           (let ((out (file-name-as-directory (make-temp-file "nogit" t))))
             (should-error (ponteggio-worktree-garzone out "pdf") :type 'user-error)
             (delete-directory out))))))))

(provide 'ponteggio-worktree-test)
;;; ponteggio-worktree-test.el ends here
