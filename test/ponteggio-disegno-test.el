;;; ponteggio-disegno-test.el --- The design and the laws keep together  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Alvise Vitturi
;; SPDX-License-Identifier: LGPL-3.0-or-later

;;; Commentary:
;; docs/design.org names the laws, and the code answers to them.  This reads the design, and
;; docs/passi.org, which says how far the code is, and holds them to what there is:
;;
;; - a law of the design, a row of a table or a heading with its claims, is a test of its name, or
;;   one for each claim, or it has a row in passi.org, and not both;
;; - a row that says a law holds, or has examples, names the tests that say so, and they are;
;; - the words of past versions are in as many names of lisp/ as passi.org says.
;;
;; Reading is of text, and what does not hold is a list of problems, a value: so the guard has
;; a law of its own, on designs that are generated and broken in one way.
;; The names of the other tests are looked for when it runs: it can be loaded before them.

;;; Code:

(require 'ert)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)

(defconst ponteggio-disegno--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The repository: this file is in its test/.")

(defun ponteggio-disegno--file (name)
  "The text of the file NAME of the repository."
  (with-temp-buffer
    (insert-file-contents (expand-file-name name ponteggio-disegno--root))
    (buffer-string)))

;;;; Reading

(defun ponteggio-disegno-rows (text heading)
  "The rows of the tables under HEADING, of the first level, in TEXT, an Org file.
Each is the list of its cells.  Only the rows whose first cell is a name in
=, as =this=, and the cell is the name: the others are the heads."
  (let* ((lines (split-string text "\n"))
         (under (cdr (member (concat "* " heading) lines)))
         (section (seq-take-while (lambda (line) (not (string-prefix-p "* " line))) under)))
    (seq-keep (lambda (line)
                (pcase (and (string-prefix-p "|" line)
                            (seq-map #'string-trim (split-string (string-trim line "|" "|") "|")))
                  (`(,(rx bos "=" (let name (+ (not (any "= ")))) "=" eos) . ,rest)
                   (cons name rest))))
              section)))

(defun ponteggio-disegno-headings (text)
  "The names that are a heading of the third level in TEXT, as *** =this=."
  (seq-keep (lambda (line)
              (pcase line ((rx bos "*** =" (let name (+ (not (any "= ")))) "=" eos) name)))
            (split-string text "\n")))

(defun ponteggio-disegno-laws (design)
  "The names of the laws of DESIGN, the text of design.org.
A law is a row of a table, or a heading with its claims under it."
  (append (seq-map #'car (ponteggio-disegno-rows design "Le leggi"))
          (ponteggio-disegno-headings design)))

(defun ponteggio-disegno-steps (passi)
  "The laws PASSI, the text of passi.org, says are not there: (NAME STATE TESTS).
TESTS are the names of tests its row has."
  (seq-map (pcase-lambda (`(,name ,state ,why . ,_))
             (list name state
                   (seq-filter (lambda (word) (string-prefix-p "ponteggio-" word))
                               (split-string why "[=, ]+" t))))
           (ponteggio-disegno-rows passi "Le leggi")))

;;;; What does not hold

(defun ponteggio-disegno-problems (laws steps testp)
  "What does not hold among LAWS, STEPS and the tests there are: each (KIND NAME).
LAWS and STEPS are as `ponteggio-disegno-laws' and `ponteggio-disegno-steps'
give them, and TESTP says whether a name is that of a test."
  (append
   (seq-map (lambda (name) (list 'twice name))
            (seq-uniq (seq-filter (lambda (name) (> (seq-count (lambda (n) (equal n name)) laws) 1))
                                  laws)))
   (seq-keep (lambda (name)
               (and (not (funcall testp name)) (not (assoc name steps)) (list 'nowhere name)))
             (seq-uniq laws))
   (seq-mapcat
    (pcase-lambda (`(,name ,state ,tests))
      (seq-keep (pcase-lambda (`(,kind . ,found)) (and found (list kind name)))
                (list (cons 'unknown (not (member name laws)))
                      (cons 'arrived (funcall testp name))
                      (cons 'state (not (member state '("verde" "esempi" "rossa" "manca"))))
                      (cons 'untested (and (member state '("verde" "esempi"))
                                           (not (and tests (seq-every-p testp tests))))))))
    steps)))

(defun ponteggio-disegno-text (problem)
  "PROBLEM in words, with what to do."
  (pcase-let ((`(,kind ,name . ,more) problem))
    (format (pcase-exhaustive kind
              ('twice "%s: design.org names it twice")
              ('nowhere "%s: design.org names it, and it is no test: write it, or say so in passi.org")
              ('unknown "%s: passi.org has a row for it, and design.org does not name it")
              ('arrived "%s: it is a test now: take its row away from passi.org")
              ('state "%s: its state in passi.org is none of verde, esempi, rossa, manca")
              ('untested "%s: passi.org says it is tested, and not by which test, or by one that is not there")
              ('more (format "%%s: it is in %d names of lisp/, and passi.org says %d: a new name does not use it"
                             (car more) (cadr more)))
              ('fewer (format "%%s: it is in %d names of lisp/, and passi.org says %d: write the new number"
                              (car more) (cadr more))))
            name)))

(defun ponteggio-disegno--hold (problems)
  "Fail, saying PROBLEMS in words, if there is any."
  (when problems
    (ert-fail (concat "\n" (mapconcat #'ponteggio-disegno-text problems "\n")))))

;;;; The words that go

(defun ponteggio-disegno-names (code)
  "The names of Ponteggio in CODE, each once, as ponteggio-words-with-dashes."
  (let ((case-fold-search t))
    (named-let next ((at 0) (names nil))
      (if (string-match "ponteggio[-_a-z0-9]*" code at)
          (let ((end (match-end 0)))
            (next end (cons (string-replace "_" "-" (downcase (match-string 0 code))) names)))
        (seq-uniq names)))))

(defun ponteggio-disegno-uses (word names)
  "How many of NAMES have WORD among their words, or its plural in s."
  (seq-count (lambda (name) (seq-intersection (list word (concat word "s")) (split-string name "-")))
             names))

(defun ponteggio-disegno-word-problems (words names)
  "What does not hold of WORDS, each (WORD . COUNT), in NAMES."
  (seq-keep (pcase-lambda (`(,word . ,said))
              (let ((uses (ponteggio-disegno-uses word names)))
                (cond ((> uses said) (list 'more word uses said))
                      ((< uses said) (list 'fewer word uses said)))))
            words))

;;;; The guard

(ert-deftest ponteggio-disegno-laws-are-tests-or-steps ()
  "Every law design.org names is a test, or passi.org says what is missing."
  (let ((laws (ponteggio-disegno-laws (ponteggio-disegno--file "docs/design.org"))))
    ;; That something is read: a heading that changes would make this pass, and see nothing.
    (should laws)
    (ponteggio-disegno--hold
     (ponteggio-disegno-problems
      laws
      (ponteggio-disegno-steps (ponteggio-disegno--file "docs/passi.org"))
      ;; A law with more claims is a test for each, NAME/CLAIM.
      (lambda (name)
        (or (ert-test-boundp (intern name))
            (seq-some (lambda (test) (string-prefix-p (concat name "/") (symbol-name (ert-test-name test))))
                      (ert-select-tests t t))))))))

(ert-deftest ponteggio-disegno-words-that-go-do-not-come-back ()
  "The words of past versions are in as many names as passi.org says."
  (let ((words (seq-map (pcase-lambda (`(,word ,count . ,_)) (cons word (string-to-number count)))
                        (ponteggio-disegno-rows (ponteggio-disegno--file "docs/passi.org")
                                                "Le parole che escono")))
        (files (directory-files (expand-file-name "lisp" ponteggio-disegno--root) nil "\\.el\\'")))
    (should words)
    (ponteggio-disegno--hold
     (ponteggio-disegno-word-problems
      words
      (ponteggio-disegno-names
       (mapconcat (lambda (file) (ponteggio-disegno--file (concat "lisp/" file))) files "\n"))))))

;;;; The law of the guard

(defun ponteggio-disegno-test--design (laws)
  "A design that names LAWS, in a table and in headings, as design.org does."
  (concat "* Le parole\n| =no-law= | x |\n* Le leggi\n** Uno\n| Legge | Che cosa dice |\n|---+---|\n"
          (mapconcat (lambda (law) (format "| =%s=  | dice =altro= |\n" law)) (seq-take laws 2) "")
          "\n** Due\n\n"
          (mapconcat (lambda (law) (format "*** =%s=\nDice =altro=.\n" law)) (seq-drop laws 2) "")
          "* I limiti\n| =no-law-either= | x |\n"))

(defun ponteggio-disegno-test--passi (steps)
  "The text of a passi.org that says STEPS."
  (concat "* Le leggi\n\n| Legge | Oggi | Nome | Passo |\n|---+---+---+---|\n"
          (mapconcat (pcase-lambda (`(,name ,state ,tests))
                       (format "| =%s= | %s | %s | 4 |\n" name state
                               (mapconcat (lambda (test) (format "=%s=" test)) tests ", ")))
                     steps "")
          "* I file\n| =x= | y | z |\n"))

(defun ponteggio-disegno-test--whole (places)
  "A design that holds, (LAWS STEPS TESTS), with a law for each of PLACES.
A place is where a law is: a test, or a row of passi.org in that state."
  (let ((named (seq-map-indexed (lambda (place k) (list place (format "law-%d" k)
                                                        (format "ponteggio-old-%d" k)))
                                places)))
    (list (seq-map #'cadr named)
          (seq-keep (pcase-lambda (`(,place ,law ,old))
                      (pcase place
                        ('test nil)
                        ((or "verde" "esempi") (list law place (list old)))
                        (_ (list law place nil))))
                    named)
          (seq-keep (pcase-lambda (`(,place ,law ,old))
                      (pcase place ('test law) ((or "verde" "esempi") old)))
                    named))))

(defun ponteggio-disegno-test--gen ()
  "A generator of designs that hold: one law in each place, and some more."
  (let ((places '(test "verde" "esempi" "rossa" "manca")))
    (sinopia-gen-map (lambda (more) (ponteggio-disegno-test--whole (append places more)))
                     (sinopia-gen-list (sinopia-gen-element places)))))

(defun ponteggio-disegno-test--break (whole how)
  "WHOLE, broken as HOW says, which is the kind of the problem it has then."
  (pcase-let ((`(,laws ,steps ,tests) whole))
    (pcase-exhaustive how
      ('nowhere (list laws steps (remove "law-0" tests)))
      ('forgotten (list laws (seq-remove (lambda (step) (equal (car step) "law-4")) steps) tests))
      ('twice (list (append laws (list "law-0")) steps tests))
      ('unknown (list laws (cons '("law-x" "manca" nil) steps) tests))
      ('arrived (list laws steps (cons "law-3" tests)))
      ('state (list laws (seq-map (pcase-lambda (`(,name ,state ,old))
                                    (list name (if (equal name "law-3") "quasi" state) old))
                                  steps)
                    tests))
      ('untested (list laws steps (remove "ponteggio-old-1" tests))))))

(defun ponteggio-disegno-test--problems (whole)
  "The problems of WHOLE, written as the two files and read again."
  (pcase-let ((`(,laws ,steps ,tests) whole))
    (ponteggio-disegno-problems (ponteggio-disegno-laws (ponteggio-disegno-test--design laws))
                                (ponteggio-disegno-steps (ponteggio-disegno-test--passi steps))
                                (lambda (name) (member name tests)))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-disegno-one-break-one-problem
              "A design that holds has no problem; broken in one way it has one, of that kind, said by name."
              (list (ponteggio-disegno-test--gen)
                    (sinopia-gen-element '(nowhere forgotten twice unknown arrived state untested)))
              (lambda (whole how)
                (and (null (ponteggio-disegno-test--problems whole))
                     (pcase (ponteggio-disegno-test--problems (ponteggio-disegno-test--break whole how))
                       (`((,kind ,name))
                        (and (eq kind (if (eq how 'forgotten) 'nowhere how))
                             (string-search name (ponteggio-disegno-text (list kind name)))
                             t)))))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-disegno-a-name-more-is-seen
              "With the counts there are nothing is said; a name more, or less, of a word that goes is."
              (list (sinopia-gen-list (sinopia-gen-element '("a" "space-of" "snapshot-spaces" "spaced"
                                                             "PACE" "SPACE" "in-space" "b--space"))))
              (lambda (ends)
                (let* ((read (lambda (ends)
                               (ponteggio-disegno-names
                                (mapconcat (lambda (end) (format "(ponteggio-%s x)" end)) ends "\n"))))
                       (names (funcall read ends))
                       (words (list (cons "space" (ponteggio-disegno-uses "space" names)))))
                  (and (null (ponteggio-disegno-word-problems words names))
                       ;; The same names again are no more names.
                       (null (ponteggio-disegno-word-problems words (funcall read (append ends ends))))
                       (equal (seq-map #'car (ponteggio-disegno-word-problems
                                              words (funcall read (cons "new-space" ends))))
                              '(more))
                       (equal (seq-map #'car (ponteggio-disegno-word-problems
                                              (list (cons "space" (1+ (cdar words)))) names))
                              '(fewer)))))))

(provide 'ponteggio-disegno-test)
;;; ponteggio-disegno-test.el ends here
