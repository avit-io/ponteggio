;;; ponteggio-test.el --- The laws of Ponteggio, as tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws of arranging and of the layouts are checked on values, without a frame.  The laws
;; of the effect want a frame that can be split: `ponteggio-test--frame' gives the one of the
;; batch a size, and on a frame that is too small those tests are skipped, not passed.
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l ../sinopia/tools/good-parts.el \
;;     -l test/ponteggio-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'ponteggio)

(defconst ponteggio-test--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The repository: this file is in its test/.")

;;;; Tiles and layouts: values

(ert-deftest ponteggio-tile-is-a-list-and-refuses-what-is-not-one ()
  (should (equal (ponteggio-tile "a" 80) '(tile "a" 80)))
  (should-error (ponteggio-tile "a" 0) :type 'wrong-type-argument)
  (should-error (ponteggio-tile 'a 80) :type 'wrong-type-argument))

;; The card of the layouts: its laws are not written, they are asked for.
(seq-do #'sinopia-law-ert (sinopia-card-laws ponteggio-layout))

(defconst ponteggio-test--wall
  '(row ((leaf "a" 100 50)
         (stack ((leaf "b" 60 20) (leaf "c" 60 30)))))
  "A layout of 160 by 50: a tile, and two one over the other.")

(ert-deftest ponteggio-layout-examples ()
  (should (equal (ponteggio-layout-size ponteggio-test--wall) '(160 50)))
  (should (equal (ponteggio-layout-leaves ponteggio-test--wall) '("a" "b" "c")))
  (should (equal (ponteggio-layout-denote ponteggio-test--wall)
                 '(("a" 0 0 100 50) ("b" 100 0 160 20) ("c" 100 20 160 50))))
  (should (equal (ponteggio-layout-denote '(leaf "a" 10 4) 3 1) '(("a" 3 1 13 5)))))

(ert-deftest ponteggio-layout-sound-is-the-form-of-window-tree ()
  (should (ponteggio-layout-sound-p ponteggio-test--wall))
  (should (ponteggio-layout-sound-p '(leaf "a" 1 1)))
  ;; No cells, one child, a row in a row, children of different heights, something else.
  (should-not (ponteggio-layout-sound-p '(leaf "a" 0 4)))
  (should-not (ponteggio-layout-sound-p '(row ((leaf "a" 10 4)))))
  (should-not (ponteggio-layout-sound-p
               '(row ((leaf "a" 10 4) (row ((leaf "b" 10 4) (leaf "c" 10 4)))))))
  (should-not (ponteggio-layout-sound-p '(row ((leaf "a" 10 4) (leaf "b" 10 5)))))
  (should-not (ponteggio-layout-sound-p '(stack ((leaf "a" 10 4) (leaf "b" 11 4)))))
  (should-not (ponteggio-layout-sound-p nil))
  (should-not (ponteggio-layout-sound-p '(leaf "a" 10))))

(defun ponteggio-test--gen-wall ()
  "A generator of sound layouts, of sizes a frame may have."
  (sinopia-gen-bind
   (sinopia-gen-tuple (list (sinopia-gen-nat) (sinopia-gen-nat)))
   (pcase-lambda (`(,columns ,rows))
     (ponteggio-gen-layout (+ 10 (* 9 columns)) (+ 4 (* 3 rows))))))

(defun ponteggio-test--apart-p (one other)
  "Whether the places ONE and OTHER, each (NAME LEFT TOP RIGHT BOTTOM), share no cell."
  (pcase-let ((`(,_ ,left1 ,top1 ,right1 ,bottom1) one)
              (`(,_ ,left2 ,top2 ,right2 ,bottom2) other))
    (or (<= right1 left2) (<= right2 left1) (<= bottom1 top2) (<= bottom2 top1))))

(defconst ponteggio-test-layout-laws
  (list
   (sinopia-law 'ponteggio-gen-layout-is-sound
                "What the generator of layouts gives is sound, and its leaves have their own names."
                (list (ponteggio-test--gen-wall))
                (lambda (layout)
                  (and (ponteggio-layout-sound-p layout)
                       (equal (ponteggio-layout-leaves layout)
                              (seq-uniq (ponteggio-layout-leaves layout))))))
   (sinopia-law 'ponteggio-layout-denote-tiles-the-frame
                "The places of the leaves are in the layout, share no cell, and leave none out."
                (list (ponteggio-test--gen-wall))
                (lambda (layout)
                  (pcase-let ((`(,columns ,rows) (ponteggio-layout-size layout))
                              (places (ponteggio-layout-denote layout)))
                    (and (equal (seq-map #'car places) (ponteggio-layout-leaves layout))
                         (seq-every-p (pcase-lambda (`(,_ ,left ,top ,right ,bottom))
                                        (and (<= 0 left) (< left right) (<= right columns)
                                             (<= 0 top) (< top bottom) (<= bottom rows)))
                                      places)
                         (= (* columns rows)
                            (apply #'+ (seq-map (pcase-lambda (`(,_ ,left ,top ,right ,bottom))
                                                  (* (- right left) (- bottom top)))
                                                places)))
                         (seq-every-p (lambda (one)
                                        (seq-every-p (lambda (other)
                                                       (or (eq one other)
                                                           (ponteggio-test--apart-p one other)))
                                                     places))
                                      places))))))
  "The laws of the layouts: of their generator, and of what they mean.")

(seq-do #'sinopia-law-ert ponteggio-test-layout-laws)

;;;; Arranging: a size and tiles in, a layout and a reserve out

(defun ponteggio-test--widths (layout)
  "The columns of the leaves of LAYOUT, in their order; none if LAYOUT is nil."
  (and layout
       (seq-map (pcase-lambda (`(,_ ,left ,_ ,right ,_)) (- right left))
                (ponteggio-layout-denote layout))))

(defun ponteggio-test--needs (tiles)
  "The columns that TILES need, in their order."
  (seq-map (pcase-lambda (`(tile ,_ ,needs)) needs) tiles))

(defconst ponteggio-test-arrange-laws
  (list
   (sinopia-law 'ponteggio-arrange-keeps-the-order
                "The leaves and then the reserve are the tiles, in their order."
                (list (ponteggio-gen-size) (ponteggio-gen-tiles))
                (lambda (size tiles)
                  (pcase-let ((`(,layout . ,reserve) (ponteggio-pontata-arrange size tiles)))
                    (and (equal reserve (last tiles (length reserve)))
                         (equal (append (and layout (ponteggio-layout-leaves layout))
                                        (seq-map #'cadr reserve))
                                (seq-map #'cadr tiles))))))
   (sinopia-law 'ponteggio-arrange-fills-the-frame
                "With tiles the layout is sound and of the size of the frame; without, there is none."
                (list (ponteggio-gen-size) (ponteggio-gen-tiles))
                (lambda (size tiles)
                  (pcase-let ((`(,layout . ,reserve) (ponteggio-pontata-arrange size tiles)))
                    (if tiles
                        (and (ponteggio-layout-sound-p layout)
                             (equal (ponteggio-layout-size layout) size))
                      (and (null layout) (null reserve))))))
   (sinopia-law 'ponteggio-arrange-gives-each-its-columns
                "Tiles side by side each have the columns they need."
                (list (ponteggio-gen-size) (ponteggio-gen-tiles))
                (lambda (size tiles)
                  (let ((widths (ponteggio-test--widths (car (ponteggio-pontata-arrange size tiles)))))
                    (or (null (cdr widths))
                        (seq-every-p #'identity
                                     (seq-mapn #'>= widths (ponteggio-test--needs tiles)))))))
   (sinopia-law 'ponteggio-arrange-shares-what-is-left
                "What is left over is shared: no tile has two columns more of it than another."
                (list (ponteggio-gen-size) (ponteggio-gen-tiles))
                (lambda (size tiles)
                  (let* ((widths (ponteggio-test--widths (car (ponteggio-pontata-arrange size tiles))))
                         (spare (seq-mapn #'- widths (ponteggio-test--needs tiles))))
                    (or (null (cdr widths))
                        (<= (- (seq-max spare) (seq-min spare)) 1)))))
   (sinopia-law 'ponteggio-arrange-hides-only-what-does-not-fit
                "The first tile of the reserve would not fit beside the ones shown."
                (list (ponteggio-gen-size) (ponteggio-gen-tiles))
                (lambda (size tiles)
                  (pcase-let* ((`(,_ . ,reserve) (ponteggio-pontata-arrange size tiles))
                               (shown (butlast tiles (length reserve))))
                    (or (null reserve)
                        (> (apply #'+ (ponteggio-test--needs (append shown (list (car reserve)))))
                           (car size))))))
   (sinopia-law 'ponteggio-arrange-shows-no-less-in-a-wider-frame
                "A wider frame does not hide a tile that a narrower one showed."
                (list (ponteggio-gen-size) (sinopia-gen-nat) (ponteggio-gen-tiles))
                (pcase-lambda (`(,columns ,rows) more tiles)
                  (>= (length (cdr (ponteggio-pontata-arrange (list columns rows) tiles)))
                      (length (cdr (ponteggio-pontata-arrange (list (+ columns (* 7 more)) rows)
                                                              tiles)))))))
  "The laws of `ponteggio-pontata-arrange'.")

(seq-do #'sinopia-law-ert ponteggio-test-arrange-laws)

(ert-deftest ponteggio-arrange-examples ()
  (let ((tiles (list (ponteggio-tile "a" 80) (ponteggio-tile "b" 80) (ponteggio-tile "c" 80))))
    ;; Two fit in 200 columns, and share the 40 that are left; the third waits.
    (should (equal (ponteggio-pontata-arrange '(200 50) tiles)
                   '((row ((leaf "a" 100 50) (leaf "b" 100 50))) (tile "c" 80))))
    ;; An odd column goes to the first.
    (should (equal (ponteggio-pontata-arrange '(161 50) tiles)
                   '((row ((leaf "a" 81 50) (leaf "b" 80 50))) (tile "c" 80))))
    ;; A tile alone has the frame, also one that is too narrow for it.
    (should (equal (ponteggio-pontata-arrange '(60 20) tiles)
                   '((leaf "a" 60 20) (tile "b" 80) (tile "c" 80))))
    (should (equal (ponteggio-pontata-arrange '(240 50) tiles)
                   '((row ((leaf "a" 80 50) (leaf "b" 80 50) (leaf "c" 80 50))))))
    (should (equal (ponteggio-pontata-arrange '(200 50) nil) '(nil)))))

;;;; Plans and the line: on a snapshot that no frame gave

(defconst ponteggio-test--snapshot
  (ponteggio-snapshot :size '(200 50)
                      :layout '(row ((leaf "a" 100 50) (leaf "b" 100 50)))
                      :tiles '((tile "a" 80) (tile "b" 80) (tile "c" 80))
                      :selected "b")
  "Two tiles shown and one in reserve; one is on the second.")

(ert-deftest ponteggio-plans-give-the-tiles-and-where-to-be ()
  (should (equal (ponteggio-pontata-keep ponteggio-test--snapshot)
                 '(((tile "a" 80) (tile "b" 80) (tile "c" 80)) . "b")))
  (should (equal (funcall (ponteggio-pontata-first "c") ponteggio-test--snapshot)
                 '(((tile "c" 80) (tile "a" 80) (tile "b" 80)) . "c")))
  (should (equal (funcall (ponteggio-pontata-last "a") ponteggio-test--snapshot)
                 '(((tile "b" 80) (tile "c" 80) (tile "a" 80)) . "b")))
  ;; What is not a tile changes no order.
  (should (equal (car (funcall (ponteggio-pontata-first "z") ponteggio-test--snapshot))
                 (ponteggio-snapshot-tiles ponteggio-test--snapshot))))

(ert-deftest ponteggio-line-says-what-one-sees-and-what-waits ()
  (should (equal (ponteggio-snapshot-shown ponteggio-test--snapshot) '((tile "a" 80) (tile "b" 80))))
  (should (equal (ponteggio-snapshot-reserve ponteggio-test--snapshot) '((tile "c" 80))))
  (should (equal (ponteggio-pontata-line ponteggio-test--snapshot) "[a | b] c"))
  (should (equal (ponteggio-pontata-line
                  (ponteggio-snapshot :layout '(leaf "a" 200 50)
                                      :tiles '((tile "a" 80) (tile "b" 80) (tile "c" 80))))
                 "[a] b, c"))
  (should (equal (ponteggio-pontata-line
                  (ponteggio-snapshot :layout '(leaf "a" 200 50) :tiles '((tile "a" 80))))
                 "[a]"))
  (should (equal (ponteggio-pontata-line
                  (ponteggio-snapshot :layout '(leaf "*scratch*" 200 50) :tiles nil))
                 "")))

;;;; The effect: the windows of a frame

(defconst ponteggio-test--frame-size '(160 48)
  "The size the tests ask of the frame of a batch: columns and lines.")

(defun ponteggio-test--frame ()
  "Say whether the frame can be split, after giving the one of a batch a size.
In a batch the frame is of a few cells, and takes the size it is asked.  A
frame someone is looking at is left as it is; if it is too small, the tests of
the effect are skipped."
  (when noninteractive
    (apply #'set-frame-size (selected-frame) ponteggio-test--frame-size))
  (pcase-let ((`(,columns ,rows) (ponteggio-snapshot-size (ponteggio-pontata-read))))
    (and (>= columns 80) (>= rows 24))))

(defun ponteggio-test--on-frame (names thunk)
  "Call THUNK on a frame of one window, with a buffer for each of NAMES.
The windows are put back as they were, and the buffers are killed."
  (let ((before (current-window-configuration))
        (buffers (seq-map #'get-buffer-create names)))
    (unwind-protect
        (progn (delete-other-windows)
               (funcall thunk))
      (set-window-configuration before)
      (seq-do #'kill-buffer buffers))))

(defun ponteggio-test--places ()
  "Where the windows of the frame are, as `ponteggio-layout-denote' says it.
The places are counted from the first cell of the windows, not of the frame."
  (pcase-let ((`(,left0 ,top0 . ,_) (window-edges (frame-root-window))))
    (seq-map (lambda (window)
               (pcase-let ((`(,left ,top ,right ,bottom) (window-edges window)))
                 (list (buffer-name (window-buffer window))
                       (- left left0) (- top top0) (- right left0) (- bottom top0))))
             (window-list nil 'no-minibuffer (frame-first-window)))))

(defun ponteggio-test--gen-on-frame ()
  "A generator of sound layouts of the size of the frame."
  (apply #'ponteggio-gen-layout (ponteggio-snapshot-size (ponteggio-pontata-read))))

(ert-deftest ponteggio-apply-is-faithful ()
  "The windows are where the layout means, and read again they are the layout.
For the layouts of the generator, of the size of the frame."
  (skip-unless (ponteggio-test--frame))
  (let ((law (sinopia-law
              'ponteggio-apply-is-faithful
              "The windows are where the layout means, and read again they are the layout."
              (list (ponteggio-test--gen-on-frame))
              (lambda (layout)
                (ponteggio-test--on-frame
                 (ponteggio-layout-leaves layout)
                 (lambda ()
                   (ponteggio-pontata-apply layout)
                   (and (equal (ponteggio-snapshot-layout (ponteggio-pontata-read)) layout)
                        (equal (ponteggio-test--places) (ponteggio-layout-denote layout)))))))))
    (should (equal (sinopia-law-check law) nil))))

(ert-deftest ponteggio-apply-is-on-the-leaf-it-is-told ()
  (skip-unless (ponteggio-test--frame))
  (pcase-let ((`(,columns ,rows) (ponteggio-snapshot-size (ponteggio-pontata-read))))
    (let ((layout (ponteggio-layout-row (list (ponteggio-layout-leaf "p-a" 60 rows)
                                              (ponteggio-layout-leaf "p-b" (- columns 60) rows)))))
      (ponteggio-test--on-frame
       '("p-a" "p-b")
       (lambda ()
         (ponteggio-pontata-apply layout "p-b")
         (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) "p-b"))
         ;; Without a name, or with one that no leaf has, one is on the first.
         (ponteggio-pontata-apply layout "p-z")
         (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) "p-a")))))))

(ert-deftest ponteggio-apply-is-all-or-nothing ()
  "A layout that cannot be shown changes nothing, also when it fails halfway."
  (skip-unless (ponteggio-test--frame))
  (pcase-let ((`(,columns ,rows) (ponteggio-snapshot-size (ponteggio-pontata-read))))
    (ponteggio-test--on-frame
     '("p-a" "p-b")
     (lambda ()
       (ponteggio-pontata-apply (ponteggio-layout-row
                                 (list (ponteggio-layout-leaf "p-a" 60 rows)
                                       (ponteggio-layout-leaf "p-b" (- columns 60) rows))))
       (let ((before (ponteggio-pontata-read)))
         ;; Not of the size of the frame; a leaf that names no buffer; not a layout.
         (seq-do (lambda (layout)
                   (should (equal (should-error (ponteggio-pontata-apply layout)
                                                :type 'wrong-type-argument)
                                  (list 'wrong-type-argument 'ponteggio-layout layout)))
                   (should (equal (ponteggio-pontata-read) before)))
                 (list (ponteggio-layout-leaf "p-a" (1+ columns) rows)
                       (ponteggio-layout-leaf "p-nobody" columns rows)
                       '(row ((leaf "p-a" 10 4)))))
         ;; Sound and of the size, but Emacs has no window of one column: it fails while
         ;; splitting, and the windows are put back.
         (should-error (ponteggio-pontata-apply
                        (ponteggio-layout-row (list (ponteggio-layout-leaf "p-b" (1- columns) rows)
                                                    (ponteggio-layout-leaf "p-a" 1 rows)))))
         (should (equal (ponteggio-pontata-read) before)))))))

(ert-deftest ponteggio-commands-move-tiles-between-the-frame-and-the-reserve ()
  "Three tiles where two fit: the commands, one after the other, on the frame."
  (skip-unless (ponteggio-test--frame))
  (pcase-let* ((`(,columns ,_) (ponteggio-snapshot-size (ponteggio-pontata-read)))
               (needs (/ (* 2 columns) 5))
               (shown (lambda () (seq-map #'cadr (ponteggio-snapshot-shown (ponteggio-pontata-read)))))
               (reserve (lambda () (seq-map #'cadr (ponteggio-snapshot-reserve (ponteggio-pontata-read)))))
               (on (lambda () (ponteggio-snapshot-selected (ponteggio-pontata-read)))))
    (ponteggio-test--on-frame
     '("p-a" "p-b" "p-c")
     (lambda ()
       ;; Each new tile is first, and one is on it; the third sends the oldest to the reserve.
       (seq-do (lambda (name) (with-current-buffer name (ponteggio-add needs))) '("p-a" "p-b" "p-c"))
       (should (equal (funcall shown) '("p-c" "p-b")))
       (should (equal (funcall reserve) '("p-a")))
       (should (equal (funcall on) "p-c"))
       (should (equal (ponteggio-pontata-line (ponteggio-pontata-read)) "[p-c | p-b] p-a"))
       ;; From the reserve to the first place.
       (ponteggio-show "p-a")
       (should (equal (funcall shown) '("p-a" "p-c")))
       (should (equal (funcall reserve) '("p-b")))
       (should (equal (funcall on) "p-a"))
       ;; The one one is on goes last, and one is on the first that is left.
       (ponteggio-back)
       (should (equal (funcall shown) '("p-c" "p-b")))
       (should (equal (funcall on) "p-c"))
       (should (equal (funcall reserve) '("p-a")))
       ;; Windows split by hand are read like the others, and arranged again: the tile that
       ;; lost its window is before the one that was put behind.
       (delete-other-windows)
       (split-window nil nil 'below)
       (should (equal (car (ponteggio-snapshot-layout (ponteggio-pontata-read))) 'stack))
       (should (equal (funcall reserve) '("p-b" "p-a")))
       (ponteggio-arrange)
       (should (equal (car (ponteggio-snapshot-layout (ponteggio-pontata-read))) 'row))
       (should (equal (funcall shown) '("p-c" "p-b")))
       (should (equal (funcall reserve) '("p-a")))
       ;; A buffer that is no longer a tile leaves its place to the next.
       (with-current-buffer "p-c" (ponteggio-remove))
       (should (equal (funcall shown) '("p-b" "p-a")))
       (should (equal (funcall reserve) nil))
       ;; Without tiles nothing is arranged, and it is said.
       (seq-do (lambda (name) (with-current-buffer name (ponteggio-remove))) '("p-a" "p-b"))
       (should (equal (ponteggio-pontata-line (ponteggio-pontata-read)) ""))
       (should-error (ponteggio-arrange) :type 'user-error)))))

(ert-deftest ponteggio-names-are-completed-in-their-order ()
  "What `ponteggio-show' asks with: the names as they are given, and as buffers."
  (let ((table (ponteggio--names-table '("web" "api" "docs"))))
    (should (equal (all-completions "" table) '("web" "api" "docs")))
    (should (equal (all-completions "a" table) '("api")))
    (should (equal (try-completion "do" table) "docs"))
    (should (equal (alist-get 'category (cdr (completion-metadata "" table nil))) 'buffer))
    (should (equal (funcall (alist-get 'display-sort-function (cdr (completion-metadata "" table nil)))
                            '("web" "api"))
                   '("web" "api")))))

(ert-deftest ponteggio-mode-is-a-line-in-the-mode-line-and-then-is-not ()
  (let ((before global-mode-string))
    (unwind-protect
        (progn
          (ponteggio-mode 1)
          (ponteggio-mode 1)
          (should (equal (seq-count (lambda (part) (equal part ponteggio--line)) global-mode-string)
                         1))
          (ponteggio-mode -1)
          (should-not (member ponteggio--line global-mode-string)))
      (ponteggio-mode -1)
      (setq global-mode-string before))))

(ert-deftest ponteggio-command-keeps-what-the-plan-gave ()
  "After a command the frame shows what arranging says, and the tiles read are the plan's.
For the tiles of the generator, each wide enough for a window.  The buffers are
made in one order and the plan gives the other, so that the order read is the
plan's and not the one the buffers happen to have."
  (skip-unless (ponteggio-test--frame))
  (let ((law (sinopia-law
              'ponteggio-command-keeps-what-the-plan-gave
              "After a command the tiles read are the ones the plan gave, in its order."
              (list (ponteggio-gen-tiles))
              (lambda (generated)
                (let ((tiles (seq-map (pcase-lambda (`(tile ,name ,needs))
                                        (ponteggio-tile name (+ window-min-width needs)))
                                      (reverse generated))))
                  (ponteggio-test--on-frame
                   (seq-map #'cadr generated)
                   (lambda ()
                     (seq-do (pcase-lambda (`(tile ,name ,needs))
                               (with-current-buffer name (setq-local ponteggio-tile-columns needs)))
                             tiles)
                     (let* ((size (ponteggio-snapshot-size (ponteggio-pontata-read)))
                            (layout (ponteggio-pontata-command (lambda (_) (cons tiles nil))))
                            (after (ponteggio-pontata-read)))
                       (or (null tiles)
                           (and (equal layout (car (ponteggio-pontata-arrange size tiles)))
                                (equal (ponteggio-snapshot-layout after) layout)
                                (equal (ponteggio-snapshot-tiles after) tiles)))))))))))
    (should (equal (sinopia-law-check law) nil))))

;;;; The good parts

(ert-deftest ponteggio-keeps-to-the-good-parts ()
  "Ponteggio is written in the subset of Emacs Lisp of Sinopia's tools/good-parts.el.
The check is Sinopia's, and is loaded from there: without it this is skipped."
  (skip-unless (fboundp 'sinopia-good-parts-check-file))
  (should (equal (seq-mapcat #'sinopia-good-parts-check-file
                             (directory-files (expand-file-name "lisp" ponteggio-test--root)
                                              t "\\.el\\'"))
                 nil)))

(provide 'ponteggio-test)
;;; ponteggio-test.el ends here
