;;; ponteggio-test.el --- The laws of Ponteggio, as tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; The laws of arranging, of the layouts, of the events and of the state are checked on values,
;; without a frame and without an agent.  The laws
;; of the effect want a frame that can be split: `ponteggio-test--frame' gives the one of the
;; batch a size, and on a frame that is too small those tests are skipped, not passed.
;;   emacs --batch -Q -L lisp -L ../sinopia/lisp -l ../sinopia/tools/good-parts.el \
;;     -l test/ponteggio-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'seq)
(require 'server)
(require 'sinopia-law)
(require 'sinopia-sum)
(require 'sinopia-codec)
(require 'ponteggio)

(defconst ponteggio-test--root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "The repository: this file is in its test/.")

;;;; Tiles and layouts: values

(ert-deftest ponteggio-tile-is-a-list-and-refuses-what-is-not-one ()
  (should (equal (ponteggio-tile "a" 80) '(tile "a" 80 (buffer))))
  (should (equal (ponteggio-tile "a" 80 (ponteggio-what-garzone 'claude "/work/api/"))
                 '(tile "a" 80 (garzone claude "/work/api/"))))
  (should-error (ponteggio-tile "a" 0) :type 'wrong-type-argument)
  (should-error (ponteggio-tile 'a 80) :type 'wrong-type-argument)
  (should-error (ponteggio-tile "a" 80 '(terminal)) :type 'wrong-type-argument))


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
  (seq-map (pcase-lambda (`(tile ,_ ,needs . ,_)) needs) tiles))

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
                   '((row ((leaf "a" 100 50) (leaf "b" 100 50))) (tile "c" 80 (buffer)))))
    ;; An odd column goes to the first.
    (should (equal (ponteggio-pontata-arrange '(161 50) tiles)
                   '((row ((leaf "a" 81 50) (leaf "b" 80 50))) (tile "c" 80 (buffer)))))
    ;; A tile alone has the frame, also one that is too narrow for it.
    (should (equal (ponteggio-pontata-arrange '(60 20) tiles)
                   '((leaf "a" 60 20) (tile "b" 80 (buffer)) (tile "c" 80 (buffer)))))
    (should (equal (ponteggio-pontata-arrange '(240 50) tiles)
                   '((row ((leaf "a" 80 50) (leaf "b" 80 50) (leaf "c" 80 50))))))
    (should (equal (ponteggio-pontata-arrange '(200 50) nil) '(nil)))))

;;;; Plans and the line: on a snapshot that no frame gave

(defconst ponteggio-test--snapshot
  (ponteggio-snapshot :size '(200 50)
                      :layout '(row ((leaf "a" 100 50) (leaf "b" 100 50)))
                      :tiles '((tile "a" 80 (buffer)) (tile "b" 80 (buffer)) (tile "c" 80 (buffer)))
                      :selected "b")
  "Two tiles shown and one in reserve; one is on the second.")

(ert-deftest ponteggio-keep-gives-the-tiles-and-where-to-be ()
  (should (equal (ponteggio-pontata-keep ponteggio-test--snapshot)
                 '(((tile "a" 80 (buffer)) (tile "b" 80 (buffer)) (tile "c" 80 (buffer))) . "b"))))

(ert-deftest ponteggio-keep-here-arranges-the-buffer-one-is-on-too ()
  "Where its window is, among the tiles; and as it is if it is a tile, or none are."
  (let ((ponteggio-columns 80)
        (file (lambda (layout) (ponteggio-snapshot :layout layout :selected "f"
                                                   :tiles '((tile "a" 80 (buffer)) (tile "b" 80 (buffer)))))))
    (should (equal (ponteggio-pontata-keep-here (funcall file '(row ((leaf "a" 100 50) (leaf "f" 100 50)))))
                   '(((tile "a" 80 (buffer)) (tile "f" 80 (buffer)) (tile "b" 80 (buffer))) . "f")))
    (should (equal (ponteggio-pontata-keep-here (funcall file '(leaf "f" 200 50)))
                   '(((tile "f" 80 (buffer)) (tile "a" 80 (buffer)) (tile "b" 80 (buffer))) . "f")))
    (should (equal (ponteggio-pontata-keep-here ponteggio-test--snapshot)
                   (ponteggio-pontata-keep ponteggio-test--snapshot)))
    (should (equal (ponteggio-pontata-keep-here (ponteggio-snapshot :layout '(leaf "f" 200 50) :selected "f"))
                   '(nil . "f")))))

(ert-deftest ponteggio-line-says-what-one-sees-and-what-waits ()
  (should (equal (ponteggio-snapshot-shown ponteggio-test--snapshot) '((tile "a" 80 (buffer)) (tile "b" 80 (buffer)))))
  (should (equal (ponteggio-snapshot-reserve ponteggio-test--snapshot) '((tile "c" 80 (buffer)))))
  (should (equal (ponteggio-pontata-line ponteggio-test--snapshot) "[a | b] c"))
  (should (equal (ponteggio-pontata-line
                  (ponteggio-snapshot :layout '(leaf "a" 200 50)
                                      :tiles '((tile "a" 80 (buffer)) (tile "b" 80 (buffer)) (tile "c" 80 (buffer)))))
                 "[a] b, c"))
  (should (equal (ponteggio-pontata-line
                  (ponteggio-snapshot :layout '(leaf "a" 200 50) :tiles '((tile "a" 80 (buffer)))))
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

(ert-deftest ponteggio-commands-leave-the-windows-to-emacs ()
  "Code on the left and a terminal on the right, split by hand: the commands keep it.
Only arranging, when one asks, puts the tiles side by side."
  (skip-unless (ponteggio-test--frame))
  (let ((windows (lambda () (seq-map (lambda (window) (buffer-name (window-buffer window)))
                                     (window-list nil 'no-minibuffer (frame-first-window))))))
    (ponteggio-test--on-frame
     '("p-a" "p-b" "p-c" "p-d")
     (lambda ()
       (switch-to-buffer "p-a")
       (set-window-buffer (split-window-right) "p-b")
       ;; Tiles are made, and no window changes; the one no window shows waits aside.
       (seq-do (lambda (name) (with-current-buffer name (ponteggio-add))) '("p-a" "p-b" "p-c"))
       (should (equal (funcall windows) '("p-a" "p-b")))
       (should (equal (ponteggio-pontata-line (ponteggio-pontata-read)) "[p-a | p-b] p-c"))
       ;; To a tile no window shows: here, as Emacs goes to a buffer.
       (ponteggio-show "p-c")
       (should (equal (funcall windows) '("p-c" "p-b")))
       (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) "p-c"))
       ;; To one a window shows: to that window, and the others stay.
       (ponteggio-show "p-b")
       (should (equal (funcall windows) '("p-c" "p-b")))
       (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) "p-b"))
       ;; A buffer that is no tile keeps its window, and one that is no longer one too.
       (set-window-buffer (frame-first-window) "p-d")
       (with-current-buffer "p-b" (ponteggio-remove))
       (should (equal (funcall windows) '("p-d" "p-b")))
       ;; Arranging is asked: the buffer one is on, no tile, and the tiles side by side,
       ;; the last one went to first; the windows of the others go, and who does not fit waits.
       (ponteggio-arrange)
       (should (equal (car (ponteggio-snapshot-layout (ponteggio-pontata-read))) 'row))
       (should (equal (funcall windows) '("p-b" "p-c")))
       (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) "p-b"))
       ;; Without tiles nothing is arranged, and it is said.
       (seq-do (lambda (name) (with-current-buffer name (ponteggio-remove))) '("p-a" "p-c"))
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
                (let ((tiles (seq-map (pcase-lambda (`(tile ,name ,needs . ,_))
                                        (ponteggio-tile name (+ window-min-width needs)))
                                      (reverse generated))))
                  (ponteggio-test--on-frame
                   (seq-map #'cadr generated)
                   (lambda ()
                     (seq-do (pcase-lambda (`(tile ,name ,needs . ,_))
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

;;;; The garzone: events, and the state after them

(seq-do #'sinopia-law-ert (sinopia-codec-laws ponteggio-event-codec))

(ert-deftest ponteggio-event-reads-what-claude-code-says ()
  "The JSON is the one of its documentation: of all it says, the event is read."
  (let ((read (lambda (json) (sinopia-codec-read ponteggio-event-codec json))))
    (should (equal (funcall read "{\"session_id\": \"abc123\", \"cwd\": \"/Users/me\",
  \"permission_mode\": \"default\", \"hook_event_name\": \"PermissionRequest\",
  \"tool_name\": \"Bash\", \"tool_input\": {\"command\": \"rm -rf node_modules\"}}")
                   '(ok (permission "Bash"))))
    (should (equal (funcall read "{\"hook_event_name\": \"Notification\",
  \"message\": \"Claude needs your permission\", \"notification_type\": \"permission_prompt\"}")
                   '(ok (notice "permission_prompt"))))
    (should (equal (funcall read "{\"hook_event_name\": \"Stop\", \"stop_hook_active\": true}")
                   '(ok (stop))))
    (should (equal (funcall read "{\"hook_event_name\": \"PostToolUseFailure\"}") '(ok (tool))))
    (should (equal (funcall read "{\"hook_event_name\": \"Interrupt\"}") '(ok (stop))))
    ;; An event that is not listened to, one that lacks what says it, and what is not JSON.
    (should (equal (car (funcall read "{\"hook_event_name\": \"PreToolUse\"}")) 'err))
    (should (equal (car (funcall read "{\"hook_event_name\": \"PermissionRequest\"}")) 'err))
    (should (equal (car (funcall read "{\"tool_name\": \"Bash\"}")) 'err))
    (should (equal (car (funcall read "Stop")) 'err))))

(defun ponteggio-test--gen-event ()
  "A generator of events: the one of their codec."
  (sinopia-codec-gen ponteggio-event-codec))

(defun ponteggio-test--gen-state ()
  "A generator of states, also of ones that wait for a tool or for something else."
  (sinopia-gen-element (list (ponteggio-state-idle) (ponteggio-state-working) (ponteggio-state-gone)
                             (ponteggio-state-waiting "Bash") (ponteggio-state-waiting nil))))

(defconst ponteggio-test-step-laws
  (list
   (sinopia-law 'ponteggio-step-gives-a-state
                "After any event a garzone is in a state."
                (list (ponteggio-test--gen-state) (ponteggio-test--gen-event))
                (lambda (state event)
                  (funcall (sinopia-card-pred ponteggio-state)
                           (ponteggio-garzone-step state event))))
   (sinopia-law 'ponteggio-step-is-said-by-the-event
                "But for a notification, the event says the state: what was before does not count."
                (list (ponteggio-test--gen-state) (ponteggio-test--gen-state)
                      (ponteggio-test--gen-event))
                (lambda (one other event)
                  (or (eq (car event) 'notice)
                      (equal (ponteggio-garzone-step one event)
                             (ponteggio-garzone-step other event)))))
   (sinopia-law 'ponteggio-step-waits-when-it-is-asked
                "A notification that asks makes it wait, and does not forget what it waited for."
                (list (ponteggio-test--gen-state)
                      (sinopia-gen-element ponteggio-garzone-asking))
                (lambda (state kind)
                  (let ((after (ponteggio-garzone-step state (ponteggio-event-notice kind))))
                    (if (eq (car state) 'waiting)
                        (equal after state)
                      (equal after (ponteggio-state-waiting nil))))))
   (sinopia-law 'ponteggio-step-is-not-moved-by-other-notices
                "A notification that does not ask changes nothing."
                (list (ponteggio-test--gen-state)
                      (sinopia-gen-element '("idle_prompt" "auth_success" "agent_completed")))
                (lambda (state kind)
                  (equal (ponteggio-garzone-step state (ponteggio-event-notice kind)) state))))
  "The laws of `ponteggio-garzone-step'.")

(seq-do #'sinopia-law-ert ponteggio-test-step-laws)

(ert-deftest ponteggio-step-follows-a-turn ()
  "A turn of Claude Code, an event after the other, and the state after each."
  (should (equal (cdr (seq-reduce (pcase-lambda (`(,state . ,seen) event)
                                    (let ((after (ponteggio-garzone-step state event)))
                                      (cons after (append seen (list after)))))
                                  '((start) (prompt) (permission "Bash") (notice "permission_prompt")
                                    (tool) (notice "idle_prompt") (stop) (end))
                                  (list (ponteggio-state-idle))))
                 '((idle) (working) (waiting "Bash") (waiting "Bash")
                   (working) (working) (idle) (gone)))))

(ert-deftest ponteggio-settings-give-every-event-the-one-command ()
  "The JSON of the settings, read again: a hook for each event, all the same."
  (let* ((events (seq-map #'car ponteggio-garzone-hooks))
         (hooks (alist-get 'hooks (json-parse-string (ponteggio-garzone-settings events)
                                                     :object-type 'alist :array-type 'list))))
    (should (equal (seq-map (lambda (entry) (symbol-name (car entry))) hooks)
                   (seq-map #'car ponteggio-garzone-hooks)))
    (should (seq-every-p (pcase-lambda (`(,_ . ,groups))
                           (equal groups `(((hooks ((type . "command")
                                                    (command . ,ponteggio-garzone-hook-command)
                                                    (timeout . 5)))))))
                         hooks))
    ;; Claude Code is given them as an argument, and nothing in its environment.
    (should (equal (ponteggio-agent-claude-launch '("claude" "-n" "api"))
                   (list (list "claude" "-n" "api" "--settings"
                               (ponteggio-garzone-settings events)))))
    ;; Qwen Code in a file its environment names, and its arguments are its own.
    (let ((user-emacs-directory (file-name-as-directory (make-temp-file "emacs" t))))
      (unwind-protect
          (pcase-let ((`(,arguments ,variable) (ponteggio-agent-qwen-launch '("qwen" "-m" "x"))))
            (should (equal arguments '("qwen" "-m" "x")))
            (should (equal (string-prefix-p "QWEN_CODE_SYSTEM_DEFAULTS_PATH=" variable) t))
            (should (equal (with-temp-buffer
                             (insert-file-contents (cadr (split-string variable "=")))
                             (buffer-string))
                           (ponteggio-garzone-settings (remove "Interrupt" events)))))
        (delete-directory user-emacs-directory t)))))

(ert-deftest ponteggio-agents-are-the-handles ()
  "Every agent has a command, a way to be started and a codec; the default is one of them."
  (should (equal (seq-map #'car ponteggio-agents) '(claude qwen shell)))
  (should (equal (seq-every-p (pcase-lambda (`(,_ agent ,command ,launch ,codec ,session))
                                (and (seq-every-p #'stringp command) (functionp launch)
                                     (member codec (list nil ponteggio-event-codec))
                                     (pcase session
                                       ('nil t)
                                       (`(session ,command ,tells)
                                        (and command (seq-every-p #'stringp command)
                                             (seq-every-p
                                              (lambda (tag)
                                                (fboundp (intern (format "ponteggio-told-%s" tag))))
                                              tells))))))
                              ponteggio-agents)
                 t))
  (should (equal (car (ponteggio-garzone--agent (ponteggio-what-garzone ponteggio-garzone-agent "/w/")))
                 'agent))
  (should (equal (ponteggio-garzone--agent (ponteggio-what-garzone 'nobody "/w/")) nil))
  (should (equal (ponteggio-garzone--agent (ponteggio-what-buffer)) nil))
  ;; The agent that is not there: a shell, started as it is, that tells nothing.
  (should (equal (alist-get 'shell ponteggio-agents)
                 (list 'agent (list shell-file-name) #'ponteggio-agent-plain-launch nil nil)))
  (should (equal (ponteggio-agent-plain-launch '("sh" "-l")) '(("sh" "-l")))))

(ert-deftest ponteggio-garzone-says-where-emacs-is-when-it-is-a-server ()
  (let ((process-environment nil)
        (ponteggio-garzone-environment '("ANTHROPIC_API_KEY"))
        (found (lambda () (seq-filter (lambda (entry) (string-prefix-p "EMACS_" entry))
                                      (ponteggio-garzone--environment "token-1" default-directory)))))
    (let ((server-process nil))
      (should (equal (funcall found) nil))
      (should (equal (seq-take (ponteggio-garzone--environment "token-1" default-directory) 2)
                     '("ANTHROPIC_API_KEY" "PONTEGGIO_TILE=token-1"))))
    (let ((server-process t) (server-use-tcp nil) (server-name "main") (server-socket-dir "/run/e"))
      (should (equal (funcall found) '("EMACS_SOCKET_NAME=/run/e/main"))))))

(ert-deftest ponteggio-terminal-is-the-garzone-of-nobody ()
  "A terminal is opened without a server, as a tile; one goes back to it, or opens another."
  (skip-unless (ponteggio-test--frame))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (server-process nil)
         (ponteggio-agents
          (list (cons 'shell (ponteggio-agent '("sh") #'ponteggio-agent-plain-launch nil))))
         (name (format "shell: %s" (file-name-nondirectory (directory-file-name directory))))
         (ours (lambda () (seq-filter (lambda (buffer) (string-prefix-p name (buffer-name buffer)))
                                      (buffer-list)))))
    (unwind-protect
        (ponteggio-test--on-frame
         '("p-a")
         (lambda ()
           (switch-to-buffer "p-a")
           (ponteggio-terminal directory)
           ;; A new one is beside: what one was looking at is still there.
           (should (equal (seq-map (lambda (window) (buffer-name (window-buffer window))) (window-list))
                          (list name "p-a")))
           (delete-other-windows)
           (should (equal (ponteggio-snapshot-tiles (ponteggio-pontata-read))
                          (list (ponteggio-tile name ponteggio-columns
                                                (ponteggio-what-garzone 'shell directory)))))
           (should (equal (buffer-local-value 'ponteggio-tile-state (get-buffer name)) '(idle)))
           (should (equal (and (process-live-p (get-buffer-process name)) t) t))
           ;; It has no mark in the line, and what is handed for it is read by nobody.
           (should (equal (ponteggio-pontata-line (ponteggio-pontata-read)) (format "[%s]" name)))
           (should (equal (ponteggio-garzone-event
                           (buffer-local-value 'ponteggio-garzone-token (get-buffer name))
                           (ponteggio-test--payload '(permission "Bash")))
                          nil))
           (should (equal (buffer-local-value 'ponteggio-tile-state (get-buffer name)) '(idle)))
           ;; From elsewhere one goes back to it; with another, there are two.
           (switch-to-buffer "p-a")
           (ponteggio-add)
           (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) "p-a"))
           (ponteggio-terminal directory)
           (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) name))
           (should (equal (length (funcall ours)) 1))
           (ponteggio-terminal directory t)
           (should (equal (length (funcall ours)) 2))))
      (seq-do (lambda (buffer)
                (when-let* ((process (get-buffer-process buffer)))
                  (set-process-query-on-exit-flag process nil))
                (kill-buffer buffer))
              (funcall ours))
      (delete-directory directory t))))

(ert-deftest ponteggio-send-types-in-the-terminal-of-the-project ()
  "What is sent is run by the shell of the terminal, a line after the other."
  (should (equal (ponteggio-terminal-input "make test") "make test\r"))
  (should (equal (ponteggio-terminal-input "one\ntwo\n\n") "one\rtwo\r"))
  (should (equal (ponteggio-terminal-input "") "\r"))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (default-directory directory)
         (server-process nil)
         (ponteggio-agents
          (list (cons 'shell (ponteggio-agent '("sh") #'ponteggio-agent-plain-launch nil))))
         (written (lambda (file)
                    (ponteggio-test--until
                     (lambda () (file-exists-p (expand-file-name file directory)))))))
    (unwind-protect
        (progn
          ;; No terminal: nothing is sent, and it is said.
          (should-error (ponteggio-send "echo no") :type 'user-error)
          (let ((terminal (ponteggio-garzone-open
                           "send-tile" (ponteggio-what-garzone 'shell directory))))
            ;; Lines, to the terminal of where one is.
            (ponteggio-send "echo one > out-1\necho two > out-2\n")
            (should (equal (funcall written "out-1") t))
            (should (equal (funcall written "out-2") t))
            ;; The line one is on, as the command reads it; and to a garzone one names.
            (with-temp-buffer
              (insert "echo zero > out-0\necho three > out-3")
              (call-interactively #'ponteggio-send))
            (should (equal (funcall written "out-3") t))
            (should (equal (file-exists-p (expand-file-name "out-0" directory)) nil))
            (let ((default-directory temporary-file-directory))
              (ponteggio-send "echo four > out-4" (buffer-name terminal)))
            (should (equal (funcall written "out-4") t))))
      (when-let* ((buffer (get-buffer "send-tile")))
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest ponteggio-garzone-opens-in-vterm ()
  "With the package vterm, a garzone is a vterm that stays when who works there has ended."
  (skip-unless (locate-library "vterm"))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (server-process nil)
         (ponteggio-garzone-terminal #'ponteggio-garzone-vterm)
         (ponteggio-agents
          (list (cons 'shell (ponteggio-agent '("sh" "-c" "echo 'it is \"here\"' > out; read line")
                                              #'ponteggio-agent-plain-launch nil))))
         (buffer (ponteggio-garzone-open "vterm-tile" (ponteggio-what-garzone 'shell directory))))
    (unwind-protect
        (progn
          (should (equal (buffer-local-value 'major-mode buffer) 'vterm-mode))
          (should (equal (ponteggio-test--until
                          (lambda () (file-exists-p (expand-file-name "out" directory))))
                         t))
          (process-send-string (get-buffer-process buffer) "\n")
          (should (equal (ponteggio-test--until (lambda () (not (get-buffer-process buffer)))) t))
          (should (equal (buffer-live-p buffer) t)))
      (when (buffer-live-p buffer)
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(defun ponteggio-test--payload (event)
  "EVENT as a hook hands it over: its JSON, in base64."
  (base64-encode-string
   (encode-coding-string (sinopia-codec-show ponteggio-event-codec event) 'utf-8) t))

(ert-deftest ponteggio-garzone-event-is-where-the-state-changes ()
  (with-temp-buffer
    (setq-local ponteggio-garzone-token "token-1")
    (setq-local ponteggio-tile-what (ponteggio-what-garzone 'claude "/w/"))
    (let ((tell (lambda (token event)
                  (should (equal (ponteggio-garzone-event token (ponteggio-test--payload event))
                                 nil))
                  ponteggio-tile-state)))
      (should (equal (funcall tell "token-1" '(prompt)) '(working)))
      (should (equal (funcall tell "token-1" '(permission "Bash")) '(waiting "Bash")))
      ;; Of a garzone that is not there, and what is not an event: nothing changes.
      (should (equal (funcall tell "token-2" '(stop)) '(waiting "Bash")))
      (should (equal (ponteggio-garzone-event "token-1" "not base64, not JSON") nil))
      (should (equal (ponteggio-garzone-event "token-1" (base64-encode-string "{}" t)) nil))
      (should (equal ponteggio-tile-state '(waiting "Bash")))
      (should (equal (funcall tell "token-1" '(stop)) '(idle)))
      ;; What a buffer is and how it is doing are of the buffer, whatever its mode becomes.
      (setq-local ponteggio-tile-columns 80)
      (text-mode)
      (should (equal (list ponteggio-tile-columns ponteggio-tile-what ponteggio-tile-state)
                     '(80 (garzone claude "/w/") (idle))))
      (should (equal (funcall tell "token-1" '(prompt)) '(working)))
      ;; A garzone of an agent that is not known, or that tells nothing: nobody reads what
      ;; is handed for it.
      (setq-local ponteggio-tile-what (ponteggio-what-garzone 'nobody "/w/"))
      (should (equal (funcall tell "token-1" '(stop)) '(working)))
      (setq-local ponteggio-tile-what (ponteggio-what-garzone 'shell "/w/"))
      (should (equal (funcall tell "token-1" '(stop)) '(working))))))

;;;; The spia: the state in the line, and the next that waits

(defconst ponteggio-test--busy
  (ponteggio-snapshot :size '(200 50)
                      :layout '(row ((leaf "a" 100 50) (leaf "b" 100 50)))
                      :tiles '((tile "a" 80 (buffer))
                               (tile "b" 80 (garzone ("claude") "/w/b/"))
                               (tile "c" 80 (garzone ("claude") "/w/c/"))
                               (tile "d" 80 (garzone ("claude") "/w/d/")))
                      :selected "a"
                      :states '(("b" working) ("c" waiting "Bash") ("d" gone)))
  "A buffer and three garzoni: one works and is shown, one waits and one is gone, in reserve.")

(ert-deftest ponteggio-line-has-the-mark-of-each-state ()
  (should (equal (ponteggio-pontata-line ponteggio-test--busy) "[a | b*] c!, d~"))
  (should (equal (seq-map #'ponteggio-state-mark '((idle) (working) (waiting nil) (gone) nil))
                 '("" "*" "!" "~" "")))
  (should (equal (get-text-property 0 'face (ponteggio-state-mark '(waiting "Bash")))
                 'ponteggio-waiting)))

(defun ponteggio-test--with (snapshot &rest changes)
  "SNAPSHOT with CHANGES, keywords and values as in its constructor."
  (apply #'ponteggio-snapshot
         (append changes
                 (list :size (ponteggio-snapshot-size snapshot)
                       :layout (ponteggio-snapshot-layout snapshot)
                       :tiles (ponteggio-snapshot-tiles snapshot)
                       :selected (ponteggio-snapshot-selected snapshot)
                       :states (ponteggio-snapshot-states snapshot)
                       :space (ponteggio-snapshot-space snapshot)
                       :elsewhere (ponteggio-snapshot-elsewhere snapshot)))))

(ert-deftest ponteggio-next-goes-to-who-waits ()
  (progn
    (should (equal (ponteggio-snapshot-waiting ponteggio-test--busy) '("c")))
    ;; From the one after the selected, and around: the selected is the last to be asked.
    (should (equal (ponteggio-snapshot-waiting
                    (ponteggio-test--with ponteggio-test--busy
                                          :selected "c"
                                          :states '(("b" waiting nil) ("c" waiting nil)
                                                    ("d" waiting "Edit"))))
                   '("d" "b" "c")))
    ;; Nobody waits.
    (should (equal (ponteggio-snapshot-waiting
                    (ponteggio-test--with ponteggio-test--busy :states '(("b" working))))
                   nil))))

(ert-deftest ponteggio-next-moves-what-waits-and-leaves-the-windows ()
  "On the frame: one goes to who waits as to a buffer, and the other windows stay."
  (skip-unless (ponteggio-test--frame))
  (let ((windows (lambda () (seq-map (lambda (window) (buffer-name (window-buffer window)))
                                     (window-list nil 'no-minibuffer (frame-first-window)))))
        (wait (lambda (name state)
                (with-current-buffer name (setq-local ponteggio-tile-state state)))))
    (ponteggio-test--on-frame
     '("p-a" "p-b" "p-c")
     (lambda ()
       (switch-to-buffer "p-a")
       (set-window-buffer (split-window-right) "p-b")
       (seq-do (lambda (name) (with-current-buffer name (ponteggio-add))) '("p-a" "p-b" "p-c"))
       ;; Nobody waits: it is said, and nothing moves.
       (should (equal (ponteggio-next) "No tile waits for you"))
       (should (equal (funcall windows) '("p-a" "p-b")))
       ;; One that is shown waits: one goes to its window.
       (funcall wait "p-b" (ponteggio-state-waiting "Bash"))
       (ponteggio-next)
       (should (equal (funcall windows) '("p-a" "p-b")))
       (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) "p-b"))
       ;; One is on the only one that waits: it is said.
       (should (equal (ponteggio-next) "Only this tile waits for you"))
       ;; One that no window shows waits: it comes in the window one is on.
       (funcall wait "p-b" (ponteggio-state-working))
       (funcall wait "p-c" (ponteggio-state-waiting nil))
       (should (equal (ponteggio-pontata-line (ponteggio-pontata-read)) "[p-a | p-b*] p-c!"))
       (ponteggio-next)
       (should (equal (funcall windows) '("p-a" "p-c")))
       (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) "p-c"))))))

;;;; Spaces: a tab says which, and a pontata is of one

(ert-deftest ponteggio-space-has-the-name-of-its-project ()
  (should (equal (ponteggio-space-name "/work/api/") "api"))
  (should (equal (ponteggio-space-name "/work/api") "api"))
  (should (equal (ponteggio-space-name nil) "-")))

(ert-deftest ponteggio-line-names-the-spaces-where-someone-waits ()
  (let ((here (ponteggio-pontata-line ponteggio-test--busy)))
    (should (equal (ponteggio-pontata-line
                    (ponteggio-test--with ponteggio-test--busy :elsewhere '("/work/web/" nil)))
                   (concat here " · web! -!")))
    ;; No tile here, and someone waits elsewhere: that is said all the same.
    (should (equal (ponteggio-pontata-line
                    (ponteggio-test--with ponteggio-test--busy :tiles nil :states nil
                                          :elsewhere '("/work/web/")))
                   "· web!"))))

(ert-deftest ponteggio-space-is-a-tab-and-its-tiles ()
  "On the frame: each space has its tiles, and who waits is of all the spaces."
  (skip-unless (ponteggio-test--frame))
  (let* ((one (file-name-as-directory (make-temp-file "one" t)))
         (tiles (lambda () (seq-map #'cadr (ponteggio-snapshot-tiles (ponteggio-pontata-read)))))
         (shown (lambda () (seq-map #'cadr (ponteggio-snapshot-shown (ponteggio-pontata-read)))))
         (state (lambda (name state)
                  (with-current-buffer name (setq-local ponteggio-tile-state state))))
         (tab (lambda () (seq-find (lambda (tab) (eq (car tab) 'current-tab)) (tab-bar-tabs)))))
    (unwind-protect
        (ponteggio-test--on-frame
         '("s-a" "s-b")
         (lambda ()
           ;; A tab that says no space shows the tiles that say none: as without tabs.
           (switch-to-buffer "s-a")
           (ponteggio-add)
           (should (equal (ponteggio-space-current) nil))
           (should (equal (funcall tiles) '("s-a")))
           ;; A space is opened: a tab with the name of the project, on its directory.
           (ponteggio-space (directory-file-name one))
           (should (equal (ponteggio-space-current) one))
           (should (equal (alist-get 'name (cdr (funcall tab))) (ponteggio-space-name one)))
           (should (equal (file-name-as-directory (expand-file-name default-directory)) one))
           (should (equal (funcall tiles) nil))
           ;; A tile is of the space where it is added, and each space reads its own.
           (with-current-buffer "s-b" (ponteggio-add))
           (should (equal (buffer-local-value 'ponteggio-tile-space (get-buffer "s-b")) one))
           (should (equal (funcall tiles) '("s-b")))
           (ponteggio-space nil)
           (should (equal (ponteggio-space-current) nil))
           (should (equal (funcall tiles) '("s-a")))
           ;; Going to a space that has a tab opens no other.
           (ponteggio-space one)
           (should (equal (funcall tiles) '("s-b")))
           (should (equal (length (tab-bar-tabs)) 2))
           ;; A tile waits in another space: the line names the space, and next goes there.
           (ponteggio-space nil)
           (funcall state "s-b" (ponteggio-state-waiting "Bash"))
           (should (equal (ponteggio-snapshot-elsewhere (ponteggio-pontata-read)) (list one)))
           (should (equal (ponteggio-pontata-line (ponteggio-pontata-read))
                          (format "[s-a] · %s!" (ponteggio-space-name one))))
           (ponteggio-next)
           (should (equal (ponteggio-space-current) one))
           (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) "s-b"))
           (should (equal (funcall tiles) '("s-b")))
           ;; And so from a space to the tiles that say none.
           (funcall state "s-b" (ponteggio-state-working))
           (funcall state "s-a" (ponteggio-state-waiting nil))
           (should (equal (ponteggio-pontata-line (ponteggio-pontata-read)) "[s-b*] · -!"))
           (ponteggio-next)
           (should (equal (ponteggio-space-current) nil))
           (should (equal (ponteggio-snapshot-selected (ponteggio-pontata-read)) "s-a"))
           ;; The tab of a space is closed: its tiles are still its own, and are arranged
           ;; again when one asks.
           (ponteggio-space one)
           (tab-bar-close-tab)
           (should (equal (length (tab-bar-tabs)) 1))
           (should (equal (ponteggio-space-current) nil))
           (ponteggio-space one)
           (should (equal (funcall shown) nil))
           (should (equal (funcall tiles) '("s-b")))
           (ponteggio-arrange)
           (should (equal (funcall shown) '("s-b")))
           ;; A tile added in another space is of that one, and no longer of this.
           (ponteggio-space nil)
           (with-current-buffer "s-b" (ponteggio-add))
           (should (equal (funcall tiles) '("s-a" "s-b")))
           (ponteggio-space one)
           (should (equal (funcall tiles) nil))))
      (ponteggio-space nil)
      (tab-bar-close-other-tabs)
      (tab-bar-mode -1)
      (seq-do #'kill-buffer
              (seq-filter (lambda (buffer)
                            (equal (expand-file-name (buffer-local-value 'default-directory buffer))
                                   one))
                          (buffer-list)))
      (delete-directory one t))))

;;;; The garzone, from the hook to the line: with a server, and emacsclient

(defun ponteggio-test--until (done)
  "Let Emacs hear its processes until DONE gives non-nil, for ten seconds at most.
The answer is what DONE gave last."
  (named-let next ((tries 200))
    (or (funcall done)
        (and (> tries 0)
             (progn (accept-process-output nil 0.05)
                    (next (1- tries)))))))

(defun ponteggio-test--with-server (thunk)
  "Call THUNK while this Emacs is a server, with a socket of its own.
The answer is nil, without calling THUNK, if there is no emacsclient to reach it."
  (and (file-executable-p (ponteggio-garzone--client))
       (let* ((directory (make-temp-file "ponteggio" t))
              (server-socket-dir directory)
              (server-name "test")
              (server-use-tcp nil))
         (unwind-protect
             (progn (server-start)
                    (funcall thunk)
                    t)
           (server-start t)
           (delete-directory directory t)))))

(ert-deftest ponteggio-hook-hands-the-event-to-emacs ()
  "The command of the hooks, run as Claude Code runs it: the state of the tile changes."
  (skip-unless (file-executable-p (ponteggio-garzone--client)))
  (ponteggio-test--with-server
   (lambda ()
     (with-temp-buffer
       (setq-local ponteggio-garzone-token "token-1")
       (setq-local ponteggio-tile-what (ponteggio-what-garzone 'claude "/w/"))
       (let ((tell (lambda (environment json)
                     ;; The event is in a file, not written to the hook: outside a tile the hook
                     ;; ends without reading, and Emacs, writing to one that has ended, calls
                     ;; it failed.
                     (let* ((process-environment environment)
                            (event (make-temp-file "event"))
                            (hook (progn
                                    (write-region json nil event nil 'silent)
                                    (make-process
                                     :name "hook" :connection-type 'pipe
                                     :command (list "sh" "-c"
                                                    (format "{ %s ; } < %s"
                                                            ponteggio-garzone-hook-command
                                                            (shell-quote-argument event)))))))
                       (ponteggio-test--until (lambda () (not (process-live-p hook))))
                       (delete-file event)
                       (process-exit-status hook)))))
         (should (equal (funcall tell (ponteggio-garzone--environment "token-1" default-directory)
                                 "{\"hook_event_name\": \"PermissionRequest\", \"tool_name\": \"Bash\",
  \"tool_input\": {\"command\": \"echo 'it is \\\"quoted\\\"' && true\"}}")
                        0))
         (should (equal ponteggio-tile-state '(waiting "Bash")))
         ;; Outside a tile the hook does nothing, and ends well; and so if nobody answers.
         (should (equal (funcall tell process-environment "{\"hook_event_name\": \"Stop\"}") 0))
         (should (equal (funcall tell (cons "EMACS_SOCKET_NAME=/nowhere/at/all"
                                            (ponteggio-garzone--environment "token-1" default-directory))
                                 "{\"hook_event_name\": \"Stop\"}")
                        0))
         (should (equal ponteggio-tile-state '(waiting "Bash"))))))))

(ert-deftest ponteggio-garzone-tells-from-its-terminal ()
  "A garzone is opened as a tile, and a stand-in for Claude Code tells a turn from there.
The stand-in is test/garzone/agent.el: it runs the hooks it is given as Claude
Code does.  So the environment, the settings, the command and the way in are
tried together."
  (skip-unless (and (ponteggio-test--frame) (file-executable-p (ponteggio-garzone--client))))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (ponteggio-agents
          (list (cons 'stand-in
                      (ponteggio-agent
                       (list (expand-file-name invocation-name invocation-directory) "--batch" "-Q" "-l"
                             (expand-file-name "test/garzone/agent.el" ponteggio-test--root))
                       #'ponteggio-agent-claude-launch ponteggio-event-codec))))
         (ponteggio-garzone-agent 'stand-in)
         (name (format "stand-in: %s" (file-name-nondirectory (directory-file-name directory))))
         (state (lambda () (buffer-local-value 'ponteggio-tile-state (get-buffer name))))
         (answer (lambda () (process-send-string (get-buffer-process name) "\n"))))
    (unwind-protect
        (should
         (ponteggio-test--with-server
          (lambda ()
            (ponteggio-test--on-frame
             nil
             (lambda ()
               (ponteggio-garzone directory)
               ;; What is read of a tile just opened is what it was opened with.
               (should (equal (ponteggio-snapshot-tiles (ponteggio-pontata-read))
                              (list (ponteggio-tile name ponteggio-columns
                                                    (ponteggio-what-garzone ponteggio-garzone-agent
                                                                            directory)))))
               (should (equal (funcall state) '(idle)))
               ;; A message: it works, then it asks leave, and waits.
               (funcall answer)
               (should (equal (ponteggio-test--until
                               (lambda () (and (equal (funcall state) '(waiting "Bash")) t)))
                              t))
               (should (equal (ponteggio-pontata-line (ponteggio-pontata-read))
                              (format "[%s!]" name)))
               (should (equal (ponteggio-snapshot-waiting (ponteggio-pontata-read)) (list name)))
               ;; Leave is given: the tool, and the end of the turn.
               (funcall answer)
               (should (equal (ponteggio-test--until (lambda () (and (equal (funcall state) '(idle)) t)))
                              t))
               ;; The session ends.
               (funcall answer)
               (should (equal (ponteggio-test--until (lambda () (and (equal (funcall state) '(gone)) t)))
                              t))
               (should (equal (ponteggio-pontata-line (ponteggio-pontata-read))
                              (format "[%s~]" name)))
               ;; It is started again: the same tile, a new terminal, and it tells again.
               (should (equal (ponteggio-test--until (lambda () (not (get-buffer-process name))))
                              t))
               (with-current-buffer name (ponteggio-garzone-again))
               (should (equal (ponteggio-snapshot-tiles (ponteggio-pontata-read))
                              (list (ponteggio-tile name ponteggio-columns
                                                    (ponteggio-what-garzone ponteggio-garzone-agent
                                                                            directory)))))
               (should (equal (funcall state) '(idle)))
               (funcall answer)
               (should (equal (ponteggio-test--until
                               (lambda () (and (equal (funcall state) '(waiting "Bash")) t)))
                              t))
               ;; One whose agent still runs is not started again.
               (should-error (with-current-buffer name (ponteggio-garzone-again))
                             :type 'user-error))))))
      ;; The terminal is the garzone's: it goes with its buffer, without asking.
      (when-let* ((buffer (get-buffer name)))
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(define-minor-mode ponteggio-test--envrc-local
  "A stand-in for envrc: a buffer has the environment of its directory, its own."
  :init-value nil
  (when ponteggio-test--envrc-local
    (setq-local process-environment
                (cons (concat "PONTEGGIO_TEST_DIR=" default-directory)
                      (default-value 'process-environment)))))

(define-globalized-minor-mode ponteggio-test--envrc-mode ponteggio-test--envrc-local
  (lambda () (ponteggio-test--envrc-local 1)))

(ert-deftest ponteggio-agents-have-the-environment-of-where-they-work ()
  "An agent has the environment Emacs gives a buffer where it works, and Ponteggio's.
Started from a buffer of another directory, which has an environment of its own,
as envrc gives one."
  (let* ((here (file-name-as-directory (make-temp-file "here" t)))
         (there (file-name-as-directory (make-temp-file "there" t)))
         (agent.sh (expand-file-name "test/sessione/agent.sh" ponteggio-test--root))
         (ponteggio-agents
          (list (cons 'probe (ponteggio-agent
                              '("sh" "-c" "env > env.out; sleep 5") #'ponteggio-agent-plain-launch nil
                              (ponteggio-session (list "sh" "-c" (concat "env > env.out; exec sh " agent.sh))
                                                 '(ready))))))
         (ponteggio-garzone-environment '("PONTEGGIO_EXTRA=1"))
         (out (expand-file-name "env.out" there))
         (env (lambda ()
                (ponteggio-test--until (lambda () (file-exists-p out)))
                (sleep-for 0.2)
                (prog1 (with-temp-buffer (insert-file-contents out) (split-string (buffer-string) "\n" t))
                  (delete-file out))))
         (from (generate-new-buffer "from")))
    (unwind-protect
        (progn
          (ponteggio-test--envrc-mode 1)
          (with-current-buffer from
            (setq-local default-directory here)
            (fundamental-mode)
            (should (equal (car process-environment) (concat "PONTEGGIO_TEST_DIR=" here)))
            (ponteggio-garzone-open "probe-g" (ponteggio-what-garzone 'probe there)))
          (let ((garzone (funcall env)))
            (should (member (concat "PONTEGGIO_TEST_DIR=" there) garzone))
            (should (seq-find (lambda (line) (string-prefix-p "PONTEGGIO_TILE=" line)) garzone))
            (should (member "PONTEGGIO_EXTRA=1" garzone)))
          (with-current-buffer from
            (ponteggio-sessione-open "probe-s" (ponteggio-what-sessione 'probe there nil)))
          (let ((session (funcall env)))
            (should (member (concat "PONTEGGIO_TEST_DIR=" there) session))
            (should (member "PONTEGGIO_EXTRA=1" session))))
      (ponteggio-test--envrc-mode -1)
      (seq-do (lambda (name)
                (when-let* ((buffer (get-buffer name)))
                  (when-let* ((process (get-buffer-process buffer)))
                    (set-process-query-on-exit-flag process nil))
                  (kill-buffer buffer)))
              '("from" "probe-g" "probe-s"))
      (delete-directory here t)
      (delete-directory there t))))

(ert-deftest ponteggio-garzone-wants-emacs-to-be-a-server ()
  (let ((server-process nil))
    (should-error (ponteggio-garzone-open "nobody" (ponteggio-what-garzone 'claude "/tmp/"))
                  :type 'user-error)))

;;;; The session: values


(defun ponteggio-test--acp (json)
  "JSON, a message of ACP, as the `acp' library reads it."
  (json-parse-string json :object-type 'alist :null-object nil :false-object nil))

(defun ponteggio-test--update (json)
  "The events of a session/update whose update is JSON."
  (ponteggio-sessione-read
   (ponteggio-test--acp
    (concat "{\"jsonrpc\":\"2.0\",\"method\":\"session/update\",\"params\":{\"sessionId\":\"s-1\","
            "\"update\":" json "}}"))))

(ert-deftest ponteggio-sessione-reads-what-an-agent-says ()
  "Messages as Qwen Code 0.27.4 and claude-agent-acp 0.107.0 sent them, cut short."
  (let ((update #'ponteggio-test--update))
    ;; Text comes in pieces, and each is a reply; what the agent thinks is none.
    (should (equal (funcall update "{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"Ho \"}}")
                   '((reply "Ho "))))
    (should (equal (funcall update "{\"sessionUpdate\":\"agent_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"\"}}")
                   nil))
    (should (equal (funcall update "{\"sessionUpdate\":\"agent_thought_chunk\",\"content\":{\"type\":\"text\",\"text\":\"hm\"}}")
                   nil))
    ;; A tool is called, and given its input; a call that is still pending says nothing more.
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"call_1\",\"status\":\"pending\",
\"title\":\"WriteFile\",\"content\":[],\"locations\":[],\"kind\":\"edit\",\"rawInput\":{\"file_path\":\"b.txt\"},
\"_meta\":{\"toolName\":\"write_file\"}}")
                   '((use "WriteFile" "{\"file_path\":\"b.txt\"}"))))
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call\",\"toolCallId\":\"t\",\"title\":\"Read File\",\"rawInput\":{}}")
                   '((use "Read File" ""))))
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"call_1\",\"status\":\"in_progress\"}")
                   nil))
    ;; It has completed: what it gave, and the change it made, as a unified diff.
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"call_2\",\"status\":\"completed\",
\"content\":[{\"type\":\"diff\",\"path\":\"/p/calc.py\",\"oldText\":\"def add(a, b):\\n    return a - b\\n\",
\"newText\":\"def add(a, b):\\n    return a + b\\n\"}]}")
                   '((change "/p/calc.py" "--- /p/calc.py\n+++ /p/calc.py\n@@ -1,2 +1,2 @@\n def add(a, b):\n-    return a - b\n+    return a + b\n")
                     (result t ""))))
    ;; A file that was not there.
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"t\",\"status\":\"completed\",
\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"written\"}},
{\"type\":\"diff\",\"path\":\"/p/b.txt\",\"oldText\":null,\"newText\":\"hi\"}]}")
                   '((change "/p/b.txt" "--- /p/b.txt\n+++ /p/b.txt\n@@ -0,0 +1,1 @@\n+hi\n")
                     (result t "written"))))
    (should (equal (funcall update "{\"sessionUpdate\":\"tool_call_update\",\"toolCallId\":\"t\",\"status\":\"failed\",
\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"one\"}},
{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"two\"}}]}")
                   '((result nil "one\ntwo"))))
    ;; Claude Code tells the diff of what it is to do, and then, with the answer of the tool,
    ;; of what it did: only that is a change.
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Edit\"}},\"toolCallId\":\"t\",
\"sessionUpdate\":\"tool_call_update\",\"content\":[{\"type\":\"diff\",\"path\":\"/p/a\",\"oldText\":\"x\",\"newText\":\"y\"}]}")
                   nil))
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Edit\",\"toolResponse\":{\"filePath\":\"/p/a\"}}},
\"toolCallId\":\"t\",\"sessionUpdate\":\"tool_call_update\",
\"content\":[{\"type\":\"diff\",\"path\":\"/p/a\",\"oldText\":\"x\",\"newText\":\"y\"}]}")
                   '((change "/p/a" "--- /p/a\n+++ /p/a\n@@ -1,1 +1,1 @@\n-x\n+y\n"))))
    ;; Its old text is only the lines around the change: the lines are those of its hunks.
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Edit\",\"toolResponse\":{\"filePath\":\"/p/n\",
\"structuredPatch\":[{\"oldStart\":5,\"oldLines\":3,\"newStart\":5,\"newLines\":3,\"lines\":[\" l5\",\"-l6\",\"+six\",\" l7\"]}]}}},
\"toolCallId\":\"t\",\"sessionUpdate\":\"tool_call_update\",
\"content\":[{\"type\":\"diff\",\"path\":\"/p/n\",\"oldText\":\"l5\\nl6\\nl7\",\"newText\":\"l5\\nsix\\nl7\"}]}")
                   '((change "/p/n" "--- /p/n\n+++ /p/n\n@@ -5,3 +5,3 @@\n l5\n-l6\n+six\n l7\n"))))
    ;; A plan, as Qwen Code tells its todos.
    (should (equal (funcall update "{\"sessionUpdate\":\"plan\",\"entries\":[
{\"content\":\"read calc.py\",\"priority\":\"medium\",\"status\":\"completed\",\"_meta\":{\"qwenTodo\":{\"id\":\"1\"}}},
{\"content\":\"fix calc.py\",\"priority\":\"medium\",\"status\":\"in_progress\"}]}")
                   '((plan (("completed" . "read calc.py") ("in_progress" . "fix calc.py"))))))
    ;; A helper of Claude Code: its call, what it does on the way, and its call completed.
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Agent\"}},\"toolCallId\":\"toolu_h\",
\"sessionUpdate\":\"tool_call\",\"rawInput\":{\"description\":\"Read calc.py\"},\"status\":\"pending\",\"title\":\"Task\",\"kind\":\"think\"}")
                   '((helper "toolu_h" "Read calc.py"))))
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Read\",\"parentToolUseId\":\"toolu_h\"}},
\"toolCallId\":\"toolu_r\",\"sessionUpdate\":\"tool_call\",\"rawInput\":{\"file_path\":\"calc.py\"},\"title\":\"Read calc.py\"}")
                   '((aside "toolu_h" (use "Read calc.py" "{\"file_path\":\"calc.py\"}")))))
    (should (equal (funcall update "{\"_meta\":{\"claudeCode\":{\"toolName\":\"Agent\"}},\"toolCallId\":\"toolu_h\",
\"sessionUpdate\":\"tool_call_update\",\"status\":\"completed\",
\"content\":[{\"type\":\"content\",\"content\":{\"type\":\"text\",\"text\":\"Line 2 subtracts.\"}}]}")
                   '((helped "toolu_h" t "Line 2 subtracts."))))
    ;; What is not an event is none, whatever it is.
    (should (equal (seq-mapcat update '("{\"sessionUpdate\":\"usage_update\",\"used\":1,\"size\":2}"
                                        "{\"sessionUpdate\":\"available_commands_update\",\"availableCommands\":[]}"
                                        "{\"sessionUpdate\":\"user_message_chunk\",\"content\":{\"type\":\"text\",\"text\":\"x\"}}"
                                        "{\"sessionUpdate\":\"plan\",\"entries\":\"no\"}"
                                        "{}" "42" "[1]"))
                   nil))
    (should (equal (ponteggio-sessione-read (ponteggio-test--acp "{\"jsonrpc\":\"2.0\",\"method\":\"_auth/status_update\",\"params\":{}}"))
                   nil))))

(ert-deftest ponteggio-sessione-reads-what-is-asked ()
  "Leave asked as Qwen Code asked it, and the answer chosen by its kind."
  (let* ((message (ponteggio-test--acp "{\"jsonrpc\":\"2.0\",\"id\":0,\"method\":\"session/request_permission\",
\"params\":{\"sessionId\":\"s\",\"options\":[{\"optionId\":\"proceed_always\",\"name\":\"Allow All Edits\",\"kind\":\"allow_always\"},
{\"optionId\":\"proceed_once\",\"name\":\"Allow\",\"kind\":\"allow_once\"},
{\"optionId\":\"cancel\",\"name\":\"Reject\",\"kind\":\"reject_once\"}],
\"toolCall\":{\"toolCallId\":\"call_p\",\"status\":\"pending\",\"title\":\"Writing to b.txt\",\"kind\":\"edit\"}}}"))
         (events (ponteggio-sessione-read message)))
    (pcase-let ((`((ask ,id ,tool ,request)) events))
      (should (equal (list id tool) '(0 "Writing to b.txt")))
      (should (equal (ponteggio-sessione-option request t) "proceed_once"))
      (should (equal (ponteggio-sessione-option request nil) "cancel"))
      (should (equal (ponteggio-sessione-option request 'always) "proceed_always"))
      (should (equal (ponteggio-sessione-show `(ask 0 "W" ,request)) "  ? W asks leave: y, a for always, or n\n"))
      (should (equal (ponteggio-sessione-show '(ask 0 "W" ((options . [])))) "  ? W asks leave: y, or n\n"))
      (should (equal (ponteggio-sessione-option '((options . [])) t) nil)))
    ;; Another request is no event: it is answered that it is not known.
    (should (equal (ponteggio-sessione-read (ponteggio-test--acp "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"craft/drainMidTurnQueue\",\"params\":{}}"))
                   nil))))

(ert-deftest ponteggio-sessione-tells-what-its-agent-can ()
  "What the agent of a session can tell: Claude Code no plan, Qwen Code no helpers."
  (let ((tells (lambda (agent) (ponteggio-sessione-tells (ponteggio-what-sessione agent "/p/" nil)))))
    (should (equal (list (and (memq 'change (funcall tells 'claude)) t)
                         (memq 'plan (funcall tells 'claude))
                         (and (memq 'plan (funcall tells 'qwen)) t)
                         (memq 'helper (funcall tells 'qwen)))
                   '(t nil t nil)))
    (should (equal (ponteggio-sessione-tells (ponteggio-what-garzone 'claude "/p/")) nil))
    (should (equal (funcall tells 'shell) nil))))

(ert-deftest ponteggio-sessione-works-while-a-helper-does ()
  "The turn ends with a helper still at work: the session works until it is back."
  (let ((after (lambda (events)
                 (seq-reduce #'ponteggio-sessione-after events (list (ponteggio-state-idle))))))
    (should (equal (funcall after '((said "x") (helper "t-2" "read") (done t)))
                   '((working) (helper "t-2" "read"))))
    (should (equal (funcall after '((said "x") (helper "t-2" "read") (done t)
                                    (helped "t-2" t "ok") (reply "so") (done t)))
                   '((idle))))
    ;; A request while a helper works: it waits, and the answer leaves the helper.
    (should (equal (funcall after '((helper "t-2" "read") (ask 1 "Bash" nil)))
                   '((waiting "Bash") (helper "t-2" "read") (ask 1 "Bash" nil))))
    (should (equal (funcall after '((helper "t-2" "read") (ask 1 "Bash" nil) (answered 1 t)))
                   '((working) (helper "t-2" "read"))))
    (should (equal (funcall after '((helper "t-2" "read") (end))) '((gone))))))

(ert-deftest ponteggio-sessione-after-knows-what-is-asked ()
  "Two requests, answered the second first: it waits until both are."
  (let ((after (lambda (events)
                 (seq-reduce #'ponteggio-sessione-after events (list (ponteggio-state-idle))))))
    (should (equal (funcall after '((said "x") (ask 1 "Write" nil) (ask 2 "Bash" nil)))
                   '((waiting "Write") (said "x") (ask 1 "Write" nil) (ask 2 "Bash" nil))))
    ;; What you said is the turn: it is there until the turn ends.
    (should (equal (funcall after '((said "x") (reply "y"))) '((working) (said "x"))))
    (should (equal (funcall after '((said "x") (reply "y") (done t))) '((idle))))
    (should (equal (funcall after '((ask 1 "Write" nil) (ask 2 "Bash" nil) (reply "so")
                                    (answered 2 t)))
                   '((waiting "Write") (ask 1 "Write" nil))))
    (should (equal (funcall after '((ask 1 "Write" nil) (ask 2 "Bash" nil)
                                    (answered 2 t) (answered 1 nil)))
                   '((working))))
    ;; The end of the turn, and of the process, take what was asked with them.
    (should (equal (funcall after '((ask 1 "Write" nil) (done t))) '((idle))))
    (should (equal (funcall after '((ask 1 "Write" nil) (end))) '((gone))))))

(defconst ponteggio-test--told
  '((ready "s" nil) (said "x") (reply "y") (reply "\nz") (use "Write" "{}") (result t "z")
    (result nil "no") (note "n") (ask 1 "Write" nil) (ask 2 "Bash" nil) (answered 1 t)
    (answered 2 nil) (answered 1 always) (done t) (done nil) (end) (change "a" "patch")
    (plan (("pending" . "a"))) (helper "h" "a") (helped "h" t "ok") (aside "h" (reply "z"))
    (aside "h" (change "b" "p")) (goal "g") (reached "g") (reached "h"))
  "Events of a session, few enough that they meet: answers find what they answer.")

(ert-deftest ponteggio-sessione-laws-see-every-event ()
  "The laws of a session are checked on every kind of event: one added is not left out."
  (should (equal (seq-difference (seq-map #'car (sinopia-card-intros ponteggio-told))
                                 (seq-map #'car ponteggio-test--told))
                 nil)))

(defun ponteggio-test--gen-turns ()
  "A generator of what happens in a session: events, one after the other."
  (sinopia-gen-list (sinopia-gen-element ponteggio-test--told)))

(defun ponteggio-test--after (events)
  "The session after EVENTS, from idle: (STATE . PENDING)."
  (seq-reduce #'ponteggio-sessione-after events (list (ponteggio-state-idle))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-waits-when-something-is-asked
              "A session waits when something is asked and not answered, and only then."
              (list (ponteggio-test--gen-turns))
              (lambda (events)
                (pcase-let ((`(,state . ,pending) (ponteggio-test--after events)))
                  (equal (eq (car state) 'waiting) (and (assq 'ask pending) t))))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-is-not-idle-while-a-helper-works
              "While a helper sent is not back, the session is not idle."
              (list (ponteggio-test--gen-turns))
              (lambda (events)
                (pcase-let ((`(,state . ,pending) (ponteggio-test--after events)))
                  (or (not (assq 'helper pending)) (not (eq (car state) 'idle)))))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-is-in-a-turn-from-what-you-say-to-its-end
              "A turn is from what you say to its end, or the end of the agent: one at a time."
              (list (ponteggio-test--gen-turns))
              (lambda (events)
                (equal (and (assq 'said (cdr (ponteggio-test--after events))) t)
                       (seq-reduce (lambda (in event)
                                     (pcase (car event) ('said t) ((or 'done 'end) nil) (_ in)))
                                   events nil)))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-shows-every-event
              "Whatever came before it, an event is shown as text, and so is its text."
              (list (sinopia-gen-element ponteggio-test--told)
                    (sinopia-gen-element (cons nil ponteggio-test--told)))
              (lambda (event before)
                (and (stringp (ponteggio-sessione-show event before))
                     (stringp (ponteggio-sessione-text event before))))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-goals-are-yours
              "There are as many goals as you set, and no more reached than the agent said."
              (list (ponteggio-test--gen-turns))
              (lambda (events)
                (let ((goals (seq-reduce #'ponteggio-sessione-goals events nil))
                      (count (lambda (tag) (seq-count (lambda (event) (eq (car event) tag)) events))))
                  (and (= (length goals) (funcall count 'goal))
                       (<= (seq-count #'cdr goals) (funcall count 'reached)))))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-brief-is-a-line
              "What a line shows of a text is one line, and fits."
              (list (sinopia-gen-string "ab\n`"))
              (lambda (text)
                (let ((brief (ponteggio-sessione--brief text)))
                  (and (not (string-search "\n" brief)) (<= (string-width brief) 160))))))

(defun ponteggio-test--apply (old patch)
  "OLD, a list of lines, after PATCH, a unified diff of one hunk.
Nil if the lines the patch says were there are not."
  (pcase-let* ((`(,_ ,_ ,header . ,body) (split-string patch "\n" t))
               (`(,from ,count)
                (and (string-match "^@@ -\\([0-9]+\\),\\([0-9]+\\)" header)
                     (list (string-to-number (match-string 1 header))
                           (string-to-number (match-string 2 header)))))
               (start (if (zerop count) from (1- from)))
               (side (lambda (marks)
                       (seq-map (lambda (line) (substring line 1))
                                (seq-filter (lambda (line) (memq (aref line 0) marks)) body)))))
    (and (equal (seq-subseq old start (+ start count)) (funcall side '(?\s ?-)))
         (append (seq-take old start) (funcall side '(?\s ?+)) (seq-drop old (+ start count))))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-patch-gives-the-new-text
              "The patch of a change, applied to the old text, gives the new: no line lost or moved."
              (list (sinopia-gen-list (sinopia-gen-element '("a" "b" "c" "")))
                    (sinopia-gen-list (sinopia-gen-element '("a" "b" "c" ""))))
              (lambda (old new)
                (let ((text (lambda (lines) (and lines (concat (string-join lines "\n") "\n")))))
                  (equal (ponteggio-test--apply
                          old (ponteggio-sessione--patch
                               `((path . "f") (oldText . ,(funcall text old))
                                 (newText . ,(or (funcall text new) "")))))
                         new)))))

(defconst ponteggio-test--turn
  '((ready "s-1" nil) (said "write a.txt\nplease") (reply "I write") (reply " it.")
    (use "Write" "{\"file_path\":\"a.txt\"}") (result nil "not granted\nat all") (note "a warning")
    (result t "") (ask 1 "Bash" nil) (answered 1 t) (ask 2 "Bash" nil) (answered 2 nil)
    (change "a.txt" "diff") (plan (("completed" . "read") ("in_progress" . "fix") ("pending" . "test")))
    (reply "Done.") (done t) (done nil) (end))
  "A session, an event after the other.")

(defun ponteggio-test--shown (events)
  "What one reads of EVENTS, one after the other, as the buffer of a session has it."
  (car (seq-reduce (pcase-lambda (`(,text . ,before) event)
                     (cons (concat text (ponteggio-sessione-show event before)) event))
                   events '("" . nil))))

(ert-deftest ponteggio-sessione-step-follows-a-turn ()
  "The state after each event: it works from what one says to the end of the turn."
  (should (equal (cdr (seq-reduce (pcase-lambda (`(,state . ,seen) event)
                                    (let ((after (ponteggio-sessione-step state event)))
                                      (cons after (append seen (list after)))))
                                  ponteggio-test--turn
                                  (list (ponteggio-state-idle))))
                 '((idle) (working) (working) (working) (working) (working) (working)
                   (working) (waiting "Bash") (working) (waiting "Bash") (working)
                   (working) (working) (working) (idle) (idle) (gone))))
  ;; That it is ready and a note change nothing, whatever the state.
  (should (equal (ponteggio-sessione-step '(gone) '(note "x")) '(gone)))
  (should (equal (ponteggio-sessione-step '(working) '(ready "s" nil)) '(working))))

(ert-deftest ponteggio-sessione-shows-what-one-reads ()
  (should (equal (ponteggio-test--shown ponteggio-test--turn)
                 (concat "\n> write a.txt\n> please\n"
                         "\nI write it.\n"
                         "\n[Write] {\"file_path\":\"a.txt\"}\n"
                         "  ! not granted\n"
                         "  # a warning\n"
                         "  ? Bash asks leave: y, or n\n" "  = yes\n"
                         "  ? Bash asks leave: y, or n\n" "  ! no\n"
                         "  + a.txt\n"
                         "\n[plan]\n  [x] read\n  [>] fix\n  [ ] test\n"
                         "\nDone.\n"
                         "\n! the turn failed\n"
                         "\n~ the session has ended\n")))
  ;; What a helper does is set aside, and what it replies comes back with it.
  (should (equal (ponteggio-test--shown '((helper "t-2" "Read calc.py")
                                          (aside "t-2" (use "Read" "")) (aside "t-2" (reply "so"))
                                          (aside "t-2" (ready "s" nil)) (helped "t-2" t "Line 2.")))
                 "\n[helper] Read calc.py\n  | [Read]\n  = helper: Line 2.\n"))
  ;; Of what a tool gave, the first line that says something.
  (should (equal (ponteggio-sessione-show '(result t "```console\n\n1\tdef add(a, b):\n```"))
                 "  = 1\tdef add(a, b):\n"))
  ;; What a tool is given is one line, and no longer than one reads.
  (should (equal (length (ponteggio-sessione-show `(use "Bash" ,(make-string 500 ?x))))
                 (length (concat "\n[Bash] " (make-string 160 ?x) "\n")))))

(sinopia-law-ert
 (sinopia-law 'ponteggio-sessione-a-reply-is-its-pieces
              "However a reply is cut in pieces, one reads the same."
              (list (sinopia-gen-list (sinopia-gen-string "ab\n")))
              (lambda (pieces)
                (let ((whole (apply #'concat pieces)))
                  (or (string-empty-p whole)
                      (equal (ponteggio-test--shown
                              (append (seq-map #'ponteggio-told-reply
                                               (seq-remove #'string-empty-p pieces))
                                      (list (ponteggio-told-done t))))
                             (ponteggio-test--shown (list (ponteggio-told-reply whole)
                                                          (ponteggio-told-done t)))))))))

(ert-deftest ponteggio-sessione-a-turn-begins-where-you-speak ()
  "The changes of the last turn are from what you said last: a quote is not that."
  (with-temp-buffer
    (ponteggio-sessione-mode)
    (let ((tell (lambda (&rest events)
                  (seq-do (lambda (event) (ponteggio-sessione-event (current-buffer) event))
                          events))))
      (funcall tell '(said "x") '(change "a" "pa") '(reply "> a quote\n> of a reply\n")
               '(change "b" "pb") '(done t))
      (should (equal (ponteggio-sessione-changes (current-buffer)) '("pa" "pb")))
      (funcall tell '(said "y") '(change "c" "pc") '(done t))
      (should (equal (ponteggio-sessione-changes (current-buffer)) '("pc")))
      (should (equal (ponteggio-sessione-changes (current-buffer) t) '("pa" "pb" "pc"))))))

(ert-deftest ponteggio-sessione-patch-is-the-lines-that-changed ()
  "The diff of a change: the lines that changed, and three around them."
  (let ((patch (lambda (old new)
                 (ponteggio-sessione--patch `((path . "f") (oldText . ,old) (newText . ,new)))))
        (numbered (lambda (letter changed)
                    (mapconcat (lambda (n) (if (equal n changed) "b5" (format "%s%d" letter n)))
                               (number-sequence 1 10) "\n"))))
    ;; One line of ten: where it is, not from the first.
    (should (equal (funcall patch (funcall numbered "a" nil) (funcall numbered "a" 5))
                   "--- f\n+++ f\n@@ -2,7 +2,7 @@\n a2\n a3\n a4\n-a5\n+b5\n a6\n a7\n a8\n"))
    ;; A line added, with what is around it.
    (should (equal (funcall patch "a1\na2\na3\na4\n" "a1\na2\nX\na3\na4\n")
                   "--- f\n+++ f\n@@ -1,4 +1,5 @@\n a1\n a2\n+X\n a3\n a4\n"))
    ;; A line taken away at the end.
    (should (equal (funcall patch "a1\na2\n" "a1\n")
                   "--- f\n+++ f\n@@ -1,2 +1,1 @@\n a1\n-a2\n"))
    ;; A file that was not there.
    (should (equal (funcall patch nil "x\ny\n") "--- f\n+++ f\n@@ -0,0 +1,2 @@\n+x\n+y\n"))))

;;;; The session, from the agent to the buffer

(ert-deftest ponteggio-sessione-tells-in-its-buffer ()
  "A session is opened as a tile, and a stand-in agent tells a turn in it.
The stand-in is test/sessione/agent.sh: it speaks ACP, and asks leave as an
agent asks it."
  (skip-unless (ponteggio-test--frame))
  (let* ((directory (file-name-as-directory (make-temp-file "work" t)))
         (stand-in (lambda (&rest more)
                     (list (cons 'stand-in
                                 (ponteggio-agent
                                  '("true") #'ponteggio-agent-plain-launch nil
                                  (ponteggio-session
                                   (append (list "sh" (expand-file-name "test/sessione/agent.sh"
                                                                        ponteggio-test--root))
                                           more)
                                   '(ready said reply use result note ask answered done end
                                           change)))))))
         (ponteggio-agents (funcall stand-in))
         (ponteggio-garzone-agent 'stand-in)
         (name (format "stand-in: %s" (file-name-nondirectory (directory-file-name directory))))
         (state (lambda () (buffer-local-value 'ponteggio-tile-state (get-buffer name))))
         (id (lambda () (nth 3 (buffer-local-value 'ponteggio-tile-what (get-buffer name)))))
         (text (lambda () (with-current-buffer name (buffer-string))))
         (is (lambda (wanted) (ponteggio-test--until (lambda () (equal (funcall state) wanted)))))
         (ready (lambda () (ponteggio-test--until
                            (lambda () (with-current-buffer name (ponteggio-sessione--client))))))
         (asked (concat "\n> write a.txt\n"
                        "\nI write it.\n"
                        "\n[Write] {\"file_path\":\"a.txt\",\"content\":\"hi\"}\n"
                        "  ? Write asks leave: y, a for always, or n\n"))
         (given (concat asked "  = yes\n" "  + a.txt\n" "  = written\n" "\nI wrote it.\n"))
         (denied (concat asked "  ! no\n" "  ! not granted\n" "\nI could not.\n")))
    (unwind-protect
        (ponteggio-test--on-frame
         nil
         (lambda ()
           (ponteggio-sessione directory)
           ;; What is read of a tile just opened is what it was opened with, and it has no id:
           ;; the agent gives it one when the session begins.
           (pcase-let ((`((tile ,tile ,_ (sessione ,agent ,folder ,nothing)))
                        (ponteggio-snapshot-tiles (ponteggio-pontata-read))))
             (should (equal (list tile agent folder nothing) (list name 'stand-in directory nil)))
             (should (equal (funcall state) '(idle)))
             (should (equal (and (funcall ready) t) t))
             (should (equal (funcall id) "s-1"))
             (should (equal (process-command (get-buffer-process name))
                            (list "sh" (expand-file-name "test/sessione/agent.sh"
                                                         ponteggio-test--root))))
             ;; The agent gives its modes, and one is chosen; one it has not, it says so.
             (with-current-buffer name
               (should (equal (seq-map (lambda (mode) (alist-get 'id mode)) ponteggio-sessione-modes)
                              '("auto" "default")))
               (ponteggio-sessione-set-mode "none")
               (ponteggio-sessione-set-mode "default"))
             (should (equal (ponteggio-test--until
                             (lambda () (and (string-search "# the mode is default" (funcall text)) t)))
                            t))
             (should (string-prefix-p "  # No such mode\n" (funcall text)))
             (with-current-buffer name (let ((inhibit-read-only t)) (erase-buffer)))
             ;; One writes something, in a buffer of its own, and says it: it works, and
             ;; then it asks leave, and waits.  What cannot be said is not lost.
             (with-current-buffer name
               (should-error (ponteggio-sessione-yes) :type 'user-error)
               (ponteggio-sessione-write))
             (with-current-buffer (format "*say: %s*" name)
               (insert "  \n ")
               (should-error (ponteggio-sessione-send) :type 'user-error)
               (should (equal (buffer-string) "  \n "))
               (erase-buffer)
               (insert "write a.txt\n")
               (ponteggio-sessione-send))
             (should-not (get-buffer (format "*say: %s*" name)))
             (should (equal (funcall state) '(working)))
             (with-current-buffer name
               (should-error (ponteggio-sessione-say "more") :type 'user-error))
             (should (equal (ponteggio-pontata-line (ponteggio-pontata-read)) (format "[%s*]" name)))
             (should (equal (funcall is '(waiting "Write")) t))
             (should (equal (ponteggio-pontata-line (ponteggio-pontata-read)) (format "[%s!]" name)))
             (should (equal (ponteggio-snapshot-waiting (ponteggio-pontata-read)) (list name)))
             (should (equal (funcall text) asked))
             ;; Leave is given: it works, the tool changes the file, and the turn ends.
             (with-current-buffer name (ponteggio-sessione-yes))
             (should (equal (funcall state) '(working)))
             (should (equal (funcall is '(idle)) t))
             (should (equal (funcall text) given))
             ;; The change of the turn is there to review, as a diff.
             (with-current-buffer name
               (should (equal (ponteggio-sessione-changes (current-buffer))
                              '("--- a.txt\n+++ a.txt\n@@ -0,0 +1,1 @@\n+hi\n")))
               (ponteggio-sessione-review))
             (with-current-buffer (format "*review: %s*" name)
               (should (equal (list major-mode buffer-read-only (buffer-string))
                              '(diff-mode t "--- a.txt\n+++ a.txt\n@@ -0,0 +1,1 @@\n+hi\n")))
               (kill-buffer))
             (with-current-buffer name
               (should-error (ponteggio-sessione-no) :type 'user-error))
             ;; The process ends: the session is gone, and nothing is said to nobody.
             (delete-process (get-buffer-process name))
             (should (equal (funcall is '(gone)) t))
             (should (equal (ponteggio-pontata-line (ponteggio-pontata-read)) (format "[%s~]" name)))
             (with-current-buffer name
               (should-error (ponteggio-sessione-say "more") :type 'user-error))
             ;; It is taken up again, in its buffer: what was read is there, and what the agent
             ;; tells again of the old turns is not read twice.
             (with-current-buffer name (ponteggio-garzone-again))
             (should (equal (and (funcall ready) t) t))
             (should (equal (funcall state) '(idle)))
             (should (equal (funcall text) (concat given "\n~ the session has ended\n")))
             ;; Leave is denied: the tool fails, the agent says so, and the turn ends.
             (with-current-buffer name
               (should-error (ponteggio-garzone-again) :type 'user-error)
               (ponteggio-sessione-say "write a.txt"))
             (should (equal (funcall is '(waiting "Write")) t))
             (with-current-buffer name (ponteggio-sessione-no))
             (should (equal (funcall is '(idle)) t))
             (should (equal (funcall text) (concat given "\n~ the session has ended\n" denied)))
             ;; A turn that changed nothing has nothing to review; the session has.
             (with-current-buffer name
               (should-error (ponteggio-sessione-review) :type 'user-error)
               (should (equal (length (ponteggio-sessione-changes (current-buffer) t)) 1)))
             ;; The turn is stopped while it asks: what it asks is answered so, and it ends.
             (with-current-buffer name
               (should-error (ponteggio-sessione-stop) :type 'user-error)
               (ponteggio-sessione-say "write a.txt"))
             (should (equal (funcall is '(waiting "Write")) t))
             (with-current-buffer name (ponteggio-sessione-stop))
             (should (equal (funcall is '(idle)) t))
             (should (equal (funcall text) (concat given "\n~ the session has ended\n" denied asked
                                                   "  ! no\n" "  # you stopped the turn\n")))
             ;; Leave for always: the agent is given its option for it.
             (with-current-buffer name (ponteggio-sessione-say "write a.txt"))
             (should (equal (funcall is '(waiting "Write")) t))
             (with-current-buffer name (ponteggio-sessione-always))
             (should (equal (funcall is '(idle)) t))
             (should (string-suffix-p (concat asked "  = yes, always\n" "  + a.txt\n" "  = written\n"
                                              "\nI wrote it.\n")
                                      (funcall text)))
             ;; The process ends while it asks: nothing is asked any more.
             (with-current-buffer name (ponteggio-sessione-say "write a.txt"))
             (should (equal (funcall is '(waiting "Write")) t))
             (delete-process (get-buffer-process name))
             (should (equal (funcall is '(gone)) t))
             (with-current-buffer name
               (should-error (ponteggio-sessione-yes) :type 'user-error))
             ;; An agent that cannot start: one reads that it ended.
             (let ((ponteggio-agents (funcall stand-in "fail")))
               (with-current-buffer name (ponteggio-garzone-again))
               (should (equal (ponteggio-test--until
                               (lambda () (and (string-search "  # Agent process ended"
                                                              (funcall text))
                                               (equal (funcall state) '(gone)))))
                              t))))))
      (when-let* ((buffer (get-buffer name)))
        (when-let* ((process (get-buffer-process buffer)))
          (set-process-query-on-exit-flag process nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(ert-deftest ponteggio-sessione-wants-an-agent-that-has-sessions ()
  (let ((ponteggio-agents (list (cons 'mute (ponteggio-agent '("true") #'list ponteggio-event-codec)))))
    (should-error (ponteggio-sessione-open "nobody" (ponteggio-what-sessione 'mute "/tmp/" nil))
                  :type 'user-error)
    (should-error (ponteggio-sessione-open "nobody" (ponteggio-what-sessione 'nobody "/tmp/" nil))
                  :type 'user-error)
    (should (equal (get-buffer "nobody") nil))))

;;;; The tools an agent is given

(ert-deftest ponteggio-strumenti-know-a-project-by-name-or-root ()
  (let ((roots '("/work/api/" "~/web/")))
    (should (equal (ponteggio-strumenti-root "api" roots) "/work/api/"))
    (should (equal (ponteggio-strumenti-root "/work/api" roots) "/work/api/"))
    (should (equal (ponteggio-strumenti-root "~/web" roots) "~/web/"))
    (should (equal (ponteggio-strumenti-root "work/api" roots) nil))
    (should (equal (ponteggio-strumenti-root "nobody" roots) nil))))

(ert-deftest ponteggio-strumenti-want-emacs-to-be-a-server ()
  (let ((server-process nil))
    (should (equal (ponteggio-strumenti-servers) []))))

(defun ponteggio-test--mcp (servers thunk)
  "Run the script of the one server of SERVERS as an agent does, and call THUNK.
THUNK is given TOOLS, the names of the tools served, and CALL: (CALL TOOL
ARGUMENTS) calls TOOL and gives the text it answers.  The script is ended after."
  (pcase-let* ((`[((name . "ponteggio") (command . ,command) (args . ,args)
                   (env . [((name . "PATH") (value . ,path))]))]
                servers)
               (output "")
               (process-environment (cons (concat "PATH=" path) process-environment))
               (script (make-process
                        :name "mcp" :connection-type 'pipe :noquery t
                        :command (append (list "bash" command) args nil)
                        :filter (lambda (_ chunk) (setq output (concat output chunk)))))
               (count 0)
               (send (lambda (method params)
                       (setq count (1+ count))
                       (process-send-string
                        script (concat (json-serialize `((jsonrpc . "2.0") (id . ,count)
                                                         (method . ,method) (params . ,params)))
                                       "\n"))
                       (ponteggio-test--until
                        (lambda () (string-search (format "\"id\":%d" count) output)))
                       (alist-get 'result
                                  (json-parse-string (car (last (split-string output "\n" t)))
                                                     :object-type 'alist)))))
    (unwind-protect
        (progn
          (funcall send "initialize" '((protocolVersion . "2025-06-18") (capabilities)
                                       (clientInfo (name . "t") (version . "0"))))
          (funcall thunk
                   (seq-map (lambda (tool) (alist-get 'name tool))
                            (alist-get 'tools (funcall send "tools/list" '())))
                   (lambda (tool arguments)
                     (alist-get 'text (aref (alist-get 'content
                                                       (funcall send "tools/call"
                                                                `((name . ,tool)
                                                                  (arguments . ,arguments))))
                                            0)))))
      (delete-process script))))

(ert-deftest ponteggio-strumenti-are-served-as-an-agent-calls-them ()
  "The script the agent runs, with what a session gives it: the projects, a space."
  (skip-unless (ponteggio-test--frame))
  (let* ((root (file-name-as-directory (make-temp-file "proj" t)))
         (name (ponteggio-space-name root))
         (project--list (list (list root))))
    (should
     (ponteggio-test--with-server
      (lambda ()
        (unwind-protect
            (ponteggio-test--mcp
             (ponteggio-strumenti-servers)
             (lambda (tools call)
               (should (equal tools '("spaces" "open-space")))
               (should (equal (funcall call "spaces" nil) (format "%s %s" name root)))
               (should (equal (funcall call "open-space" `((project . ,name)))
                              (format "The space of %s is open" name)))
               (should (equal (ponteggio-space-current) root))
               (should (string-search "No project nobody"
                                      (funcall call "open-space" '((project . "nobody")))))))
          (when (equal (ponteggio-space-current) root) (tab-bar-close-tab))
          (delete-directory root t)))))))

(ert-deftest ponteggio-sessione-goals-are-yours-and-the-agent-reaches-them ()
  "Goals set in a session; the agent reads them, and says one reached, with its tools."
  (let ((goals (lambda (events) (seq-reduce #'ponteggio-sessione-goals events nil))))
    (should (equal (funcall goals '((goal "a") (said "x") (goal "b") (reached "b") (reached "c")))
                   '(("a") ("b" . t))))
    ;; Two of the same text: the first not reached is.
    (should (equal (funcall goals '((goal "a") (goal "a") (reached "a") (reached "a") (reached "a")))
                   '(("a" . t) ("a" . t))))
    (should (equal (ponteggio-sessione-goals-line '(("a" . t) ("b"))) "Goals: [x] a · [ ] b"))
    (should (equal (ponteggio-sessione-goals-line nil) nil)))
  (with-temp-buffer
    (ponteggio-sessione-mode)
    (setq-local ponteggio-tile-what (ponteggio-what-sessione 'claude "/w/" nil))
    (setq-local ponteggio-sessione-key "ponteggio-test-goals")
    (should-error (ponteggio-sessione-goal " ") :type 'user-error)
    (ponteggio-sessione-goal "the tests pass")
    (ponteggio-sessione-goal "the docs say so")
    (should (equal header-line-format "Goals: [ ] the tests pass · [ ] the docs say so"))
    (should
     (ponteggio-test--with-server
      (lambda ()
        (unwind-protect
            (ponteggio-test--mcp
             (ponteggio-sessione--servers (current-buffer))
             (lambda (tools call)
               (should (equal tools '("spaces" "open-space" "goals" "goal-reached")))
               (should (equal (funcall call "goals" nil)
                              "1 [ ] the tests pass\n2 [ ] the docs say so"))
               (should (equal (funcall call "goal-reached" '((number . "2")))
                              "Goal 2 is reached: the docs say so"))
               (should (string-search "No goal 3" (funcall call "goal-reached" '((number . "3")))))
               (should (string-search "No goal 2.0" (funcall call "goal-reached" '((number . 2.0)))))
               (should (equal (funcall call "goals" nil)
                              "1 [ ] the tests pass\n2 [x] the docs say so"))))
          (mcp-server-lib-unregister-server "ponteggio-test-goals")))))
    (should (equal header-line-format "Goals: [ ] the tests pass · [x] the docs say so"))
    (should (equal (buffer-string)
                   (concat "\n[goal] the tests pass\n" "\n[goal] the docs say so\n"
                           "  = goal reached: the docs say so\n")))))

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
