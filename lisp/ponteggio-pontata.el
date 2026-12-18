;;; ponteggio-pontata.el --- Tiles on a frame: read, arrange, apply  -*- lexical-binding: t; -*-

;; Package-Requires: ((emacs "30.1") (sinopia "0.1.0"))

;;; Commentary:
;; A pontata is the band of a fresco painted from one level of the scaffold.  Here it is what a
;; frame shows of the work: tiles side by side, and behind them the ones that do not fit, the
;; reserve.  A tile is a buffer that asks for a place and says how many columns it needs at
;; least.  It also says what it is, and that is a sum: a buffer like any other, or a garzone, a
;; terminal where an agent works.  A tile where someone works has a state, and the state is a
;; sum too: idle, working, waiting for you, gone.  Here the state is only read and shown; how
;; it gets there is in `ponteggio-garzone'.
;;
;; A command reads, computes, and changes, and here the three are apart, as in `sinopia-edit'.
;; `ponteggio-pontata-read' reads the frame into a value.  A plan is a function from that
;; snapshot to the tiles in their new order.  `ponteggio-pontata-arrange' says which of them are
;; shown and how wide, and it is pure: a size and tiles in, a layout and a reserve out.  A
;; layout is a value too, the tree that `window-tree' gives, with a name and a size at each
;; leaf.  Nothing has changed yet.  `ponteggio-pontata-apply' is the only function that touches
;; the windows.
;;
;; What a layout means is said without a frame: `ponteggio-layout-denote', the place of each
;; leaf.  The law of `ponteggio-pontata-apply' is that the windows are where the meaning says,
;; and that reading them again gives the layout back.  So a plan is tested on values, and the
;; effect is tested once, for every command there will be.
;;
;; Nothing is kept here between one command and the next: Emacs keeps it.  Which buffers are
;; tiles, what they are and in which state is on the buffers, how the ones shown are is the
;; windows, and the order of the ones in reserve is the order of the buffers, where
;; `bury-buffer' puts one behind the others.
;; So what a command arranges is what the next one reads, and windows split by hand are read
;; like the others.
;; ponytail: one pontata for the whole Emacs; one for each tab when a tile says whose it is.
;; ponytail: a tile asks for columns only, and `ponteggio-pontata-arrange' makes one row; rows
;; and stacks when a frame is tall enough to want them.
;; ponytail: nothing is arranged again by itself, when a frame changes size or a tile is killed;
;; `ponteggio-arrange' does it when asked.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'sinopia-law)
(require 'sinopia-sum)

(defgroup ponteggio nil
  "Tiles on a frame, and who works in them."
  :group 'windows
  :prefix "ponteggio-")

(defcustom ponteggio-columns 80
  "The columns a tile needs at least, when `ponteggio-add' is not told."
  :type 'natnum
  :group 'ponteggio)

;;;; Tiles

;; What a tile is.  A buffer is any buffer: Emacs knows what is in it, and Ponteggio does not
;; ask.  A garzone is a terminal where an agent works: AGENT is its name, a symbol,
;; and FOLDER where it works.  A session is an agent without its terminal: ID is the session
;; it is, as the agent knows it.  It is what is needed to open it again.
;; ponytail: a review, a file when a degree asks for them.
(sinopia-defdata ponteggio-what
  (buffer)
  (garzone agent folder)
  (sessione agent folder id))

;; The state of a tile where someone works.  Idle: it has finished, or has not begun.  Working:
;; leave it.  Waiting: it cannot go on without you; TOOL is the name of what it asks leave to
;; use, or nil if it asks something else.  Gone: nobody is there any more.
(sinopia-defdata ponteggio-state
  (idle)
  (working)
  (waiting tool)
  (gone))

(defface ponteggio-waiting '((t :inherit warning))
  "The face of the mark of a tile that waits for you."
  :group 'ponteggio)

(defun ponteggio-state-mark (state)
  "The mark of STATE in a line: a character, or none.
A star for one that works, an exclamation mark for one that waits, a tilde for
one that is gone; nothing for one that is idle, or that has no state."
  (pcase state
    (`(working) "*")
    (`(waiting ,_) (propertize "!" 'face 'ponteggio-waiting))
    (`(gone) "~")
    (_ "")))

(defun ponteggio-tile (name columns &optional what)
  "The tile of the buffer named NAME, which needs COLUMNS columns at least.
WHAT says what the buffer is, a `ponteggio-what': a buffer like any other if
not given.  It is the list (tile NAME COLUMNS WHAT)."
  (let ((what (or what (ponteggio-what-buffer))))
    (if (and (stringp name) (natnump columns) (> columns 0)
             (funcall (sinopia-card-pred ponteggio-what) what))
        (list 'tile name columns what)
      (signal 'wrong-type-argument (list 'ponteggio-tile name columns what)))))

(defun ponteggio-tile-named (name tiles)
  "Those of TILES that are named NAME: one, or none."
  (seq-filter (pcase-lambda (`(tile ,its . ,_)) (equal its name)) tiles))

;;;; Layouts

(sinopia-defdata ponteggio-layout
  (leaf name columns rows)
  (row children)
  (stack children))

(defun ponteggio-layout-size (layout)
  "The size of LAYOUT, the list (COLUMNS ROWS).
A row is as wide as its children together and as tall as the first; a stack is
as wide as the first and as tall as its children together."
  (pcase-exhaustive layout
    (`(leaf ,_ ,columns ,rows) (list columns rows))
    (`(row ,children)
     (let ((sizes (seq-map #'ponteggio-layout-size children)))
       (list (apply #'+ (seq-map #'car sizes)) (cadr (car sizes)))))
    (`(stack ,children)
     (let ((sizes (seq-map #'ponteggio-layout-size children)))
       (list (car (car sizes)) (apply #'+ (seq-map #'cadr sizes)))))))

(defun ponteggio-layout-sound-p (layout)
  "Whether LAYOUT is one that a frame can be asked to show.
A leaf has a name and at least one cell.  A row has two children or more, none
of them a row, all as tall; a stack has two or more, none of them a stack, all
as wide.  It is the form `window-tree' gives, so that a layout is written in
one way only."
  (pcase layout
    (`(leaf ,name ,columns ,rows)
     (and (stringp name) (natnump columns) (natnump rows) (> columns 0) (> rows 0)))
    (`(,(and kind (or 'row 'stack)) ,children)
     (and (proper-list-p children)
          (cdr children)
          (seq-every-p (lambda (child)
                         (and (not (eq (car-safe child) kind)) (ponteggio-layout-sound-p child)))
                       children)
          (let ((across (seq-map (lambda (child)
                                   (funcall (if (eq kind 'row) #'cadr #'car)
                                            (ponteggio-layout-size child)))
                                 children)))
            (seq-every-p (lambda (extent) (= extent (car across))) across))))))

(defun ponteggio-layout-leaves (layout)
  "The names of the leaves of LAYOUT, from the left and from the top."
  (pcase-exhaustive layout
    (`(leaf ,name ,_ ,_) (list name))
    (`(,(or 'row 'stack) ,children) (seq-mapcat #'ponteggio-layout-leaves children))))

(defun ponteggio-layout-denote (layout &optional left top)
  "What LAYOUT means: where each leaf is.
A list with (NAME LEFT TOP RIGHT BOTTOM) for each leaf, in the order of
`ponteggio-layout-leaves', in cells as `window-edges' counts them.  LEFT and
TOP are where LAYOUT begins, zero if not given."
  (let ((left (or left 0))
        (top (or top 0)))
    (pcase-exhaustive layout
      (`(leaf ,name ,columns ,rows)
       (list (list name left top (+ left columns) (+ top rows))))
      (`(row ,children)
       (cdr (seq-reduce (pcase-lambda (`(,at . ,found) child)
                          (cons (+ at (car (ponteggio-layout-size child)))
                                (append found (ponteggio-layout-denote child at top))))
                        children
                        (list left))))
      (`(stack ,children)
       (cdr (seq-reduce (pcase-lambda (`(,at . ,found) child)
                          (cons (+ at (cadr (ponteggio-layout-size child)))
                                (append found (ponteggio-layout-denote child left at))))
                        children
                        (list top)))))))

;;;; Arranging

(defun ponteggio-pontata-count (columns tiles)
  "How many of TILES, from the first, are side by side in COLUMNS columns.
As many as fit, each with the columns it needs; and one at least, if there is
one, for a tile alone has the frame whatever it needs."
  (named-let next ((rest tiles) (left columns) (count 0))
    (pcase rest
      (`((tile ,_ ,needs . ,_) . ,others)
       (if (or (<= needs left) (zerop count))
           (next others (- left needs) (1+ count))
         count))
      (_ count))))

(defun ponteggio-pontata--widths (columns needs)
  "Share COLUMNS among windows that need NEEDS, a list of columns.
Each has what it needs, and what is left over in equal parts, the odd columns
to the first ones.  One that needs more than there is has what there is."
  (let ((count (length needs))
        (spare (- columns (apply #'+ needs))))
    (if (< spare 0)
        (list columns)
      (seq-map-indexed (lambda (need index)
                         (+ need (/ spare count) (if (< index (% spare count)) 1 0)))
                       needs))))

(defun ponteggio-pontata-arrange (size tiles)
  "Arrange TILES, in their order, in a frame of SIZE: the pair (LAYOUT . RESERVE).
SIZE is (COLUMNS ROWS).  LAYOUT shows the first tiles that fit side by side,
`ponteggio-pontata-count' of them, each as tall as the frame; RESERVE are the
others, in their order.  Without tiles LAYOUT is nil."
  (pcase-let* ((`(,columns ,rows) size)
               (count (ponteggio-pontata-count columns tiles))
               (shown (seq-take tiles count))
               (leaves (seq-mapn (pcase-lambda (`(tile ,name . ,_) width)
                                   (ponteggio-layout-leaf name width rows))
                                 shown
                                 (ponteggio-pontata--widths
                                  columns
                                  (seq-map (pcase-lambda (`(tile ,_ ,needs . ,_)) needs) shown)))))
    (cons (pcase leaves
            ('nil nil)
            (`(,only) only)
            (_ (ponteggio-layout-row leaves)))
          (seq-drop tiles count))))

;;;; Reading

(defvar-local ponteggio-tile-columns nil
  "The columns the buffer needs at least, if it is a tile; nil if it is not.
It is what makes a buffer a tile: `ponteggio-add' sets it, `ponteggio-remove'
takes it away, and `ponteggio-pontata-read' reads it.")

(defvar-local ponteggio-tile-what nil
  "What the buffer is, a `ponteggio-what'; nil for a buffer like any other.
Who opens the buffer sets it, as `ponteggio-garzone-open' does.")

(defvar-local ponteggio-tile-state nil
  "The state of who works in the buffer, a `ponteggio-state'; nil if nobody does.
It changes in `ponteggio-garzone-event', and only there.")

;; What a buffer is does not change with its mode.
(put 'ponteggio-tile-columns 'permanent-local t)
(put 'ponteggio-tile-what 'permanent-local t)
(put 'ponteggio-tile-state 'permanent-local t)

(cl-defstruct (ponteggio-snapshot
               (:constructor ponteggio-snapshot (&key size layout tiles selected states))
               (:copier nil))
  "What a command may know of the frame, as a value.
SIZE is (COLUMNS ROWS), what the windows have together.  LAYOUT is how they are.
TILES are the tiles there are: first those shown, from the left and from the
top, then the others, as `buffer-list' has them for the frame: the one seen
last first, and last the ones that were put behind.  SELECTED is the name of
the buffer one is on.  STATES has (NAME . STATE) for the tiles where someone
works."
  (size nil :read-only t)
  (layout nil :read-only t)
  (tiles nil :read-only t)
  (selected nil :read-only t)
  (states nil :read-only t))

(defun ponteggio-pontata--layout (tree)
  "The layout of TREE: a window, or a combination as `window-tree' gives it."
  (pcase-exhaustive tree
    ((pred windowp)
     (ponteggio-layout-leaf (buffer-name (window-buffer tree))
                            (window-total-width tree)
                            (window-total-height tree)))
    (`(,stacked ,_ . ,children)
     (funcall (if stacked #'ponteggio-layout-stack #'ponteggio-layout-row)
              (seq-map #'ponteggio-pontata--layout children)))))

(defun ponteggio-pontata-read ()
  "Read the selected frame into a snapshot.
This is where the windows and the tiles are read, and only here."
  (let* ((root (frame-root-window))
         (layout (ponteggio-pontata--layout (car (window-tree))))
         (buffers (seq-filter (lambda (buffer) (buffer-local-value 'ponteggio-tile-columns buffer))
                              (seq-uniq (append (seq-map #'get-buffer
                                                         (ponteggio-layout-leaves layout))
                                                (buffer-list (selected-frame)))))))
    (ponteggio-snapshot
     :size (list (window-total-width root) (window-total-height root))
     :layout layout
     :tiles (seq-map (lambda (buffer)
                       (ponteggio-tile (buffer-name buffer)
                                       (buffer-local-value 'ponteggio-tile-columns buffer)
                                       (buffer-local-value 'ponteggio-tile-what buffer)))
                     buffers)
     :selected (buffer-name (window-buffer (selected-window)))
     :states (seq-keep (lambda (buffer)
                         (let ((state (buffer-local-value 'ponteggio-tile-state buffer)))
                           (and state (cons (buffer-name buffer) state))))
                       buffers))))

(defun ponteggio-snapshot-shown (snapshot)
  "The tiles of SNAPSHOT that a window shows, in their order."
  (let ((leaves (ponteggio-layout-leaves (ponteggio-snapshot-layout snapshot))))
    (seq-filter (pcase-lambda (`(tile ,name . ,_)) (member name leaves))
                (ponteggio-snapshot-tiles snapshot))))

(defun ponteggio-snapshot-reserve (snapshot)
  "The tiles of SNAPSHOT that no window shows, in their order."
  (let ((leaves (ponteggio-layout-leaves (ponteggio-snapshot-layout snapshot))))
    (seq-remove (pcase-lambda (`(tile ,name . ,_)) (member name leaves))
                (ponteggio-snapshot-tiles snapshot))))

(defun ponteggio-snapshot-state (snapshot name)
  "The state of the tile named NAME in SNAPSHOT, or nil if nobody works there."
  (alist-get name (ponteggio-snapshot-states snapshot) nil nil #'equal))

(defun ponteggio-snapshot-waiting (snapshot)
  "The names of the tiles of SNAPSHOT that wait for you.
In the order of the tiles, from the one after the selected and around: so that
going to the first, again and again, goes to them all."
  (let* ((names (seq-map #'cadr (ponteggio-snapshot-tiles snapshot)))
         (at (seq-position names (ponteggio-snapshot-selected snapshot)))
         (around (if at (append (seq-drop names (1+ at)) (seq-take names (1+ at))) names)))
    (seq-filter (lambda (name) (eq (car (ponteggio-snapshot-state snapshot name)) 'waiting))
                around)))

(defun ponteggio-pontata-line (snapshot)
  "SNAPSHOT in a line: the tiles one sees in brackets, then the reserve.
As in \"[api* | web] docs!, tests\": each name with the mark of its state, as
`ponteggio-state-mark' gives it.  Without tiles it is the empty string."
  (let ((names (lambda (tiles separator)
                 (mapconcat (pcase-lambda (`(tile ,name . ,_))
                              (concat name
                                      (ponteggio-state-mark
                                       (ponteggio-snapshot-state snapshot name))))
                            tiles separator)))
        (reserve (ponteggio-snapshot-reserve snapshot)))
    (if (ponteggio-snapshot-tiles snapshot)
        (concat "[" (funcall names (ponteggio-snapshot-shown snapshot) " | ") "]"
                (if reserve " " "")
                (funcall names reserve ", "))
      "")))

;;;; Plans

(defun ponteggio-pontata-keep (snapshot)
  "The plan that leaves the tiles of SNAPSHOT as they are, and one where one is.
A plan gives (TILES . SELECTED): the tiles in their new order, and the name of
the one to be on."
  (cons (ponteggio-snapshot-tiles snapshot) (ponteggio-snapshot-selected snapshot)))

(defun ponteggio-pontata-first (name)
  "The plan that puts the tile named NAME first, and one on it."
  (lambda (snapshot)
    (let ((tiles (ponteggio-snapshot-tiles snapshot)))
      (cons (append (ponteggio-tile-named name tiles)
                    (seq-difference tiles (ponteggio-tile-named name tiles)))
            name))))

(defun ponteggio-pontata-last (name)
  "The plan that puts the tile named NAME last, and leaves one where one is.
Last is in the reserve, unless all the tiles fit."
  (lambda (snapshot)
    (let ((tiles (ponteggio-snapshot-tiles snapshot)))
      (cons (append (seq-difference tiles (ponteggio-tile-named name tiles))
                    (ponteggio-tile-named name tiles))
            (ponteggio-snapshot-selected snapshot)))))

(defun ponteggio-pontata-next (snapshot)
  "The plan that goes to the next tile that waits for you.
The first of `ponteggio-snapshot-waiting'.  If a window shows it, the tiles stay
in their order and one is on it; if it is in the reserve, it is put first.  If
no tile waits, it is `ponteggio-pontata-keep'."
  (pcase (ponteggio-snapshot-waiting snapshot)
    (`(,name . ,_)
     (if (ponteggio-tile-named name (ponteggio-snapshot-shown snapshot))
         (cons (ponteggio-snapshot-tiles snapshot) name)
       (funcall (ponteggio-pontata-first name) snapshot)))
    (_ (ponteggio-pontata-keep snapshot))))

;;;; The effect

(defun ponteggio-pontata--extent (layout side)
  "The columns of LAYOUT if SIDE is right, its rows if it is below."
  (pcase-let ((`(,columns ,rows) (ponteggio-layout-size layout)))
    (if (eq side 'right) columns rows)))

(defun ponteggio-pontata--fill (window layout)
  "Make WINDOW show LAYOUT, which is of its size, splitting it as LAYOUT says."
  (pcase-exhaustive layout
    (`(leaf ,name ,_ ,_) (set-window-buffer window name))
    (`(row ,children) (ponteggio-pontata--fill-each window children 'right))
    (`(stack ,children) (ponteggio-pontata--fill-each window children 'below))))

(defun ponteggio-pontata--fill-each (window layouts side)
  "Make WINDOW show LAYOUTS in turn, each on the SIDE of the one before."
  (pcase-exhaustive layouts
    (`(,only) (ponteggio-pontata--fill window only))
    (`(,first . ,rest)
     (let ((next (split-window window (ponteggio-pontata--extent first side) side)))
       (ponteggio-pontata--fill window first)
       (ponteggio-pontata--fill-each next rest side)))))

(defun ponteggio-pontata-apply (layout &optional selected reserve)
  "Make the windows of the frame be LAYOUT, and be on the leaf named SELECTED.
The frame is the selected one.  This is where the windows change, and only
here.  RESERVE are names of buffers: they go behind all the others, in their
order, where `ponteggio-pontata-read' finds them again.  Windows that already
are LAYOUT are left as they are.

LAYOUT is sound, of the size of the frame, and its leaves and RESERVE name
buffers there are: otherwise nothing changes, and it is
\(wrong-type-argument ponteggio-layout LAYOUT).  If something goes wrong
halfway the windows are put back as they were.  Without SELECTED, or if no
leaf has that name, one is on the first leaf."
  (let ((root (frame-root-window))
        (before (current-window-configuration)))
    (unless (and (ponteggio-layout-sound-p layout)
                 (equal (ponteggio-layout-size layout)
                        (list (window-total-width root) (window-total-height root)))
                 (seq-every-p #'get-buffer (append (ponteggio-layout-leaves layout) reserve)))
      (signal 'wrong-type-argument (list 'ponteggio-layout layout)))
    (condition-case failure
        ;; Splitting a window takes from that window only, and a new one is a sibling of the
        ;; one it was split from: so the tree that is made is the layout.
        (let ((window-combination-resize nil)
              (window-combination-limit nil)
              (first (frame-first-window)))
          (unless (equal layout (ponteggio-pontata--layout (car (window-tree))))
            (delete-other-windows first)
            (ponteggio-pontata--fill first layout))
          (select-window (or (and selected (get-buffer-window selected))
                             (frame-first-window))))
      (error
       (set-window-configuration before)
       (signal (car failure) (cdr failure))))
    ;; Each goes behind the ones before it: the last buried is the last of all.
    (seq-do (lambda (name) (bury-buffer (get-buffer name))) reserve)))

(defun ponteggio-pontata-command (plan)
  "Read the frame, compute, change it: PLAN is from the snapshot to the tiles.
What PLAN gives is (TILES . SELECTED), as `ponteggio-pontata-keep' says: the
tiles of the snapshot, in an order.  The answer is the layout the frame was
given, or nil if there are no tiles: then nothing changes."
  (pcase-let* ((snapshot (ponteggio-pontata-read))
               (`(,tiles . ,selected) (funcall plan snapshot))
               (`(,layout . ,reserve)
                (ponteggio-pontata-arrange (ponteggio-snapshot-size snapshot) tiles)))
    (and layout
         (progn (ponteggio-pontata-apply layout selected (seq-map #'cadr reserve))
                layout))))

;;;; Commands

;;;###autoload
(defun ponteggio-add (&optional columns)
  "Make the current buffer a tile, and put it first.
It needs COLUMNS columns at least: interactively the prefix argument, and
without it `ponteggio-columns'.  The tiles that no longer fit go to the
reserve, the last ones first."
  (interactive "P")
  (pcase-let ((`(tile ,name ,needs . ,_)
               (ponteggio-tile (buffer-name)
                               (if columns (prefix-numeric-value columns) ponteggio-columns))))
    (setq-local ponteggio-tile-columns needs)
    (ponteggio-pontata-command (ponteggio-pontata-first name))))

;;;###autoload
(defun ponteggio-remove ()
  "Make the current buffer no longer a tile, and arrange the others."
  (interactive)
  (kill-local-variable 'ponteggio-tile-columns)
  (ponteggio-pontata-command #'ponteggio-pontata-keep))

(defun ponteggio--names-table (names)
  "A completion table of NAMES, names of buffers, which keeps them in their order.
The order is the answer, so it is not sorted; and a tile is a buffer, for
whoever acts on what is completed."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        '(metadata (category . buffer)
                   (display-sort-function . identity)
                   (cycle-sort-function . identity))
      (complete-with-action action names string predicate))))

;;;###autoload
(defun ponteggio-show (name)
  "Put the tile named NAME first, and be on it.
Interactively it asks which: the ones in reserve come first."
  (interactive
   (let* ((snapshot (ponteggio-pontata-read))
          (names (seq-map #'cadr (append (ponteggio-snapshot-reserve snapshot)
                                         (ponteggio-snapshot-shown snapshot)))))
     (unless names
       (user-error "No tiles: `ponteggio-add' makes the current buffer one"))
     (list (completing-read (format-prompt "Tile" (car names))
                            (ponteggio--names-table names)
                            nil t nil nil (car names)))))
  (ponteggio-pontata-command (ponteggio-pontata-first name)))

;;;###autoload
(defun ponteggio-back ()
  "Put the tile one is on last: in the reserve, unless all the tiles fit."
  (interactive)
  (ponteggio-pontata-command (ponteggio-pontata-last (buffer-name))))

;;;###autoload
(defun ponteggio-arrange ()
  "Arrange the tiles again, in the order they are in.
For when the frame has changed size, or the windows were split by hand."
  (interactive)
  (unless (ponteggio-pontata-command #'ponteggio-pontata-keep)
    (user-error "No tiles: `ponteggio-add' makes the current buffer one")))

;;;###autoload
(defun ponteggio-next ()
  "Go to the next tile that waits for you, and say so if none does.
A tile in the reserve is put first; one that a window shows stays where it is."
  (interactive)
  (let ((snapshot (ponteggio-pontata-read)))
    (pcase (ponteggio-snapshot-waiting snapshot)
      ('nil (message "No tile waits for you"))
      ;; The only one that waits is the one one is on: nothing would move, so it is said.
      ((and `(,name) (guard (equal name (ponteggio-snapshot-selected snapshot))))
       (message "Only this tile waits for you"))
      (_ (ponteggio-pontata-command #'ponteggio-pontata-next)))))

(defvar-keymap ponteggio-command-map
  :doc "The commands of Ponteggio, to bind to a prefix."
  "n" #'ponteggio-next
  "a" #'ponteggio-add
  "r" #'ponteggio-remove
  "s" #'ponteggio-show
  "b" #'ponteggio-back
  "=" #'ponteggio-arrange)

(defconst ponteggio--line '(:eval (ponteggio-pontata-line (ponteggio-pontata-read)))
  "What `ponteggio-mode' adds to the mode line.")

(defvar-keymap ponteggio-mode-map
  :doc "The keys of `ponteggio-mode': none, until one binds a prefix to the commands.
As in (keymap-set ponteggio-mode-map \"C-c p\" ponteggio-command-map).  The
keys of a mode come before the ones of a buffer, so they are heard also in a
terminal, where the other keys go to who works there.")

;;;###autoload
(define-minor-mode ponteggio-mode
  "Show the pontata in the mode line: the tiles one sees, then the reserve.
Each name has the mark of its state, if someone works there.  The keys are
those of `ponteggio-mode-map'."
  :global t
  :group 'ponteggio
  :keymap ponteggio-mode-map
  (setq global-mode-string
        (append (remove ponteggio--line (or global-mode-string (list "")))
                (and ponteggio-mode (list ponteggio--line)))))

;;;; For the laws

(defun ponteggio-gen-size ()
  "A generator of sizes (COLUMNS ROWS), of a cell at least."
  (sinopia-gen-map (pcase-lambda (`(,columns ,rows)) (list (1+ (* 9 columns)) (1+ (* 3 rows))))
                   (sinopia-gen-tuple (list (sinopia-gen-nat) (sinopia-gen-nat)))))

(defun ponteggio-gen-tiles ()
  "A generator of tiles with their own names, needing few columns or many."
  (sinopia-gen-map (lambda (needs)
                     (seq-map-indexed (lambda (need index)
                                        (ponteggio-tile (format "tile-%d" index)
                                                        (1+ (* 5 need))))
                                      needs))
                   (sinopia-gen-list (sinopia-gen-nat))))

(defun ponteggio-gen-layout (columns rows &optional least path within)
  "A generator of sound layouts of COLUMNS by ROWS.
Each leaf has a name of its own, and none is smaller than LEAST, a size:
\(10 4) if not given, what Emacs lets a window be.  PATH is where the names
begin, and WITHIN the kind of the layout this one is a child of: they are for
the generator itself."
  (pcase-let* ((`(,narrow ,short) (or least '(10 4)))
               (path (or path "w"))
               (room (lambda (kind extent smallest)
                       (and (< (length path) 5) (not (eq within kind)) (>= extent (* 2 smallest))
                            (list kind))))
               ;; Where to cut EXTENT so that both parts are of SMALLEST at least.
               (cut (lambda (extent smallest)
                      (sinopia-gen-map
                       (lambda (n) (+ smallest (% (* 7 n) (- extent smallest smallest -1))))
                       (sinopia-gen-nat))))
               ;; A row is a first child that is not a row, and then what is left: if that is
               ;; a row its children are of this one, so that a row has two children or many.
               (join (lambda (kind)
                       (pcase-lambda (`(,one ,other))
                         (list kind
                               (cons one (if (eq (car other) kind) (cadr other) (list other)))))))
               (child (lambda (columns rows letter within)
                        (ponteggio-gen-layout columns rows least (concat path letter) within))))
    (sinopia-gen-bind
     (sinopia-gen-element (append '(leaf)
                                  (funcall room 'row columns narrow)
                                  (funcall room 'stack rows short)))
     (lambda (kind)
       (pcase-exhaustive kind
         ('leaf (lambda (_seed _size) (ponteggio-layout-leaf path columns rows)))
         ('row (sinopia-gen-bind
                (funcall cut columns narrow)
                (lambda (at)
                  (sinopia-gen-map (funcall join 'row)
                                   (sinopia-gen-tuple
                                    (list (funcall child at rows "a" 'row)
                                          (funcall child (- columns at) rows "b" nil)))))))
         ('stack (sinopia-gen-bind
                  (funcall cut rows short)
                  (lambda (at)
                    (sinopia-gen-map (funcall join 'stack)
                                     (sinopia-gen-tuple
                                      (list (funcall child columns at "a" 'stack)
                                            (funcall child columns (- rows at) "b" nil))))))))))))

(provide 'ponteggio-pontata)
;;; ponteggio-pontata.el ends here
