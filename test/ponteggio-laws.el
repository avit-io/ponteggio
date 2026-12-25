;;; ponteggio-laws.el --- The laws of design.org, as tests  -*- lexical-binding: t; -*-

;;; Commentary:
;; Capitolato wrote it from design.org: a law changes there, and not here.
;; Its words are functions of who requires this, and begin with `yard-'.
;;
;; Beside the words and the cases there has to be:
;; - `yard-which-and-it-says-which', of work, file: the which that the law says there is.
;; - `yard-which-nothing-else-does', of work: the which that the law says there is.

;;; Code:

(require 'ert)
(require 'seq)
(require 'sinopia-law)

(defun ponteggio-laws ()
  "The laws of design.org."
  (list
   (sinopia-law
    'garzone-is-who-was-opened/it-is-what-was-asked
    "Id, agente, cantiere, canale e worktree sono sempre quelli con cui è stato aperto."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (yard-there-p yard garzone)
          (equal (yard-who yard garzone) (yard-asked yard garzone))
        'beside)))
   (sinopia-law
    'garzone-is-who-was-opened/no-two-have-one-id
    "Id, agente, cantiere, canale e worktree sono sempre quelli con cui è stato aperto."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone))
    (lambda (yard garzone other)
      (if (and (not (equal garzone other)) (yard-there-p yard garzone) (yard-there-p yard other))
          (not (yard-one-id-p yard garzone other))
        'beside)))
   (sinopia-law
    'garzone-is-who-was-opened/there-is-nobody-else
    "Id, agente, cantiere, canale e worktree sono sempre quelli con cui è stato aperto."
    (list (yard-gen-yard))
    (lambda (yard) (equal (yard-strangers yard) 0)))
   (sinopia-law
    'garzone-works-in-its-worktree/in-the-worktree
    "Lavora nel worktree, se ne ha uno, o nel cantiere, e coi programmi del cantiere."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (yard-has-worktree-p yard garzone)
          (equal (yard-works-in yard garzone) (yard-worktree yard garzone))
        'beside)))
   (sinopia-law
    'garzone-works-in-its-worktree/or-in-the-space
    "Lavora nel worktree, se ne ha uno, o nel cantiere, e coi programmi del cantiere."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (and (yard-there-p yard garzone) (not (yard-has-worktree-p yard garzone)))
          (equal (yard-works-in yard garzone) (yard-space yard garzone))
        'beside)))
   (sinopia-law
    'garzone-works-in-its-worktree/with-the-programs-of-the-space
    "Lavora nel worktree, se ne ha uno, o nel cantiere, e coi programmi del cantiere."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (yard-has-programs-p yard garzone)
          (equal (yard-programs-of yard garzone) (yard-space yard garzone))
        'beside)))
   (sinopia-law
    'garzone-rename-changes-only-the-name/it-has-the-new-name
    "Rinominare cambia il nome e nient'altro, prima o dopo un evento è lo stesso."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-name))
    (lambda (yard garzone new)
      (if (yard-there-p yard garzone)
          (equal (yard-name (yard-rename yard garzone new) garzone) new)
        'beside)))
   (sinopia-law
    'garzone-rename-changes-only-the-name/nothing-else-of-it-changes
    "Rinominare cambia il nome e nient'altro, prima o dopo un evento è lo stesso."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-name))
    (lambda (yard garzone new)
      (if (yard-there-p yard garzone)
          (equal (yard-unnamed (yard-rename yard garzone new) garzone) (yard-unnamed yard garzone))
        'beside)))
   (sinopia-law
    'garzone-rename-changes-only-the-name/the-others-do-not-change
    "Rinominare cambia il nome e nient'altro, prima o dopo un evento è lo stesso."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone) (yard-gen-name))
    (lambda (yard garzone other new)
      (if (not (equal garzone other))
          (equal (yard-look (yard-rename yard garzone new) other) (yard-look yard other))
        'beside)))
   (sinopia-law
    'garzone-rename-changes-only-the-name/before-or-after-is-the-same
    "Rinominare cambia il nome e nient'altro, prima o dopo un evento è lo stesso."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone) (yard-gen-name) (yard-gen-news))
    (lambda (yard garzone anyone new news)
      (equal (yard-look (yard-tells (yard-rename yard garzone new) garzone news) anyone)
             (yard-look (yard-rename (yard-tells yard garzone news) garzone new) anyone))))
   (sinopia-law
    'garzone-again-keeps-who-it-is/it-is-who-it-was
    "Rilanciare conserva id, nome, agente, cantiere e canale."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone))
    (lambda (yard garzone anyone)
      (equal (yard-who (yard-again yard garzone) anyone) (yard-who yard anyone))))
   (sinopia-law
    'garzone-again-keeps-who-it-is/it-has-its-name
    "Rilanciare conserva id, nome, agente, cantiere e canale."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone))
    (lambda (yard garzone anyone)
      (equal (yard-name (yard-again yard garzone) anyone) (yard-name yard anyone))))
   (sinopia-law
    'garzone-again-keeps-who-it-is/it-is-one-run-more
    "Rilanciare conserva id, nome, agente, cantiere e canale."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (yard-there-p yard garzone)
          (equal (yard-runs (yard-again yard garzone) garzone) (+ (yard-runs yard garzone) 1))
        'beside)))
   (sinopia-law
    'garzone-old-run-tells-nothing
    "Un evento di un avvio passato non cambia niente."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone) (yard-gen-news))
    (lambda (yard garzone anyone news)
      (if (yard-there-p yard garzone)
          (equal (yard-look (yard-tells-late (yard-again yard garzone) garzone news) anyone)
                 (yard-look (yard-again yard garzone) anyone))
        'beside)))
   (sinopia-law
    'garzone-tells-only-of-itself
    "L'evento di un garzone non cambia gli altri."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone) (yard-gen-news))
    (lambda (yard garzone other news)
      (if (not (equal garzone other))
          (equal (yard-look (yard-tells yard garzone news) other) (yard-look yard other))
        'beside)))
   (sinopia-law
    'ponteggio-sessione-waits-when-something-is-asked
    "Aspetta quando qualcosa è chiesto e senza risposta, e solo allora."
    (list (yard-gen-events))
    (lambda (events)
      (eq (not (yard-waits-p (yard-state events))) (not (yard-asks-p (yard-open events))))))
   (sinopia-law
    'ponteggio-sessione-is-not-idle-while-a-helper-works
    "Non è fermo finché un aiutante non è tornato."
    (list (yard-gen-events))
    (lambda (events)
      (if (yard-helped-p (yard-open events)) (not (equal (yard-state events) yard-idle)) 'beside)))
   (sinopia-law
    'the-last-helper-back-leaves-it-idle
    "Se il turno era già finito, quando torna l'ultimo aiutante è fermo."
    (list (yard-gen-events))
    (lambda (events)
      (if (and (not (equal (yard-state events) yard-gone))
               (null (yard-open (append events (list yard-back)))))
          (equal (yard-state (append events (list yard-back))) yard-idle)
        'beside)))
   (sinopia-law
    'ponteggio-sessione-is-in-a-turn-from-what-you-say-to-its-end/at-first-there-is-none
    "Un turno va da ciò che dici alla sua fine."
    (list)
    (lambda nil (not (yard-turn-p (yard-open nil)))))
   (sinopia-law
    'ponteggio-sessione-is-in-a-turn-from-what-you-say-to-its-end/it-begins-when-you-speak
    "Un turno va da ciò che dici alla sua fine."
    (list (yard-gen-events) (yard-gen-order))
    (lambda (events order) (yard-turn-p (yard-open (append events (list (yard-says order)))))))
   (sinopia-law
    'ponteggio-sessione-is-in-a-turn-from-what-you-say-to-its-end/nothing-else-begins-it
    "Un turno va da ciò che dici alla sua fine."
    (list (yard-gen-events) (yard-gen-event))
    (lambda (events event)
      (if (and (not (yard-turn-p (yard-open events))) (not (yard-speaks-p event)))
          (not (yard-turn-p (yard-open (append events (list event)))))
        'beside)))
   (sinopia-law
    'ponteggio-sessione-is-in-a-turn-from-what-you-say-to-its-end/it-ends-with-what-closes-it
    "Un turno va da ciò che dici alla sua fine."
    (list (yard-gen-events) (yard-gen-event))
    (lambda (events event)
      (if (and (yard-turn-p (yard-open events)) (yard-closes-p event))
          (not (yard-turn-p (yard-open (append events (list event)))))
        'beside)))
   (sinopia-law
    'ponteggio-sessione-is-in-a-turn-from-what-you-say-to-its-end/nothing-else-ends-it
    "Un turno va da ciò che dici alla sua fine."
    (list (yard-gen-events) (yard-gen-event))
    (lambda (events event)
      (if (and (yard-turn-p (yard-open events)) (not (yard-closes-p event)))
          (yard-turn-p (yard-open (append events (list event))))
        'beside)))
   (sinopia-law
    'state-ready-begins-again/it-is-idle
    "Dopo ready è fermo, e niente è aperto."
    (list (yard-gen-events))
    (lambda (events) (equal (yard-state (append events (list yard-ready))) yard-idle)))
   (sinopia-law
    'state-ready-begins-again/nothing-is-open
    "Dopo ready è fermo, e niente è aperto."
    (list (yard-gen-events))
    (lambda (events) (null (yard-open (append events (list yard-ready))))))
   (sinopia-law
    'known-reply-is-its-pieces
    "Di una risposta a pezzi si sa ciò che si sa dell'intera, e niente di quella prima."
    (list (yard-gen-events) (yard-gen-pieces))
    (lambda (events pieces)
      (if (not (null pieces))
          (equal (yard-answer (append events (cons yard-note (yard-replies pieces))))
                 (yard-first-line (yard-whole pieces)))
        'beside)))
   (sinopia-law
    'known-is-of-this-turn/nothing-else-is-left
    "Quando gli parli, di prima restano solo gli obiettivi e la modalità."
    (list (yard-gen-events) (yard-gen-order))
    (lambda (events order) (null (yard-rest (append events (list (yard-says order)))))))
   (sinopia-law
    'known-is-of-this-turn/the-goals-are-left
    "Quando gli parli, di prima restano solo gli obiettivi e la modalità."
    (list (yard-gen-events) (yard-gen-order))
    (lambda (events order)
      (equal (yard-goals (append events (list (yard-says order)))) (yard-goals events))))
   (sinopia-law
    'known-is-of-this-turn/the-mode-is-left
    "Quando gli parli, di prima restano solo gli obiettivi e la modalità."
    (list (yard-gen-events) (yard-gen-order))
    (lambda (events order)
      (equal (yard-mode (append events (list (yard-says order)))) (yard-mode events))))
   (sinopia-law
    'known-is-of-this-turn/what-you-said-is-known-until-you-speak
    "Quando gli parli, di prima restano solo gli obiettivi e la modalità."
    (list (yard-gen-events) (yard-gen-order) (yard-gen-later))
    (lambda (events order later)
      (if (yard-silent-p later)
          (equal (yard-said (append events (cons (yard-says order) later))) order)
        'beside)))
   (sinopia-law
    'state-gone-closes-everything/it-is-gone
    "Dopo end niente è aperto, e ciò che arriva tardi non lo riporta al lavoro."
    (list (yard-gen-events) (yard-gen-late))
    (lambda (events late)
      (if (not (yard-revives-p late))
          (equal (yard-state (append events (cons yard-end late))) yard-gone)
        'beside)))
   (sinopia-law
    'state-gone-closes-everything/nothing-is-open
    "Dopo end niente è aperto, e ciò che arriva tardi non lo riporta al lavoro."
    (list (yard-gen-events) (yard-gen-late))
    (lambda (events late)
      (if (not (yard-revives-p late))
          (null (yard-open (append events (cons yard-end late))))
        'beside)))
   (sinopia-law
    'finished-is-what-you-missed/who-is-shown-has-none
    "Ha • chi ha smesso di lavorare senza che si vedesse, e da allora non si è visto; e nessun
altro."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (yard-shown-p yard garzone) (not (yard-missed-p yard garzone)) 'beside)))
   (sinopia-law
    'finished-is-what-you-missed/who-works-has-none
    "Ha • chi ha smesso di lavorare senza che si vedesse, e da allora non si è visto; e nessun
altro."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (yard-works-p yard garzone) (not (yard-missed-p yard garzone)) 'beside)))
   (sinopia-law
    'finished-is-what-you-missed/who-stops-unseen-has-it
    "Ha • chi ha smesso di lavorare senza che si vedesse, e da allora non si è visto; e nessun
altro."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-ending))
    (lambda (yard garzone ending)
      (if (and (yard-works-p yard garzone)
               (not (yard-shown-p yard garzone))
               (not (yard-works-p (yard-stops yard garzone ending) garzone)))
          (yard-missed-p (yard-stops yard garzone ending) garzone)
        'beside)))
   (sinopia-law
    'finished-is-what-you-missed/who-stops-while-you-look-has-none
    "Ha • chi ha smesso di lavorare senza che si vedesse, e da allora non si è visto; e nessun
altro."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-ending))
    (lambda (yard garzone ending)
      (if (and (yard-works-p yard garzone) (yard-shown-p yard garzone))
          (not (yard-missed-p (yard-stops yard garzone ending) garzone))
        'beside)))
   (sinopia-law
    'finished-is-what-you-missed/who-starts-again-has-none
    "Ha • chi ha smesso di lavorare senza che si vedesse, e da allora non si è visto; e nessun
altro."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (yard-there-p yard garzone)
          (not (yard-missed-p (yard-again yard garzone) garzone))
        'beside)))
   (sinopia-law
    'finished-is-what-you-missed/who-has-it-keeps-it
    "Ha • chi ha smesso di lavorare senza che si vedesse, e da allora non si è visto; e nessun
altro."
    (list (yard-gen-yard) (yard-gen-step) (yard-gen-garzone))
    (lambda (yard step garzone)
      (if (and (yard-missed-p yard garzone)
               (yard-there-p (yard-happens yard step) garzone)
               (not (yard-works-p (yard-happens yard step) garzone))
               (not (yard-shown-p (yard-happens yard step) garzone))
               (not (yard-restarts-p yard step garzone)))
          (yard-missed-p (yard-happens yard step) garzone)
        'beside)))
   (sinopia-law
    'finished-is-what-you-missed/nobody-else-gets-it
    "Ha • chi ha smesso di lavorare senza che si vedesse, e da allora non si è visto; e nessun
altro."
    (list (yard-gen-yard) (yard-gen-step) (yard-gen-garzone))
    (lambda (yard step garzone)
      (if (and (not (yard-missed-p yard garzone)) (not (yard-works-p yard garzone)))
          (not (yard-missed-p (yard-happens yard step) garzone))
        'beside)))
   (sinopia-law
    'finished-goes-when-seen/it-is-taken-away
    "Vederlo toglie il suo •, e non cambia nient'altro, né di lui né degli altri."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (yard-missed-p yard garzone)
          (not (yard-missed-p (yard-see yard garzone) garzone))
        'beside)))
   (sinopia-law
    'finished-goes-when-seen/the-others-keep-it
    "Vederlo toglie il suo •, e non cambia nient'altro, né di lui né degli altri."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone))
    (lambda (yard garzone other)
      (if (and (not (equal garzone other)) (yard-missed-p yard other))
          (yard-missed-p (yard-see yard garzone) other)
        'beside)))
   (sinopia-law
    'finished-goes-when-seen/nobody-gets-it
    "Vederlo toglie il suo •, e non cambia nient'altro, né di lui né degli altri."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone))
    (lambda (yard garzone anyone)
      (if (not (yard-missed-p yard anyone))
          (not (yard-missed-p (yard-see yard garzone) anyone))
        'beside)))
   (sinopia-law
    'finished-goes-when-seen/nothing-else-changes
    "Vederlo toglie il suo •, e non cambia nient'altro, né di lui né degli altri."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone))
    (lambda (yard garzone anyone)
      (equal (yard-look (yard-see yard garzone) anyone) (yard-look yard anyone))))
   (sinopia-law
    'finished-is-not-a-preview/passing-over-takes-none-away
    "Passarci sopra mentre scegli un buffer non toglie niente; sceglierlo sì."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (yard-missed-p yard garzone) (yard-missed-p (yard-preview yard) garzone) 'beside)))
   (sinopia-law
    'finished-is-not-a-preview/the-one-you-choose-is-seen
    "Passarci sopra mentre scegli un buffer non toglie niente; sceglierlo sì."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone)
      (if (yard-missed-p yard garzone)
          (not (yard-missed-p (yard-choose yard garzone) garzone))
        'beside)))
   (sinopia-law
    'finished-is-not-a-preview/the-ones-you-pass-over-are-not
    "Passarci sopra mentre scegli un buffer non toglie niente; sceglierlo sì."
    (list (yard-gen-yard) (yard-gen-garzone) (yard-gen-garzone))
    (lambda (yard garzone other)
      (if (and (not (equal garzone other)) (yard-missed-p yard other))
          (yard-missed-p (yard-choose yard garzone) other)
        'beside)))
   (sinopia-law
    'finished-is-not-a-preview/nothing-is-left-behind
    "Passarci sopra mentre scegli un buffer non toglie niente; sceglierlo sì."
    (list (yard-gen-yard))
    (lambda (yard) (not (yard-listens-p (yard-preview yard)))))
   (sinopia-law
    'finished-is-not-a-preview/nor-when-you-choose
    "Passarci sopra mentre scegli un buffer non toglie niente; sceglierlo sì."
    (list (yard-gen-yard) (yard-gen-garzone))
    (lambda (yard garzone) (not (yard-listens-p (yard-choose yard garzone)))))
   (sinopia-law
    'answer-in-the-terminal-is-heard/it-works-as-soon-as-you-answer
    "Il tasto con cui rispondi nel terminale chiude la richiesta, prima di ogni hook; gli altri
non cambiano niente."
    (list (yard-gen-terminal) (yard-gen-key))
    (lambda (terminal key)
      (if (and (yard-asking-p terminal) (yard-responds-p key))
          (equal (yard-how (yard-press terminal key)) yard-working)
        'beside)))
   (sinopia-law
    'answer-in-the-terminal-is-heard/it-asks-no-more
    "Il tasto con cui rispondi nel terminale chiude la richiesta, prima di ogni hook; gli altri
non cambiano niente."
    (list (yard-gen-terminal) (yard-gen-key))
    (lambda (terminal key)
      (if (yard-responds-p key) (not (yard-asking-p (yard-press terminal key))) 'beside)))
   (sinopia-law
    'answer-in-the-terminal-is-heard/what-is-known-stays
    "Il tasto con cui rispondi nel terminale chiude la richiesta, prima di ogni hook; gli altri
non cambiano niente."
    (list (yard-gen-terminal) (yard-gen-key))
    (lambda (terminal key) (equal (yard-known (yard-press terminal key)) (yard-known terminal))))
   (sinopia-law
    'answer-in-the-terminal-is-heard/another-key-changes-nothing
    "Il tasto con cui rispondi nel terminale chiude la richiesta, prima di ogni hook; gli altri
non cambiano niente."
    (list (yard-gen-terminal) (yard-gen-key))
    (lambda (terminal key)
      (if (not (yard-responds-p key)) (equal (yard-press terminal key) terminal) 'beside)))
   (sinopia-law
    'answer-in-the-terminal-is-heard/who-asks-nothing-hears-no-answer
    "Il tasto con cui rispondi nel terminale chiude la richiesta, prima di ogni hook; gli altri
non cambiano niente."
    (list (yard-gen-terminal) (yard-gen-key))
    (lambda (terminal key)
      (if (not (yard-asking-p terminal)) (equal (yard-press terminal key) terminal) 'beside)))
   (sinopia-law
    'answer-in-the-terminal-is-heard/the-next-hook-does-not-notice
    "Il tasto con cui rispondi nel terminale chiude la richiesta, prima di ogni hook; gli altri
non cambiano niente."
    (list (yard-gen-terminal) (yard-gen-key) (yard-gen-hook))
    (lambda (terminal key hook)
      (if (yard-moves-on-p hook)
          (equal (yard-reports (yard-press terminal key) hook) (yard-reports terminal hook))
        'beside)))
   (sinopia-law
    'compacting-changes-nothing
    "Quando l'agente riassume la conversazione il turno non finisce e non comincia: chi lavora
lavora ancora, chi è fermo è fermo."
    (list (yard-gen-terminal))
    (lambda (terminal) (equal (yard-reports terminal yard-compacting) terminal)))
   (sinopia-law
    'an-edit-is-told-once/an-edit-is-one-change
    "Una modifica di un file è raccontata una volta sola, tutta, per quanti punti ne cambi."
    (list (yard-gen-edit))
    (lambda (edit) (equal (length (yard-told-of edit)) 1)))
   (sinopia-law
    'an-edit-is-told-once/an-edit-told-is-the-one-made
    "Una modifica di un file è raccontata una volta sola, tutta, per quanti punti ne cambi."
    (list (yard-gen-edit))
    (lambda (edit)
      (equal (yard-patched (yard-told-of edit) (yard-old-lines edit)) (yard-new-lines edit))))
   (sinopia-law
    'the-patch-is-right-to-the-last-character
    "Applicata al vecchio, la patch dà il nuovo fino all'ultimo carattere, anche se cambia solo
l'a capo in fondo."
    (list (yard-gen-text) (yard-gen-text))
    (lambda (before after)
      (if (not (equal before yard-empty))
          (equal (yard-applied (yard-patch before after) before) after)
        'beside)))
   (sinopia-law
    'opening-is-in-the-project-you-chose
    "Dopo C-x p p si apre nel progetto scelto, da qualunque posto."
    (list (yard-gen-place) (yard-gen-folder) (yard-gen-opening))
    (lambda (place project opening) (equal (yard-opens-in place project opening) project)))
   (sinopia-law
    'a-helper-that-writes-breaks-no-reply
    "Una risposta si legge di seguito anche se intanto un aiutante scrive la sua, che non si
mostra."
    (list (yard-gen-events) (yard-gen-later))
    (lambda (events later)
      (equal (yard-read (append events (cons yard-aside later)))
             (yard-read (append events later)))))
   (sinopia-law
    'the-goals-are-read-as-you-wrote-them
    "In cima al buffer gli obiettivi si leggono come li hai scritti."
    (list (yard-gen-texts))
    (lambda (texts) (equal (yard-on-top texts) texts)))
   (sinopia-law
    'the-goal-reached-is-the-one-said
    "Raggiunto è l'obiettivo di cui l'agente dice il numero, e nessun altro, anche se due sono
uguali."
    (list (yard-gen-texts) (yard-gen-number))
    (lambda (texts number) (equal (yard-reached texts number) (yard-only texts number))))
   (sinopia-law
    'what-you-write-is-for-who-you-write-to/another-finds-nothing
    "Ciò che scrivi e non dici è per quel garzone: lo ritrovi anche se cambia nome, e chi prende
il suo nome non lo trova."
    (list (yard-gen-way))
    (lambda (way) (equal (yard-found-for-the-other way) yard-empty)))
   (sinopia-law
    'what-you-write-is-for-who-you-write-to/it-is-still-there
    "Ciò che scrivi e non dici è per quel garzone: lo ritrovi anche se cambia nome, e chi prende
il suo nome non lo trova."
    (list (yard-gen-way))
    (lambda (way) (if (yard-is-there-p way) (equal (yard-found-again way) yard-written) 'beside)))
   (sinopia-law
    'what-you-write-is-for-who-you-write-to/it-says-who-it-is-for
    "Ciò che scrivi e non dici è per quel garzone: lo ritrovi anche se cambia nome, e chi prende
il suo nome non lo trova."
    (list (yard-gen-way))
    (lambda (way)
      (if (yard-is-there-p way) (equal (yard-addressed way) (yard-called way)) 'beside)))
   (sinopia-law
    'review-is-what-yours-has-not/what-is-shown-gives-his
    "Mostra ogni file che il garzone ha cambiato, e tutto ciò che ne ha cambiato. Un file che da
te è già uguale non c'è, e nemmeno ciò che git ignora."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (yard-reviewed-p work file)
          (equal (yard-with-review work file (yard-parted work file)) (yard-his work file))
        'beside)))
   (sinopia-law
    'review-is-what-yours-has-not/what-is-not-shown-you-have
    "Mostra ogni file che il garzone ha cambiato, e tutto ciò che ne ha cambiato. Un file che da
te è già uguale non c'è, e nemmeno ciò che git ignora."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (not (yard-reviewed-p work file))
               (not (yard-ignored-p work file))
               (not (equal (yard-his work file) (yard-parted work file))))
          (equal (yard-his work file) (yard-yours work file))
        'beside)))
   (sinopia-law
    'review-is-what-yours-has-not/what-you-have-is-not-shown
    "Mostra ogni file che il garzone ha cambiato, e tutto ciò che ne ha cambiato. Un file che da
te è già uguale non c'è, e nemmeno ciò che git ignora."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (equal (yard-his work file) (yard-yours work file))
          (not (yard-reviewed-p work file))
        'beside)))
   (sinopia-law
    'review-is-what-yours-has-not/what-is-as-it-was-is-not-shown
    "Mostra ogni file che il garzone ha cambiato, e tutto ciò che ne ha cambiato. Un file che da
te è già uguale non c'è, e nemmeno ciò che git ignora."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (equal (yard-his work file) (yard-parted work file))
          (not (yard-reviewed-p work file))
        'beside)))
   (sinopia-law
    'review-is-what-yours-has-not/what-git-ignores-is-not-shown
    "Mostra ogni file che il garzone ha cambiato, e tutto ciò che ne ha cambiato. Un file che da
te è già uguale non c'è, e nemmeno ciò che git ignora."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file) (if (yard-ignored-p work file) (not (yard-reviewed-p work file)) 'beside)))
   (sinopia-law
    'review-is-empty-once-yours/nothing-is-left
    "Quando prendi i suoi commit non c'è più niente da guardare, anche se poi vai avanti tu."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (yard-has-commits-p work) (equal (yard-his work file) (yard-committed work file)))
          (not (yard-reviewed-p (yard-take-commits work) file))
        'beside)))
   (sinopia-law
    'review-is-empty-once-yours/nor-when-you-go-on
    "Quando prendi i suoi commit non c'è più niente da guardare, anche se poi vai avanti tu."
    (list (yard-gen-work) (yard-gen-file) (yard-gen-file) (yard-gen-content))
    (lambda (work file other content)
      (if (and (yard-has-commits-p work) (equal (yard-his work file) (yard-committed work file)))
          (not (yard-reviewed-p (yard-you-write (yard-take-commits work) other content) file))
        'beside)))
   (sinopia-law
    'review-is-not-of-others/what-he-never-touched-is-not-shown
    "Ciò che hai fatto tu intanto non c'è, neanche se il garzone si riallinea a te: un file che
lui non ha toccato non compare, e di uno che avete toccato tutti e due si vede solo la sua
parte."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (not (yard-touched-p work file)) (not (yard-reviewed-p work file)) 'beside)))
   (sinopia-law
    'review-is-not-of-others/nor-once-he-realigns
    "Ciò che hai fatto tu intanto non c'è, neanche se il garzone si riallinea a te: un file che
lui non ha toccato non compare, e di uno che avete toccato tutti e due si vede solo la sua
parte."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (not (yard-touched-p work file))
          (not (yard-reviewed-p (yard-realign work) file))
        'beside)))
   (sinopia-law
    'review-is-not-of-others/then-it-starts-from-yours
    "Ciò che hai fatto tu intanto non c'è, neanche se il garzone si riallinea a te: un file che
lui non ha toccato non compare, e di uno che avete toccato tutti e due si vede solo la sua
parte."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (equal (yard-yours work file) (yard-you-saved work file))
               (yard-reviewed-p (yard-realign work) file))
          (equal (yard-with-review (yard-realign work) file (yard-you-saved work file))
                 (yard-his (yard-realign work) file))
        'beside)))
   (sinopia-law
    'review-changes-nothing/it-is-all-as-it-was
    "Guardare non cambia niente, né da te né da lui: i file, ciò che è pronto per un commit, i
rami."
    (list (yard-gen-work))
    (lambda (work) (equal (yard-both (yard-review work)) (yard-both work))))
   (sinopia-law
    'bring-is-what-you-looked-at/what-you-left-is-his
    "Arriva ciò che ~=~ mostra, e nient'altro. Un file che tu non hai toccato diventa il suo."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (yard-brings-p work)
               (yard-reviewed-p work file)
               (equal (yard-yours work file) (yard-parted work file)))
          (equal (yard-yours (yard-bring work) file) (yard-his work file))
        'beside)))
   (sinopia-law
    'bring-is-what-you-looked-at/what-is-not-reviewed-stays
    "Arriva ciò che ~=~ mostra, e nient'altro. Un file che tu non hai toccato diventa il suo."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (not (yard-reviewed-p work file))
          (equal (yard-yours (yard-bring work) file) (yard-yours work file))
        'beside)))
   (sinopia-law
    'bring-keeps-what-you-changed/your-lines-are-there
    "Se avete cambiato tutti e due lo stesso file ci sono le tue modifiche e le sue: ogni riga
che hai aggiunto c'è ancora, e sotto la tua il resto è com'è da lui."
    (list (yard-gen-work) (yard-gen-file) (yard-gen-line))
    (lambda (work file line)
      (if (and (yard-has-line-p (yard-yours work file) line)
               (not (yard-has-line-p (yard-parted work file) line)))
          (yard-has-line-p (yard-yours (yard-bring work) file) line)
        'beside)))
   (sinopia-law
    'bring-keeps-what-you-changed/under-your-line-is-his
    "Se avete cambiato tutti e due lo stesso file ci sono le tue modifiche e le sue: ogni riga
che hai aggiunto c'è ancora, e sotto la tua il resto è com'è da lui."
    (list (yard-gen-work) (yard-gen-file) (yard-gen-line))
    (lambda (work file line)
      (if (and (yard-brings-p work)
               (yard-reviewed-p work file)
               (not (yard-has-line-p (yard-parted work file) line))
               (not (yard-has-line-p (yard-his work file) line))
               (equal (yard-yours work file) (yard-above (yard-parted work file) line)))
          (equal (yard-yours (yard-bring work) file) (yard-above (yard-his work file) line))
        'beside)))
   (sinopia-law
    'bring-is-all-or-nothing/one-is-enough
    "Basta un file che lo ferma, e non cambia niente: né un file, né il punto da cui si riparte.
E dice quale."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file) (if (yard-blocks-p work file) (not (yard-brings-p work)) 'beside)))
   (sinopia-law
    'bring-is-all-or-nothing/then-no-file-changes
    "Basta un file che lo ferma, e non cambia niente: né un file, né il punto da cui si riparte.
E dice quale."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (not (yard-brings-p work))
          (equal (yard-yours (yard-bring work) file) (yard-yours work file))
        'beside)))
   (sinopia-law
    'bring-is-all-or-nothing/nor-does-where-you-parted
    "Basta un file che lo ferma, e non cambia niente: né un file, né il punto da cui si riparte.
E dice quale."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (not (yard-brings-p work))
          (equal (yard-parted (yard-bring work) file) (yard-parted work file))
        'beside)))
   (sinopia-law
    'bring-is-all-or-nothing/and-it-says-which
    "Basta un file che lo ferma, e non cambia niente: né un file, né il punto da cui si riparte.
E dice quale."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (yard-reviewed-p work file) (not (yard-brings-p work)))
          (let ((which (yard-which-and-it-says-which work file))) (yard-blocks-p work which))
        'beside)))
   (sinopia-law
    'bring-stops-only-for-a-reason/the-same-place-does
    "Lo ferma una riga su cui vi scontrate, un file che non hai salvato, un file a metà di un
conflitto. Non lo fermano due modifiche lontane, né un file che ha toccato uno solo, né uno che
non si porta."
    (list (yard-gen-work) (yard-gen-file) (yard-gen-line) (yard-gen-line))
    (lambda (work file your-line his-line)
      (if (and (not (equal your-line his-line))
               (not (yard-ignored-p work file))
               (equal (yard-yours work file) (yard-below (yard-parted work file) your-line))
               (equal (yard-his work file) (yard-below (yard-parted work file) his-line)))
          (yard-blocks-p work file)
        'beside)))
   (sinopia-law
    'bring-stops-only-for-a-reason/what-is-not-saved-does
    "Lo ferma una riga su cui vi scontrate, un file che non hai salvato, un file a metà di un
conflitto. Non lo fermano due modifiche lontane, né un file che ha toccato uno solo, né uno che
non si porta."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (yard-reviewed-p work file) (yard-unsaved-p work file))
          (yard-blocks-p work file)
        'beside)))
   (sinopia-law
    'bring-stops-only-for-a-reason/what-is-half-merged-does
    "Lo ferma una riga su cui vi scontrate, un file che non hai salvato, un file a metà di un
conflitto. Non lo fermano due modifiche lontane, né un file che ha toccato uno solo, né uno che
non si porta."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (yard-reviewed-p work file) (yard-half-merged-p work file))
          (yard-blocks-p work file)
        'beside)))
   (sinopia-law
    'bring-stops-only-for-a-reason/two-far-lines-do-not
    "Lo ferma una riga su cui vi scontrate, un file che non hai salvato, un file a metà di un
conflitto. Non lo fermano due modifiche lontane, né un file che ha toccato uno solo, né uno che
non si porta."
    (list (yard-gen-work) (yard-gen-file) (yard-gen-line) (yard-gen-line) (yard-gen-line))
    (lambda (work file your-line his-line between)
      (if (and (not (yard-unsaved-p work file))
               (not (yard-half-merged-p work file))
               (yard-has-line-p (yard-parted work file) between)
               (not (yard-has-line-p (yard-parted work file) your-line))
               (not (yard-has-line-p (yard-parted work file) his-line))
               (equal (yard-yours work file) (yard-above (yard-parted work file) your-line))
               (equal (yard-his work file) (yard-below (yard-parted work file) his-line)))
          (not (yard-blocks-p work file))
        'beside)))
   (sinopia-law
    'bring-stops-only-for-a-reason/nor-does-who-is-alone
    "Lo ferma una riga su cui vi scontrate, un file che non hai salvato, un file a metà di un
conflitto. Non lo fermano due modifiche lontane, né un file che ha toccato uno solo, né uno che
non si porta."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (not (yard-unsaved-p work file))
               (not (yard-half-merged-p work file))
               (equal (yard-yours work file) (yard-parted work file)))
          (not (yard-blocks-p work file))
        'beside)))
   (sinopia-law
    'bring-stops-only-for-a-reason/nor-what-is-not-reviewed
    "Lo ferma una riga su cui vi scontrate, un file che non hai salvato, un file a metà di un
conflitto. Non lo fermano due modifiche lontane, né un file che ha toccato uno solo, né uno che
non si porta."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (not (yard-reviewed-p work file)) (not (yard-blocks-p work file)) 'beside)))
   (sinopia-law
    'bring-again-brings-the-rest/they-part-again-there
    "Portato una volta, è portato: ~=~ è vuoto, anche dopo il tuo commit, e se lui corregge
arriva solo la correzione. Se invece rimetti un file com'era, il suo lavoro lì è di nuovo da
portare."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (yard-brings-p work) (not (yard-ignored-p work file)))
          (equal (yard-parted (yard-bring work) file) (yard-his work file))
        'beside)))
   (sinopia-law
    'bring-again-brings-the-rest/your-commit-does-not-move-it
    "Portato una volta, è portato: ~=~ è vuoto, anche dopo il tuo commit, e se lui corregge
arriva solo la correzione. Se invece rimetti un file com'era, il suo lavoro lì è di nuovo da
portare."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file) (equal (yard-parted (yard-you-commit work) file) (yard-parted work file))))
   (sinopia-law
    'bring-again-brings-the-rest/what-you-throw-away-is-there-again
    "Portato una volta, è portato: ~=~ è vuoto, anche dopo il tuo commit, e se lui corregge
arriva solo la correzione. Se invece rimetti un file com'era, il suo lavoro lì è di nuovo da
portare."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (yard-brings-p work)
               (yard-reviewed-p work file)
               (equal (yard-yours work file) (yard-parted work file)))
          (yard-reviewed-p (yard-you-write (yard-bring work) file (yard-yours work file)) file)
        'beside)))
   (sinopia-law
    'bring-is-only-in-your-files/the-history-is-as-it-was
    "Cambiano i tuoi file, e basta: il commit lo fai tu. Lui non si accorge di niente."
    (list (yard-gen-work))
    (lambda (work) (equal (yard-history (yard-bring work)) (yard-history work))))
   (sinopia-law
    'bring-is-only-in-your-files/his-is-as-it-was
    "Cambiano i tuoi file, e basta: il commit lo fai tu. Lui non si accorge di niente."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file) (equal (yard-his (yard-bring work) file) (yard-his work file))))
   (sinopia-law
    'bring-shows-in-emacs/what-is-open-is-read-again
    "Un file che hai aperto è ciò che c'è ora sul disco. Uno in cui stavi scrivendo non si
tocca."
    (list (yard-gen-work) (yard-gen-file) (yard-gen-line))
    (lambda (work file line)
      (if (and (yard-brings-p work)
               (yard-reviewed-p work file)
               (yard-opened-p work file)
               (yard-has-line-p (yard-yours (yard-bring work) file) line))
          (equal (yard-in-emacs (yard-bring work) file) (yard-yours (yard-bring work) file))
        'beside)))
   (sinopia-law
    'bring-shows-in-emacs/what-you-were-writing-stays
    "Un file che hai aperto è ciò che c'è ora sul disco. Uno in cui stavi scrivendo non si
tocca."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (yard-unsaved-p work file)
          (equal (yard-in-emacs (yard-bring work) file) (yard-in-emacs work file))
        'beside)))
   (sinopia-law
    'clean-loses-nothing-unsaid/a-file-that-goes-was-said
    "Ciò che va via, un file o un commit, è stato detto. Anche un file che git ignora."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (yard-cleans-p work)
               (not (yard-kept-so-p (yard-clean work) file (yard-his work file))))
          (yard-listed-p work file)
        'beside)))
   (sinopia-law
    'clean-loses-nothing-unsaid/a-commit-that-goes-was-counted
    "Ciò che va via, un file o un commit, è stato detto. Anche un file che git ignora."
    (list (yard-gen-work) (yard-gen-commit))
    (lambda (work commit)
      (if (and (yard-has-p work commit) (not (yard-has-p (yard-clean work) commit)))
          (yard-counted-p work commit)
        'beside)))
   (sinopia-law
    'clean-says-only-what-goes/what-you-have-is-not-said
    "Un file che da te è uguale non si perde, e nemmeno ciò che è in un commit che resta: su un
altro ramo, tuo o mandato altrove."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (equal (yard-his work file) (yard-yours work file))
          (not (yard-listed-p work file))
        'beside)))
   (sinopia-law
    'clean-says-only-what-goes/nor-what-is-in-a-commit-that-stays
    "Un file che da te è uguale non si perde, e nemmeno ciò che è in un commit che resta: su un
altro ramo, tuo o mandato altrove."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file)
      (if (and (equal (yard-his work file) (yard-committed work file))
               (not (yard-counted-p work (yard-last-commit work))))
          (not (yard-listed-p work file))
        'beside)))
   (sinopia-law
    'clean-says-only-what-goes/a-commit-that-stays-is-not-counted
    "Un file che da te è uguale non si perde, e nemmeno ciò che è in un commit che resta: su un
altro ramo, tuo o mandato altrove."
    (list (yard-gen-work) (yard-gen-commit))
    (lambda (work commit)
      (if (and (yard-cleans-p work) (yard-has-p (yard-clean work) commit))
          (not (yard-counted-p work commit))
        'beside)))
   (sinopia-law
    'clean-leaves-only-yours/nothing-of-it-is-there
    "Di quel lavoro non resta niente: la cartella, il ramo che ha avuto, quello su cui è. Ciò
che è tuo resta com'era."
    (list (yard-gen-work))
    (lambda (work) (if (yard-cleans-p work) (not (yard-still-there-p (yard-clean work))) 'beside)))
   (sinopia-law
    'clean-leaves-only-yours/your-files-are-as-they-were
    "Di quel lavoro non resta niente: la cartella, il ramo che ha avuto, quello su cui è. Ciò
che è tuo resta com'era."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file) (equal (yard-yours (yard-clean work) file) (yard-yours work file))))
   (sinopia-law
    'clean-leaves-only-yours/your-history-is-as-it-was
    "Di quel lavoro non resta niente: la cartella, il ramo che ha avuto, quello su cui è. Ciò
che è tuo resta com'era."
    (list (yard-gen-work))
    (lambda (work) (equal (yard-your-history (yard-clean work)) (yard-your-history work))))
   (sinopia-law
    'clean-stops-if-you-write-there/what-you-write-there-stops-it
    "Se hai aperto un suo file e non l'hai salvato, si ferma e lo dice. Niente altro lo ferma."
    (list (yard-gen-work) (yard-gen-file))
    (lambda (work file) (if (yard-being-written-p work file) (not (yard-cleans-p work)) 'beside)))
   (sinopia-law
    'clean-stops-if-you-write-there/nothing-else-does
    "Se hai aperto un suo file e non l'hai salvato, si ferma e lo dice. Niente altro lo ferma."
    (list (yard-gen-work))
    (lambda (work)
      (if (not (yard-cleans-p work))
          (let ((which (yard-which-nothing-else-does work))) (yard-being-written-p work which))
        'beside)))
   (sinopia-law
    'clean-stops-if-you-write-there/then-it-is-all-as-it-was
    "Se hai aperto un suo file e non l'hai salvato, si ferma e lo dice. Niente altro lo ferma."
    (list (yard-gen-work))
    (lambda (work)
      (if (not (yard-cleans-p work))
          (equal (yard-both (yard-clean work)) (yard-both work))
        'beside)))
   (sinopia-law
    'a-command-that-fails-is-said-to-fail
    "Un comando finito male è detto finito male, anche se non ha scritto niente: che non si è
trovato niente lo dice chi cerca."
    (list (yard-gen-code) (yard-gen-printed))
    (lambda (code printed) (if (not (equal code 0)) (yard-said-to-fail-p code printed) 'beside)))
   (sinopia-law
    'what-is-found-is-as-it-is-in-the-file
    "Di ciò che cerca, il modello legge le righe come sono nel file: di suo c'è solo il nome del
file, accorciato."
    (list (yard-gen-lines))
    (lambda (lines) (equal (yard-found lines) lines)))))

(defun ponteggio-laws-ert (law)
  "Make LAW a test: it holds, and it speaks of one case in 20 at least.
One that speaks of less is green for nothing: the cases are to be made better."
  (let ((name (sinopia-law-name law))
        (says (lambda (&rest case)
                (list (pcase (ignore-errors (apply (sinopia-law-prop law) case))
                        ('nil (list 'counterexample case))
                        ('beside 'beside))))))
    (ert-set-test
     name
     (make-ert-test
      :name name
      :documentation (sinopia-law-doc law)
      :body (lambda ()
              (let ((tally (sinopia-law-tally law says)))
                (when-let* ((found (seq-find #'consp (seq-map #'car tally))))
                  (ert-fail (cons name found)))
                (when (> (alist-get 'beside tally 0) 95)
                  (ert-fail (list name 'speaks-of-too-few-cases)))))))))

(provide 'ponteggio-laws)
;; Local Variables:
;; byte-compile-warnings: (not unresolved free-vars)
;; End:
;;; ponteggio-laws.el ends here
