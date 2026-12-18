# Ponteggio

Tessere su un frame di Emacs, e chi ci lavora: più agenti alla volta, ognuno nel suo buffer, e
tu che vedi chi lavora e chi ti aspetta. Dentro Emacs, anche da terminale; niente server e niente
browser.

Il ponteggio sta davanti alla parete: regge chi lavora, e a lavoro finito si smonta. Una
*pontata* è la fascia d'affresco dipinta da un suo piano.

```elisp
;; Una tessera è un buffer che chiede un posto, e dice quante colonne gli servono.
(ponteggio-tile "api" 80)                                ; ⇒ (tile "api" 80)

;; Disporre è una funzione pura: una misura e le tessere, una disposizione e la riserva.
(ponteggio-pontata-arrange
 '(200 50) (list (ponteggio-tile "api" 80) (ponteggio-tile "web" 80) (ponteggio-tile "docs" 80)))
;; ⇒ ((row ((leaf "api" 100 50) (leaf "web" 100 50))) (tile "docs" 80))

;; Che cosa vuol dire una disposizione si dice senza un frame.
(ponteggio-layout-denote '(row ((leaf "api" 100 50) (leaf "web" 100 50))))
;; ⇒ (("api" 0 0 100 50) ("web" 100 0 200 50))

;; Un comando è un piano, puro, e un solo punto dove le finestre cambiano.
(ponteggio-pontata-command (ponteggio-pontata-first "docs"))
```

## L'idea

Lo spunto è [DreamCoder](https://www.masteringemacs.org/article/announcing-dreamcoder): riquadri
che si dispongono da soli, quelli che non ci stanno messi da parte, un colpo d'occhio su chi lavora.
Qui le finestre sono quelle di Emacs, e ciò che là fa un solver qui è una funzione con le sue leggi.

1. **La disposizione è un valore.** Leggi, calcola, applica, come in
   [Sinopia](https://github.com/avit-io/sinopia): `ponteggio-pontata-read` legge il frame,
   `ponteggio-pontata-arrange` dispone, `ponteggio-pontata-apply` è la sola a toccare le finestre.
2. **Lo stato lo tiene Emacs.** Quali buffer sono tessere è un segno sui buffer, come stanno sono
   le finestre, l'ordine della riserva è l'ordine dei buffer. Le finestre divise a mano si leggono
   come le altre.
3. **Ci si arriva per gradi.** Ciò che si avvolge è l'agente che oggi gira nel suo terminale. Il
   primo grado, che è questo, non sa che cosa sia un agente.

Il disegno, con le firme, le leggi, i gradi e i limiti, è in [docs/design.org](docs/design.org).

## Usarlo

```elisp
(require 'ponteggio)
(keymap-global-set "C-c p" ponteggio-command-map)
(ponteggio-mode 1)        ; la pontata nella mode line: [api | web] docs
```

| Tasto     | Comando             | Che cosa fa                                                         |
|-----------|---------------------|---------------------------------------------------------------------|
| `C-c p a` | `ponteggio-add`     | il buffer diventa una tessera, in testa; col prefisso, le sue colonne |
| `C-c p s` | `ponteggio-show`    | porta in testa una tessera: prima propone quelle in riserva          |
| `C-c p b` | `ponteggio-back`    | la tessera su cui stai va in coda: in riserva, se non ci stanno tutte |
| `C-c p r` | `ponteggio-remove`  | il buffer non è più una tessera                                      |
| `C-c p =` | `ponteggio-arrange` | ridispone: dopo aver cambiato misura al frame, o diviso a mano       |

Una tessera chiede `ponteggio-columns` colonne, 80 se non le dici altro. Le tessere si vedono
affiancate finché ci stanno, e ciò che avanza si divide fra loro; le altre aspettano in riserva,
vive. In 200 colonne due tessere da 80 ne hanno 100 l'una, e la terza aspetta.

## Con Claude Code

Ponteggio esegue `claude`, non lo sostituisce: il ciclo resta quello di Claude Code, e così
l'abbonamento (Pro, Max) funziona come in un terminale qualunque, perché è un terminale qualunque.

1. In un emulatore di terminale di Emacs (`eat`, `vterm`) lancia `claude` nel progetto.
2. `C-c p a`: quel buffer è una tessera.
3. Un altro progetto, un altro terminale, un'altra tessera. Quelle che non ci stanno vanno in
   riserva, e `C-c p s` le richiama.

Due cose da sapere, entrambe dalla documentazione di Claude Code: se l'Emacs da cui parte ha
`ANTHROPIC_API_KEY` nell'ambiente, la sessione può usare quella chiave e non l'abbonamento
(`/status` lo dice); e più sessioni in parallelo consumano lo stesso limite del piano. Che cosa
l'abbonamento permette e che cosa no, e che cosa ne segue per i gradi successivi (la spia dagli
hook, le sessioni strutturate, i permessi), è in
[docs/design.org](docs/design.org#con-claude-code-e-labbonamento-max).

## Provarlo

Serve Emacs 30.1 o più recente, e Sinopia: un clone accanto a questo, o `SINOPIA=…` la sua radice.

```
make test       # le leggi, come test di ERT: anche quelle dell'effetto, sul frame del batch
make compile    # nessun avviso passa
nix flake check # tutto, da zero
```

Il `flake.lock` non c'è ancora: il primo `nix flake check` lo scrive, ed è da tenere.

## Averlo in Emacs

Con Nix, il flake dà un overlay che aggiunge `ponteggio`, e Sinopia con lui, ai pacchetti di ogni
Emacs:

```nix
inputs.ponteggio.url = "github:avit-io/ponteggio";
# nixpkgs.overlays = [ ponteggio.overlays.default ];
emacs.pkgs.withPackages (epkgs: [ epkgs.ponteggio ])
```

Senza Nix bastano le due `lisp/` nel `load-path`.

## I gradi

| Grado | Che cosa                                               | Stato            |
|-------|--------------------------------------------------------|------------------|
| 1     | la pontata: tessere, disposizione, riserva             | qui              |
| 2     | la spia: chi lavora e chi aspetta, dagli hook          | disegnato        |
| 3     | la sessione: eventi invece di un terminale             | disegnato        |
| 4     | i permessi come effetti di Sinopia; la revisione       | disegnato        |
| 5     | il ciclo in casa                                       | solo con chiave API |

## I parenti

- [Sinopia](https://github.com/avit-io/sinopia): la libreria su cui è scritto (le somme, le leggi
  come test) e il controllo delle «parti buone», che Ponteggio rispetta.
- [Intonaco](https://github.com/avit-io/intonaco): il metodo, nucleo puro ed effetto al bordo.
