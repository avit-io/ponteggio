# Ponteggio

Tessere su un frame di Emacs, e chi ci lavora: più agenti alla volta, ognuno nel suo terminale, e
tu che vedi chi lavora e chi ti aspetta. Dentro Emacs, anche da terminale; niente browser.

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

;; Disporre si chiede: un piano, puro, e un solo punto dove le finestre cambiano.
(ponteggio-pontata-command #'ponteggio-pontata-keep)

;; Chi lavora in una tessera ha uno stato, e lo stato dopo un evento è una funzione.
(ponteggio-garzone-step '(working) '(permission "Bash"))   ; ⇒ (waiting "Bash")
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
   primo grado non sa che cosa sia un agente; il secondo lo fa partire e lo ascolta.

La guida, per usarlo: <https://avit-io.github.io/ponteggio/> (in `guida/`, `make site`). Il disegno, con le firme, le leggi, i gradi e i limiti, è in [docs/design.org](docs/design.org).

## Usarlo

```elisp
(require 'ponteggio)
(keymap-set ponteggio-mode-map "C-c p" ponteggio-command-map)
(ponteggio-mode 1)        ; la pontata nella mode line: [api* | web] docs!
```

I tasti stanno nella mappa del modo, non in quella globale: così si sentono anche dentro un
terminale, dove gli altri tasti vanno a chi ci lavora.

| Tasto     | Comando             | Che cosa fa                                                           |
|-----------|---------------------|-----------------------------------------------------------------------|
| `C-c p p` | `ponteggio-space` | va allo spazio di un progetto, un tab con le sue tessere, e lo apre se non c'è |
| `C-c p t` | `ponteggio-terminal` | va al terminale del progetto, una shell come tessera, e lo apre se non c'è; col prefisso, un altro |
| `C-c p l` | `ponteggio-send` | manda la riga, o la regione, al terminale del progetto; col prefisso chiede a quale garzone |
| `C-c p g` | `ponteggio-garzone` | apre un terminale con l'agente in una cartella, come tessera accanto, e ci va; col prefisso chiede quale agente |
| `C-c p S` | `ponteggio-sessione` | apre una sessione: l'agente senza terminale, in un buffer che si legge |
| `C-c p G` | `ponteggio-garzone-again` | rilancia l'agente della tessera, quando è uscito; una sessione riprende |
| `C-c p n` | `ponteggio-next`    | va alla prossima tessera che ti aspetta                               |
| `C-c p a` | `ponteggio-add`     | il buffer diventa una tessera; col prefisso, le sue colonne           |
| `C-c p s` | `ponteggio-show`    | va a una tessera: prima propone quelle che non si vedono              |
| `C-c p r` | `ponteggio-remove`  | il buffer non è più una tessera                                       |
| `C-c p =` | `ponteggio-arrange` | dispone le tessere affiancate, e il buffer in cui sei: l'unico comando che lo fa |

Le finestre sono di Emacs: dividi, chiudi, sposti come hai sempre fatto. I comandi di Ponteggio
vanno a un buffer come ci va Emacs, nella finestra che lo mostra o in quella in cui sei, e non
toccano le altre. Un garzone, una sessione o un terminale appena aperti vanno in una finestra
accanto, come una compilazione o un aiuto: ciò che stavi guardando resta lì. Disporre le tessere affiancate si chiede, con `C-c p =`: anche il buffer in cui sei
resta, al suo posto fra loro, che sia una tessera o no.

Una tessera chiede `ponteggio-columns` colonne, 80 se non le dici altro. Le tessere si vedono
affiancate finché ci stanno, e ciò che avanza si divide fra loro; le altre aspettano in riserva,
vive. In 200 colonne due tessere da 80 ne hanno 100 l'una, e la terza aspetta.

Nella riga ogni nome ha il segno del suo stato: `*` lavora, `!` aspetta te, `~` se n'è andato,
niente se è fermo o se è un buffer qualunque. Fra parentesi quadre le tessere che vedi, poi la
riserva.

## Senza agenti

Lavorare senza agenti è lavorare con l'agente che non c'è. `shell` è un agente come gli altri, che
non racconta niente e a cui non si dà niente: un suo garzone è un terminale nella cartella del
progetto, tessera come le altre, che non aspetta mai. `C-c p t` ci va, e lo apre se non c'è.

Con un Emacs che resta acceso (`emacs --daemon`) e a cui ci si attacca (`emacsclient -t -a ''`) è
ciò che di solito si chiede a tmux: i terminali sono tessere, le finestre si dividono anche a mano,
e chiudere il terminale stacca soltanto. Un terminale aperto da qui sa dov'è il suo Emacs, se è un
server: `EDITOR=emacsclient` apre il file nel frame, non un Emacs dentro il terminale. Poi accanto
si aprono gli agenti che si vogliono.

Ogni programma che si vuole in una tessera è un agente così:

```elisp
(push (cons 'top (ponteggio-agent '("htop") #'ponteggio-agent-plain-launch nil)) ponteggio-agents)
```

Un progetto è uno spazio, come in tmux una sessione. `C-c p p` chiede quale progetto e va al suo
tab, o lo apre sulla sua cartella. Ogni spazio ha le sue tessere: quelle che aggiungi lì. La riga
mostra quelle dello spazio in cui sei, e nomina gli altri dove qualcuno aspetta (`[api] · web!`);
`C-c p n` ti porta là. Senza tab niente cambia: c'è una pontata sola.

`C-c p l` manda al terminale del progetto la riga su cui sei, o la regione, come se la scrivessi
lì, e tu resti dove sei. Col prefisso chiede a quale garzone: una riga mandata a un agente è un
messaggio per lui.

Se Emacs muore, muore tutto.

## Un garzone: l'agente nel suo terminale

Ponteggio esegue `claude`, non lo sostituisce: il ciclo resta quello di Claude Code, e così
l'abbonamento (Pro, Max) funziona come in un terminale qualunque, perché è un terminale qualunque.

1. Emacs dev'essere un server: `emacs --daemon`, o `M-x server-start`.
2. `C-c p g`, e una cartella: lì parte `claude`, in una tessera. Un altro progetto, un altro
   garzone.
3. Quando uno chiede un permesso, Emacs lo dice e nella riga compare `!`. `C-c p n` ti ci porta,
   anche se era in riserva. Se la sola che aspetta è quella su cui stai, lo dice e non muove niente.
4. Quando `claude` esce la tessera resta, con `~`. `C-c p G` lo rilancia lì: stesso comando,
   stessa cartella, una sessione nuova.

Lo stato arriva dagli hook di Claude Code. Glieli dà Ponteggio al lancio, con `--settings`: nei
file di Claude Code non scrive niente, e raccontano solo gli agenti partiti da qui.

L'agente è un valore: il comando, come lo si lancia perché racconti, e come si legge ciò che
racconta. `ponteggio-agents` ne ha due, `claude` e `qwen` ([Qwen Code](https://github.com/QwenLM/qwen-code),
che ha gli stessi hook), e `ponteggio-garzone-agent` dice quale parte se non lo chiedi. Un altro
agente, o uno di questi con altri argomenti, è un'altra voce:

```elisp
(push (cons 'claude-opus
            (ponteggio-agent '("claude" "--model" "opus")
                             #'ponteggio-agent-claude-launch ponteggio-event-codec))
      ponteggio-agents)
```

Il terminale di default è `term`, quello che Emacs ha, e disegna piano. Con il pacchetto `vterm`:
`(setopt ponteggio-garzone-terminal #'ponteggio-garzone-vterm)`. Per un altro (`eat`) si dà una
funzione come quella.

## Una sessione: l'agente senza terminale

`C-c p S` apre lo stesso agente senza il suo terminale. Ponteggio gli parla in
[ACP](https://agentclientprotocol.com), il protocollo con cui gli agenti parlano agli editor che
li ospitano, con la libreria [`acp`](https://github.com/xenodium/acp.el); ciò che l'agente racconta
lo legge in una lingua sola, la stessa per ogni agente. Claude Code parla ACP con il suo adattatore,
`claude-agent-acp`, che va installato; Qwen Code con `qwen --acp`. Il buffer è di Emacs, in sola
lettura: ci si cerca e ci si muove come in ogni altro, e i suoi tasti sono comandi.

| Tasto       | Che cosa                                                                 |
|-------------|--------------------------------------------------------------------------|
| `RET`       | apre sotto un buffer in cui scrivere: `C-c C-c` lo dice, `C-c C-k` lo lascia |
| `s`         | dice una riga, dal minibuffer                                            |
| `y` `a` `n` | rispondono a un permesso: sì, sì sempre (se l'agente lo offre), no       |
| `m`         | sceglie la modalità dell'agente, fra quelle che dà                       |
| `d`         | le modifiche del turno, come un diff; con `C-u`, di tutta la sessione    |
| `o`         | dà un obiettivo alla sessione                                            |
| `C-c C-c`   | ferma il turno                                                           |

```
> che cosa fa questo progetto?

Dispone tessere su un frame di Emacs.

[Read] {"file_path":"README.md"}
  = # Ponteggio

> aggiungi una riga al README

[Edit] {"file_path":"README.md","old_string":"…"}
  ? Edit asks leave: y, a for always, or n
  = yes
  + README.md
```

Un turno alla volta: mentre l'agente lavora si può scrivere nel buffer, e lo si dice quando ha
finito.

**I permessi.** Che cosa ha bisogno di un permesso lo decide l'agente, con le sue regole, le tue
impostazioni e la sua modalità: Ponteggio chiede a te ciò che gli viene chiesto. Quando lo chiede
la tessera passa a `!`, Emacs lo dice, e `C-c p n` ti ci porta. «Sempre» vale quanto e per che cosa
dice l'agente, e Claude Code non lo offre per ogni comando. Claude Code e Qwen Code partono nella
modalità «auto», che non chiede niente: con `m` si sceglie quella che chiede (in Claude Code,
`default`). La modalità non resta quando la sessione è ripresa.

**La ripresa.** Una sessione ha l'id che le dà l'agente, e `C-c p G` la riprende nello stesso
buffer quando l'agente è uscito.

**Gli obiettivi e gli strumenti.** Con `o` si dà un obiettivo alla sessione, e la riga in cima al
buffer dice quali sono e quali raggiunti. Ogni sessione riceve degli strumenti di Ponteggio, in
MCP: `spaces`, i progetti, `open-space`, che apre lo spazio di un progetto, e `goals` e
`goal-reached`, con cui l'agente legge gli obiettivi e dice quando uno è raggiunto (è la sua
parola: `d` mostra che cosa ha fatto). Così un agente può guardare le tue issue, chiederti su quale
lavorare e aprirti lo spazio: basta chiederglielo. Serve che Emacs sia un server, e il pacchetto
[`mcp-server-lib`](https://github.com/laurynas-biveinis/mcp-server-lib.el).

## Da sapere

- `claude` e `claude-agent-acp` usano il login di Claude Code: l'abbonamento, se è quello. Se
  l'Emacs da cui partono ha `ANTHROPIC_API_KEY` nell'ambiente, possono usare quella chiave e non
  l'abbonamento: con `(setopt ponteggio-garzone-environment '("ANTHROPIC_API_KEY"))` non la
  trovano.
- Più agenti in parallelo consumano lo stesso limite del piano.
- Un agente, in un garzone o in una sessione, ha l'ambiente che Emacs dà a un buffer della sua
  cartella: con envrc, gli strumenti del devShell del progetto, da qualunque buffer lo apri.
- In un garzone, dopo il tuo sì a un permesso la tessera resta `!` finché lo strumento non ha
  finito: Claude Code dice quando chiede, non quando riceve.
- Gli aiutanti non sono di ACP: di chi è una chiamata lo dice Claude Code, in ciò che aggiunge al
  protocollo. Di Qwen Code non si vedono; il piano lo dà Qwen Code e non Claude Code.
- Che cosa è provato con gli agenti veri: un garzone con Claude Code 2.1.346 (parte, e `!` arriva);
  una sessione con `claude-agent-acp` 0.107.0 (un aiutante, una modifica e la sua revisione, un
  turno fermato, gli obiettivi, «sempre», le modalità) e con Qwen Code 0.27.4 su un modello locale
  piccolo (un turno con due permessi). Il resto è provato con controfigure che parlano come loro.

Che cosa l'abbonamento permette e che cosa no, e che cosa ne segue per i gradi successivi, è in
[docs/design.org](docs/design.org#con-claude-code-e-labbonamento-max).

## Provarlo

Serve Emacs 30.1 o più recente, e Sinopia: un clone accanto a questo, o `SINOPIA=…` la sua radice.

```
make test       # le leggi, come test di ERT: anche quelle dell'effetto, sul frame del batch,
                # e il garzone da capo a fondo, con un server e una controfigura di Claude Code
make compile    # nessun avviso passa
nix flake check # tutto, da zero
```

La CI è `nix flake check`, alle revisioni del `flake.lock`.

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
| 2     | il garzone e la spia: chi lavora e chi aspetta, dagli hook | qui          |
| 3     | la sessione: eventi invece di un terminale             | qui              |
| 4     | rispondere ai permessi dalla tessera, anche «sempre»; fermare un turno; rivederne le modifiche | qui, per le sessioni |
| 4     | i permessi come effetti di Sinopia; la revisione su un worktree | disegnato |
| –     | gli strumenti e gli obiettivi: l'agente che lavora su Ponteggio | qui, per le sessioni |
| 5     | il ciclo in casa                                       | solo con chiave API |

## I parenti

- [Sinopia](https://github.com/avit-io/sinopia): la libreria su cui è scritto (le somme, le leggi
  come test) e il controllo delle «parti buone», che Ponteggio rispetta.
- [Intonaco](https://github.com/avit-io/intonaco): il metodo, nucleo puro ed effetto al bordo.
