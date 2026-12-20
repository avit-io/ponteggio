# Ponteggio

Agenti in Emacs, e tu che vedi chi lavora e chi ti aspetta: più agenti alla volta, ognuno nel suo
terminale o nel suo buffer, ognuno del suo progetto. Dentro Emacs, anche da terminale; niente
browser. Ponteggio lavora sotto e produce solo buffer: come disporli è di Emacs. Se lo carichi e
apri un file, è Emacs com'è sempre stato.

Il ponteggio sta davanti alla parete: regge chi lavora, e a lavoro finito si smonta. Una
*pontata* è la fascia d'affresco dipinta da un suo piano.

## Il lavoro è nei buffer, le viste sono tue

Un terminale, un agente, una sessione sono buffer. Di un buffer Ponteggio sa ciò che serve: che
cos'è, chi ci lavora e come sta, di quale progetto è, se ti aspetta. È lì che vive il lavoro, ed è
lì che Ponteggio lo segue.

Come lo guardi è tuo: quante finestre, quali tab, chi a tutto schermo, chi da parte. Le viste le
decidi tu, con i tasti di Emacs, e Ponteggio non le dispone e non le ricorda. Decide quale buffer,
mai dove: ciò che apre lo mostra dove sei, come `find-file` fa con un file; da lì in poi lo schermo
è tuo.

Così le due cose non si pestano i piedi: niente di ciò che fai con le finestre può rompere
Ponteggio, perché niente di Ponteggio sta in una finestra; e niente di Ponteggio ti cambia lo
schermo alle spalle.

```elisp
;; Che cosa è un buffer, e come sta chi ci lavora, sono valori: delle somme.
(ponteggio-what-garzone 'claude "/work/api/")             ; ⇒ (garzone claude "/work/api/")

;; Lo stato dopo un evento è una funzione pura.
(ponteggio-garzone-step '(working) '(permission "Bash"))   ; ⇒ (waiting "Bash")

;; Ciò che un comando sa del frame è un valore, letto in un punto solo.
(ponteggio-pontata-line (ponteggio-pontata-read))           ; ⇒ "!1 web": chi ti aspetta, e dove
```

## L'idea

1. **Il lavoro è nei buffer.** Che cosa è un buffer, il suo stato e il suo spazio sono segni sul
   buffer; le finestre sono di Emacs, e non portano niente di Ponteggio.
2. **Lo stato è una funzione.** Un agente racconta eventi; l'evento si legge in una somma, e lo
   stato dopo un evento è una funzione pura, con le sue leggi, come in
   [Sinopia](https://github.com/avit-io/sinopia).
3. **Ci si arriva per gradi.** Ciò che si avvolge è l'agente che oggi gira nel suo terminale:
   prima lo si fa partire e lo si ascolta, poi gli si parla senza terminale.

La guida, per usarlo: <https://avit-io.github.io/ponteggio/> (in `guida/`, `make site`). Il disegno,
con le firme, le leggi, i gradi e i limiti, è in [docs/design.org](docs/design.org).

## Usarlo

```elisp
(require 'ponteggio)
(keymap-set ponteggio-mode-map "C-c p" ponteggio-command-map)
(ponteggio-mode 1)        ; chi ti aspetta, nella mode line: !1 web
```

I tasti stanno nella mappa del modo, non in quella globale: così si sentono anche dentro un
terminale, dove gli altri tasti vanno a chi ci lavora.

| Tasto     | Comando             | Che cosa fa                                                           |
|-----------|---------------------|-----------------------------------------------------------------------|
| `C-c p t` | `ponteggio-terminal` | va al terminale del progetto, e lo apre dove sei se non c'è; col prefisso, un altro |
| `C-c p l` | `ponteggio-send` | manda la riga, o la regione, al terminale del progetto; col prefisso chiede a quale garzone |
| `C-c p g` | `ponteggio-garzone` | apre dove sei un terminale con l'agente in una cartella; col prefisso chiede quale agente |
| `C-c p S` | `ponteggio-sessione` | apre dove sei una sessione: l'agente senza terminale, in un buffer che si legge |
| `C-c p G` | `ponteggio-garzone-again` | rilancia l'agente del buffer, quando è uscito; una sessione riprende |
| `C-c p n` | `ponteggio-next`    | va al prossimo agente che ti aspetta, in qualunque spazio              |
| `C-c p s` | `ponteggio-show`    | va a un agente, di qualunque spazio: prima propone quelli che non si vedono |

Ponteggio decide quale buffer, mai dove: tutto compare come con `C-x b`, nella finestra che lo
mostra o in quella in cui sei, anche ciò che si apre, come un file con `find-file`.
`display-buffer-alist` dice altrimenti, come per ogni buffer.

La riga dice quanti ti aspettano e in quali spazi (`!2 api web`), e niente se nessuno aspetta.
Come sta ogni agente lo dice lui, nella sua mode line: `Agent` e il segno, `*` lavora, `!` aspetta
te, `~` se n'è andato, niente se è fermo.

## Senza agenti

Lavorare senza agenti è lavorare con l'agente che non c'è. `shell` è un agente come gli altri, che
non racconta niente e a cui non si dà niente: un suo garzone è un terminale nella cartella del
progetto, che non aspetta mai. `C-c p t` ci va, e lo apre se non c'è.

Con un Emacs che resta acceso (`emacs --daemon`) e a cui ci si attacca (`emacsclient -t -a ''`) è
ciò che di solito si chiede a tmux: i progetti, le finestre come pane, i terminali, e chiudere il
terminale stacca soltanto. Lo zoom di un pane è un tab con il solo buffer (`C-x t b`,
poi `C-x t 0`). Un terminale aperto da qui sa dov'è il suo Emacs, se è un server:
`EDITOR=emacsclient` apre il file nel frame, non un Emacs dentro il terminale.

Ogni programma che si vuole in un terminale è un agente così:

```elisp
(push (cons 'top (ponteggio-agent '("htop") #'ponteggio-agent-plain-launch nil)) ponteggio-agents)
```

Ogni agente dice di sé dove lavora, il suo spazio: la cartella dove l'hai aperto, fissata quando si
apre. I suoi strumenti sono quelli che Emacs dà a quella cartella: con envrc, quelli del flake. I file non hanno spazio: sono di Emacs, e li apri come sempre. `C-c p n`
ti porta a chi aspetta, in qualunque spazio, dove sei. Un tab per spazio è una
[ricetta](guida/08-ricette.org), non un comportamento.

`C-c p l` manda al terminale del progetto la riga su cui sei, o la regione, come se la scrivessi
lì, e tu resti dove sei. Col prefisso chiede a quale garzone: una riga mandata a un agente è un
messaggio per lui.

Se Emacs muore, muore tutto.

## Un garzone: l'agente nel suo terminale

Ponteggio esegue `claude`, non lo sostituisce: il ciclo resta quello di Claude Code, e così
l'abbonamento (Pro, Max) funziona come in un terminale qualunque, perché è un terminale qualunque.

1. Emacs dev'essere un server: `emacs --daemon`, o `M-x server-start`.
2. `C-c p g`, e una cartella: lì parte `claude`, in un terminale, dove sei. Un altro progetto, un
   altro garzone.
3. Quando uno chiede un permesso, Emacs lo dice e nella riga compare `!`. `C-c p n` ti ci porta,
   anche se nessuna finestra lo mostra. Se il solo che aspetta è quello su cui stai, lo dice e non
   muove niente.
4. Quando `claude` esce il buffer resta, con `~`. `C-c p G` lo rilancia lì: stesso comando,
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

Mette agenti in Emacs, e dice chi ti aspetta.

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
la sessione passa a `!`, Emacs lo dice, e `C-c p n` ti ci porta. «Sempre» vale quanto e per che cosa
dice l'agente, e Claude Code non lo offre per ogni comando. Claude Code e Qwen Code partono nella
modalità «auto», che non chiede niente: con `m` si sceglie quella che chiede (in Claude Code,
`default`). La modalità non resta quando la sessione è ripresa.

**La ripresa.** Una sessione ha l'id che le dà l'agente, e `C-c p G` la riprende nello stesso
buffer quando l'agente è uscito.

**Gli obiettivi e gli strumenti.** Con `o` si dà un obiettivo alla sessione, e la riga in cima al
buffer dice quali sono e quali raggiunti. Ogni sessione riceve degli strumenti di Ponteggio, in
MCP, che sono i tuoi gesti: `projects`, i progetti che Emacs conosce, `open-agent`, che apre un
agente come lui, nella sua modalità, in un progetto e gli dice che cosa fare, `tell`, che dice altro a
un agente come lui, e `goals` e `goal-reached`, con cui l'agente legge gli obiettivi e dice
quando uno è raggiunto (è la sua parola: `d` mostra che cosa ha fatto). Così un agente può guardare
le tue issue e chiederti su quale lavorare: basta chiederglielo. Attraverso Ponteggio un agente non
ha più permessi di quanti ne abbia da solo: non scrive nei terminali, e chi apre è come lui. Serve che Emacs sia un server, e il pacchetto
[`mcp-server-lib`](https://github.com/laurynas-biveinis/mcp-server-lib.el).

## Da sapere

- `claude` e `claude-agent-acp` usano il login di Claude Code: l'abbonamento, se è quello. Se
  l'Emacs da cui partono ha `ANTHROPIC_API_KEY` nell'ambiente, possono usare quella chiave e non
  l'abbonamento: con `(setopt ponteggio-garzone-environment '("ANTHROPIC_API_KEY"))` non la
  trovano.
- Più agenti in parallelo consumano lo stesso limite del piano.
- Un agente, in un garzone o in una sessione, ha l'ambiente che Emacs dà a un buffer della sua
  cartella: con envrc, gli strumenti del devShell del progetto, da qualunque buffer lo apri.
- In un garzone, dopo il tuo sì a un permesso resta `!` finché lo strumento non ha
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
make test       # le leggi, come test di ERT: anche i comandi, sul frame del batch,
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
| 1     | la pontata: tessere, disposizione, riserva             | tolto: le finestre sono di Emacs |
| 2     | il garzone e la spia: chi lavora e chi aspetta, dagli hook | qui          |
| 3     | la sessione: eventi invece di un terminale             | qui              |
| 4     | rispondere ai permessi dal buffer, anche «sempre»; fermare un turno; rivederne le modifiche | qui, per le sessioni |
| 4     | i permessi come effetti di Sinopia; la revisione su un worktree | disegnato |
| –     | gli strumenti e gli obiettivi: l'agente che lavora su Ponteggio | qui, per le sessioni |
| 5     | il ciclo in casa                                       | solo con chiave API |

## I parenti

- [Sinopia](https://github.com/avit-io/sinopia): la libreria su cui è scritto (le somme, le leggi
  come test) e il controllo delle «parti buone», che Ponteggio rispetta.
- [Intonaco](https://github.com/avit-io/intonaco): il metodo, nucleo puro ed effetto al bordo.
