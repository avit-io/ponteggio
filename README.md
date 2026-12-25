# Ponteggio

Garzoni in Emacs, e tu che vedi chi lavora e chi ti aspetta. Un garzone è un agente al lavoro
(Claude Code, Qwen Code, o un altro) nel suo cantiere, la cartella dove l'hai aperto; gli parli nel
suo terminale o in testo, in un buffer di Emacs. Più garzoni alla volta, dentro Emacs, anche da
terminale; niente browser. Ponteggio lavora sotto e produce solo buffer: come disporli è di Emacs.
Se lo carichi e apri un file, è Emacs com'è sempre stato.

Il ponteggio sta davanti alla parete: regge chi lavora, e a lavoro finito si smonta. Il garzone è
quello di bottega: lavora lui, e il gusto resta del maestro.

## Le parole

| Termine   | Che cos'è                                                                          |
|-----------|------------------------------------------------------------------------------------|
| agente    | un programma che sa lavorare da sé: Claude Code, Qwen Code                         |
| garzone   | un agente al lavoro, aperto da te, nel suo buffer: l'unità di Ponteggio            |
| cantiere  | la cartella in cui un garzone lavora; si fissa quando parte                         |
| canale    | come gli parli: nel suo *terminale*, o in *testo*, in un buffer di Emacs, via ACP   |
| stato     | come sta un garzone: fermo, lavora (`*`), ti aspetta (`!`), uscito (`~`)           |
| terminale | una shell nel cantiere: non è un garzone, e non ha stato                            |

Il glossario intero è nel [disegno](docs/design.org#il-glossario).

## Il lavoro è nei buffer, le viste sono tue

Un garzone e un terminale sono buffer. Di un garzone Ponteggio sa ciò che serve: quale agente è, in
quale cantiere lavora, come sta, se ti aspetta. È lì che vive il lavoro, ed è lì che Ponteggio lo
segue.

Come lo guardi è tuo: quante finestre, quali tab, chi a tutto schermo, chi da parte. Le viste le
decidi tu, con i tasti di Emacs, e Ponteggio non le dispone e non le ricorda. Decide quale buffer,
mai dove: ciò che apre lo mostra dove sei, come `find-file` fa con un file; da lì in poi lo schermo
è tuo.

Così le due cose non si pestano i piedi: niente di ciò che fai con le finestre può rompere
Ponteggio, perché niente di Ponteggio sta in una finestra; e niente di Ponteggio ti cambia lo
schermo alle spalle.

```elisp
;; Chi è un garzone, e come sta, sono valori: delle somme. L'id è suo, il nome è del buffer.
(ponteggio-what-garzone "1" 'claude "/work/api/" '(terminal) nil)
;; ⇒ (garzone "1" claude "/work/api/" (terminal) nil)

;; Lo stato dopo un evento è una funzione pura: è di Mestiere, e vale per ogni garzone.
(mestiere-state-after '((working)) '(done t))             ; ⇒ ((idle))

;; Ciò che un comando sa del frame è un valore, letto in un punto solo.
(ponteggio-snapshot-line (ponteggio-snapshot-read))         ; ⇒ "! 1"
```

Il codice è in inglese: il cantiere è lo `space`, lo stato lo `state`, il canale il `channel`:
`(terminal)`, o `(text …)` con la conversazione.

## L'idea

1. **Il colpo d'occhio.** Il problema non è far lavorare i garzoni, è vederli: chi lavora, chi ha
   finito, chi ti aspetta. La riga dice quanti ti aspettano, e un elenco, `*Ponteggio*`,
   dice come stanno tutti.
2. **Il lavoro è nei buffer.** Che cosa è un garzone, il suo stato e il suo cantiere sono segni sul
   buffer; le finestre sono di Emacs, e non portano niente di Ponteggio.
3. **Lo stato è una funzione.** Un garzone racconta eventi; l'evento si legge in una somma, e lo
   stato dopo un evento è una funzione pura, con le sue leggi, come in
   [Sinopia](https://github.com/avit-io/sinopia).
4. **Ci si arriva per gradi.** Ciò che si avvolge è l'agente che oggi gira nel suo terminale:
   prima lo si fa partire e lo si ascolta, poi gli si parla in testo.

La guida, per usarlo: <https://avit-io.github.io/ponteggio/> (in `guida/`, `make site`). Il disegno,
con il glossario, i valori, le leggi e i limiti, è in [docs/design.org](docs/design.org); perché è così,
in [docs/decisioni.org](docs/decisioni.org); dove il codice non ci arriva ancora, in
[docs/passi.org](docs/passi.org).

## Usarlo

```elisp
(require 'ponteggio)
(keymap-set ponteggio-mode-map "C-c p" ponteggio-command-map)
(ponteggio-mode 1)        ; quanti garzoni ti aspettano, nella mode line: ! 2
```

I tasti stanno nella mappa del modo, non in quella globale: così si sentono anche dentro un
terminale, dove gli altri tasti vanno a chi ci lavora.

| Tasto     | Comando             | Che cosa fa                                                           |
|-----------|---------------------|-----------------------------------------------------------------------|
| `C-c p g` | `ponteggio-garzone` | apre dove sei un garzone nel canale terminale, in una cartella; col prefisso chiede quale agente |
| `C-c p S` | `ponteggio-sessione` | apre dove sei un garzone nel canale testo, in una cartella; col prefisso chiede quale agente |
| `C-c p w` | `ponteggio-worktree-map` | gli stessi due, su un worktree suo: `C-c p w g` e `C-c p w S`; i tuoi file restano come sono |
| `C-c p G` | `ponteggio-garzone-again` | rilancia il garzone uscito; in testo riprende la conversazione |
| `C-c p n` | `ponteggio-next`    | va al prossimo garzone che ti aspetta, e poi a chi ha finito e non l'hai visto, in qualunque cantiere |
| `C-c p b` | `ponteggio-show`    | va a un garzone, di qualunque cantiere; chiede come `C-x b`           |
| `C-c p l` | `ponteggio-list`    | i garzoni, per cantiere: che cosa chiede, che cosa fa, che cosa ha risposto; `RET` ci va, `TAB` apre il dettaglio, `r` risponde, `s` gli dice una riga, `=` guarda che cosa ha cambiato, `a` lo porta nella tua cartella, `D` lo toglie col suo worktree, `G` rilancia, `k` chiude, `+` ne apre un altro, `w g` e `w S` su un worktree suo |
| `C-c p a` | `ponteggio-about` | che cos'è Ponteggio, su che cosa sta e com'è messo: le versioni, gli agenti che trova, ciò che manca e come si fa |
| `C-c p t` | `ponteggio-terminal` | va al terminale del progetto, e lo apre dove sei se non c'è; col prefisso, un altro |
| `C-c p s` | `ponteggio-send` | manda la riga, o la regione, al terminale del progetto; col prefisso chiede a quale (diventerà: chiede sempre, e propone l'ultimo) |

Ponteggio decide quale buffer, mai dove: tutto compare come con `C-x b`, nella finestra che lo
mostra o in quella in cui sei, anche ciò che si apre, come un file con `find-file`.
`display-buffer-alist` dice altrimenti, come per ogni buffer.

La riga dice quanti garzoni ti aspettano (`! 2`) e quanti hanno finito senza che tu li abbia
visti (`• 1`, finché non li guardi), e niente se non c'è nessuno; `C-c p l`
apre l'elenco, `*Ponteggio*`: tutti, per cantiere, ognuno con agente, canale, stato, e in
breve che cosa chiede, fa, o ha risposto; `TAB` ne apre il dettaglio.
Come sta ogni garzone lo dice lui, nella sua mode line: `Agent` e il segno, `*` lavora, `!` ti
aspetta, `~` è uscito, niente se è fermo.

## Il terminale

`C-c p t` apre una shell nella cartella del progetto, dove sei, e ci va se c'è già. Non è un
garzone: non ha stato, non ti aspetta, non è nella riga. Ponteggio la apre come un programma
qualunque, la voce `shell` di `ponteggio-agents`, che non racconta niente e a cui non si dà niente.

Con un Emacs che resta acceso (`emacs --daemon`) e a cui ci si attacca (`emacsclient -t -a ''`) è
ciò che di solito si chiede a tmux: i progetti, le finestre come pane, i terminali, e chiudere il
terminale stacca soltanto. Lo zoom di un pane è un tab con il solo buffer (`C-x t b`,
poi `C-x t 0`). Un terminale aperto da qui sa dov'è il suo Emacs, se è un server:
`EDITOR=emacsclient` apre il file nel frame, non un Emacs dentro il terminale.

Ogni programma che si vuole in un terminale si apre allo stesso modo:

```elisp
(push (cons 'top (ponteggio-agent '("htop") #'ponteggio-agent-plain-launch nil)) ponteggio-agents)
```

`C-c p s` manda al terminale del progetto la riga su cui sei, o la regione, come se la scrivessi
lì, e tu resti dove sei. Col prefisso chiede a quale: una riga mandata a un garzone nel canale
terminale è un messaggio per lui.

Ogni garzone dice di sé dove lavora, il suo cantiere: la cartella dove l'hai aperto, fissata quando
parte. I suoi strumenti sono quelli che Emacs dà a quella cartella: con envrc, quelli del flake. I
file non hanno cantiere: sono di Emacs, e li apri come sempre. `C-c p n` ti porta a chi aspetta, in
qualunque cantiere, dove sei. Un tab per cantiere è una [ricetta](guida/08-ricette.org), non un
comportamento.

Se Emacs muore, muore tutto.

## Il canale terminale

Ponteggio esegue `claude`, non lo sostituisce: il ciclo resta quello di Claude Code, e così
l'abbonamento (Pro, Max) funziona come in un terminale qualunque, perché è un terminale qualunque.

1. Emacs dev'essere un server: `emacs --daemon`, o `M-x server-start`.
2. `C-c p g`, e una cartella: lì parte il garzone, in un terminale, dove sei. Un altro progetto, un
   altro garzone.
3. Quando uno chiede un permesso, Emacs lo dice e nella riga compare `!`. `C-c p n` ti ci porta,
   anche se nessuna finestra lo mostra. Se il solo che aspetta è quello su cui stai, lo dice e non
   muove niente.
4. Quando l'agente esce il buffer resta, con `~`. `C-c p G` lo rilancia lì: stesso agente, stessa
   cartella, una conversazione nuova.

Lo stato arriva dagli hook dell'agente. Glieli dà Ponteggio al lancio, con `--settings`: nei
file dell'agente non scrive niente, e raccontano solo i garzoni partiti da qui. Ponteggio vede lo
stato, non ciò che l'agente disegna: i permessi e la revisione, nel canale terminale, li fa lui.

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

Il terminale di default è `term`, quello che Emacs ha, e disegna piano. Con il pacchetto `eat`,
tutto in Lisp: `(setopt ponteggio-garzone-terminal #'ponteggio-garzone-eat)`. Con `vterm`, che ha un
modulo in C: `#'ponteggio-garzone-vterm`, e `vterm-min-window-width` più basso di 80 se un garzone
sta in finestre strette. Per un altro si dà una funzione come quelle.

## Il canale testo

`C-c p S` apre un garzone in testo: lo stesso agente, senza la sua interfaccia. Ponteggio gli parla
in [ACP](https://agentclientprotocol.com), il protocollo con cui gli agenti parlano agli editor che
li ospitano; il protocollo lo sa [Mestiere](https://github.com/avit-io/mestiere), che legge ciò che
l'agente racconta in una lingua sola, la stessa per ogni agente. Claude Code parla ACP con il suo adattatore,
`claude-agent-acp`, che va installato; Qwen Code con `qwen --acp`. Il buffer è di Emacs, in sola
lettura: ci si cerca e ci si muove come in ogni altro, e i suoi tasti sono comandi.

| Tasto       | Che cosa                                                                 |
|-------------|--------------------------------------------------------------------------|
| `RET`       | apre un buffer in cui scrivere: `C-c C-c` lo dice, `C-c C-k` lo lascia  |
| `s`         | dice una riga, dal minibuffer                                            |
| `r`         | mostra la domanda intera; lì `y` sì, `!` sempre (se l'agente lo offre), `n` no |
| `n` `p`     | alla cosa che hai detto dopo, e a quella prima                           |
| `m`         | sceglie la modalità dell'agente, fra quelle che dà                       |
| `=`         | la revisione: le modifiche del turno, come un diff; con `C-u`, tutte. Su un worktree, tutto ciò che c'è lì e non nella tua cartella |
| `a`         | porta nella tua cartella ciò che ha fatto su un worktree, senza commit |
| `D`         | toglie il garzone, il worktree e il ramo; prima dice che cosa c'è solo lì |
| `+`         | dà un obiettivo al garzone                                               |
| `C-c C-c`   | ferma il turno                                                           |

```
> che cosa fa questo progetto?

Mette garzoni in Emacs, e dice chi ti aspetta.

[Read] {"file_path":"README.md"}
  = # Ponteggio

> aggiungi una riga al README

[Edit] {"file_path":"README.md","old_string":"…"}
  ? Edit asks leave: r shows it, to answer
  = yes
  + README.md
```

Un turno alla volta: mentre l'agente lavora si può scrivere nel buffer, e lo si dice quando ha
finito.

**I permessi.** Che cosa ha bisogno di un permesso lo decide l'agente, con le sue regole, le tue
impostazioni e la sua modalità: Ponteggio chiede a te ciò che gli viene chiesto. Quando lo chiede
il garzone passa a `!`, Emacs lo dice, e `C-c p n` ti ci porta. «Sempre» vale quanto e per che cosa
dice l'agente, e Claude Code non lo offre per ogni comando. Claude Code e Qwen Code partono nella
modalità «auto», che non chiede niente: con `m` si sceglie quella che chiede (in Claude Code,
`default`). La modalità non resta quando il garzone riparte.

**La ripresa.** Un garzone in testo ha la sua conversazione, con l'id che le dà l'agente, e
`C-c p G` la riprende nello stesso buffer quando l'agente è uscito.

**Gli obiettivi e gli strumenti.** Con `+` si dà un obiettivo al garzone, e la riga in cima al
buffer dice quali sono e quali raggiunti. Ogni garzone in testo riceve degli strumenti di
Ponteggio, in MCP, che sono i tuoi gesti: `projects`, i progetti che Emacs conosce, `open-agent`,
che apre un garzone come lui, nella sua modalità, in un progetto e gli dice che cosa fare, `tell`,
che dice altro a un garzone come lui, e `goals` e `goal-reached`, con cui l'agente legge gli
obiettivi e dice quando uno è raggiunto (è la sua parola: `=` mostra che cosa ha fatto). Così un
garzone può guardare le tue issue e chiederti su quale lavorare: basta chiederglielo. Attraverso
Ponteggio un garzone non ha più permessi di quanti ne abbia da solo: non scrive nei terminali, e
chi apre è come lui. Serve che Emacs sia un server, e il pacchetto
[`mcp-server-lib`](https://github.com/laurynas-biveinis/mcp-server-lib.el).

## L'harness di Ponteggio

Claude Code e Qwen Code sono l'harness di un altro: il loro prompt, i loro strumenti, i loro
permessi. Qui l'harness è Ponteggio: un agente è un modello con un harness, cioè un prompt e degli
strumenti, e Ponteggio fa il ciclo da sé. Il modello si raggiunge nella lingua delle chat completion
di OpenAI, quella di Ollama, llama-server, vLLM e di molti servizi:

```elisp
(add-to-list 'ponteggio-agents
             (cons 'qwen (ponteggio-model "http://localhost:11434/v1" "qwen3.5:9b"
                                          ponteggio-harness-lettore)))
```

Si apre nel canale testo, `C-u C-c p S`, e il buffer, i tasti, la riga e l'elenco sono quelli di
sempre. Oggi ci sono due harness:

- il lettore (`ponteggio-harness-lettore`): elenca, cerca (con `rg`) e legge i file del cantiere, e
  risponde; non cambia niente, quindi non chiede mai;
- l'operaio (`ponteggio-harness-operaio`): in più scrive un file, ne cambia un testo che c'è una
  volta sola, e lancia un comando, senza shell;
- il capocantiere (`ponteggio-harness-capocantiere`): non tocca file; ha i tuoi gesti
  (`projects`, `open_agent`, `tell`, `goals`, `goal_reached`). Apre l'agente che nomina fra
  `ponteggio-agents`, anche Claude Code, nella modalità con cui comincia, e dice solo ai garzoni
  che ha aperto lui.

Che cosa cambia il mondo lo dice Sinopia, per ogni effetto di un piano: prima di ogni scrittura e
di ogni comando il garzone chiede, la riga dice `!`, e `C-c p n` ti ci porta: `r` mostra la domanda,
e lì `y` è sì, `!` sempre, `n` no. «Sempre» vale
finché il garzone vive: per una scrittura, tutte le scritture; per un comando, quel programma
(`make`, non ogni comando). Un no non fa niente, e il modello lo sa. Un percorso fuori dal cantiere,
o su un'altra macchina (`/ssh:`), è un errore che torna al modello. Il prompt è corto (sotto i 600 token, contro gli
11.000 di Qwen Code), e se il cantiere ha `AGENTS.md` gli si aggiunge. La chiave di un servizio, se
serve, viene da `auth-source`; su `localhost` non si cerca.

Ollama dà al modello 4096 token di contesto, se non gli si dice altro: con un file letto non
bastano, e il turno fallisce. `OLLAMA_CONTEXT_LENGTH=16384 ollama serve` ne dà di più.

## Da sapere

- `claude` e `claude-agent-acp` usano il login di Claude Code: l'abbonamento, se è quello. Se
  l'Emacs da cui partono ha `ANTHROPIC_API_KEY` nell'ambiente, possono usare quella chiave e non
  l'abbonamento: con `(setopt ponteggio-garzone-environment '("ANTHROPIC_API_KEY"))` non la
  trovano.
- Più garzoni in parallelo consumano lo stesso limite del piano.
- Un garzone, in qualunque canale, ha l'ambiente che Emacs dà a un buffer della sua cartella: con
  envrc, gli strumenti del devShell del progetto, da qualunque buffer lo apri.
- Nel canale terminale, dopo il tuo sì a un permesso resta `!` finché lo strumento non ha
  finito: Claude Code dice quando chiede, non quando riceve.
- Gli aiutanti non sono di ACP: di chi è una chiamata lo dice Claude Code, in ciò che aggiunge al
  protocollo. Di Qwen Code non si vedono; il piano lo dà Qwen Code e non Claude Code.
- Che cosa è provato con gli agenti veri: un garzone in terminale con Claude Code 2.1.346 (parte, e
  `!` arriva); un garzone in testo con `claude-agent-acp` 0.107.0 (un aiutante, una modifica e la
  sua revisione, un turno fermato, gli obiettivi, «sempre», le modalità) e con Qwen Code 0.27.4 su
  un modello locale piccolo (un turno con due permessi). Qwen Code in terminale non è provato. Il
  resto è provato con controfigure che parlano come loro.

Che cosa l'abbonamento permette e che cosa no, e che cosa ne segue per i gradi successivi, è in
[docs/decisioni.org](docs/decisioni.org#con-claude-code-e-labbonamento-max).

## Provarlo

Serve Emacs 31.1 o più recente, e Sinopia, Mestiere e Spolvero: cloni accanto a questo, o
`SINOPIA=…`, `MESTIERE=…` e `SPOLVERO=…` le loro radici.

```
make test       # le leggi, come test di ERT: anche i comandi, sul frame del batch,
                # e il garzone da capo a fondo, con un server e una controfigura di Claude Code
make compile    # nessun avviso passa
nix flake check # tutto, da zero
```

La CI è `nix flake check`, alle revisioni del `flake.lock`.

## Averlo in Emacs

Con Nix, il flake dà un overlay che aggiunge `ponteggio`, e con lui Sinopia, Mestiere e Spolvero, ai
pacchetti di ogni Emacs:

```nix
inputs.ponteggio.url = "github:avit-io/ponteggio";
# nixpkgs.overlays = [ ponteggio.overlays.default ];
emacs.pkgs.withPackages (epkgs: [ epkgs.ponteggio ])
```

Senza Nix servono nel `load-path` le `lisp/` dei quattro, e `mcp-server-lib`.

## I gradi

| Grado | Che cosa                                               | Stato            |
|-------|--------------------------------------------------------|------------------|
| 1     | tessere, disposizione, riserva                         | tolto: le finestre sono di Emacs |
| 2     | il garzone in terminale, e chi aspetta, dagli hook     | qui              |
| 3     | il garzone in testo: eventi invece di un terminale     | qui              |
| 4     | rispondere ai permessi dal buffer, anche «sempre»; fermare un turno; rivederne le modifiche | qui, nel canale testo |
| 4     | i permessi come effetti di Sinopia; la revisione su un worktree | qui |
| 4     | portare nella tua cartella il lavoro di un worktree, e pulirlo | qui |
| –     | gli strumenti e gli obiettivi: il garzone che lavora su Ponteggio | qui, nel canale testo |
| –     | il colpo d'occhio: la riga di chi ti aspetta, l'elenco  | qui              |
| 5     | l'harness di Ponteggio: un modello, un prompt, degli strumenti | il lettore, l'operaio e il capocantiere qui; il revisore disegnato |

## I parenti

- [Sinopia](https://github.com/avit-io/sinopia): la libreria su cui è scritto (le somme, le leggi
  come test) e il controllo delle «parti buone», che Ponteggio rispetta.
- [Mestiere](https://github.com/avit-io/mestiere): ciò che sta fra un agente e chi lo guarda. Gli
  eventi, i lettori e l'harness sono suoi.
- [Intonaco](https://github.com/avit-io/intonaco): il metodo, nucleo puro ed effetto al bordo.

## Licenza

Ponteggio è software libero: lo puoi ridistribuire e modificare secondo la GNU Lesser General Public
License, versione 3 o, a tua scelta, una successiva. È distribuito senza alcuna garanzia. Il testo è
in [COPYING.LESSER](COPYING.LESSER), e in [COPYING](COPYING) c'è quello della GNU General Public
License, a cui la prima si aggiunge.
