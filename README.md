# Sinopia

Emacs Lisp letto da dove si entra e da dove si esce: una libreria piccola e didattica, con le
leggi come unità di test. Non è un linguaggio sopra Emacs Lisp: dà un nome a ciò che c'è già e lo
mette alla prova. Per questo è fatta di funzioni, e chi la usa non ci scrive sopra macro: ce n'è una,
`sinopia-defdata`, e un'altra deve avere una giustificazione fortissima.

La sinopia è il disegno in terra rossa tracciato sull'arriccio, sotto l'intonaco: guida il colore
e poi non si vede.

```elisp
;; Una somma: i costruttori sono funzioni, il valore è una lista, l'eliminatore è pcase.
(sinopia-defdata figura
  (cerchio raggio)
  (rettangolo base altezza))

(figura-rettangolo 2 5)                                ; ⇒ (rettangolo 2 5)

;; Le sue leggi non si scrivono: si chiedono, e diventano test.
(seq-do #'sinopia-law-ert (sinopia-card-laws figura))

;; Una stringa che vuol dire qualcosa si legge in un valore, e si rifà stringa al bordo.
(sinopia-codec-read sinopia-key "C-x C-f")             ; ⇒ (ok [24 6])

;; Un comando è un piano, puro, e un solo punto dove il buffer cambia.
(sinopia-edit-denote (sinopia-edit 2 4 "X") "abcd")    ; ⇒ "aXd"

;; Uno script anche: una lista di effetti, che si prova senza disco.
(sinopia-effect-denote (list (sinopia-effect-write "a" "ciao\n")))
                                                       ; ⇒ ("" "" 0 (("a" . "ciao\n")))
```

## L'idea

Un linguaggio non tipizzato ha un tipo solo, una grande somma. Tre affermazioni, una forma:

1. **Un tipo è un modo di entrare e un modo di uscire.** Che siano inversi è una legge, e la
   legge è un test (`sinopia-sum`, `sinopia-law`). Con un tipo solo entrare non controlla
   niente: ciò che un compilatore controllerebbe prima di eseguire, qui lo controlla
   l'eliminatore, eseguendo.
2. **Una stringa «semantica» è un valore che ha perso l'uscita.** Si lavora sul valore
   (`sinopia-codec`).
3. **Un effetto è un valore finché non lo si applica.** Leggi, calcola, applica: il buffer cambia
   in una funzione sola (`sinopia-edit`), e il mondo di uno script in un'altra (`sinopia-effect`).

Il disegno, con le firme e i limiti, è in [docs/design.org](docs/design.org). Il libro, con gli
esempi valutati, è in [libro/](libro/README.org) e sul sito <https://avit-io.github.io/sinopia/>;
che cosa scrivere, caso per caso, lo dice [la guida](libro/guida.org).

## Provarlo

Serve Emacs 30.1 o più recente, e nient'altro. La CI lo prova su Emacs 31.1 (nixos-26.11).

```
make test       # le leggi, come test di ERT
make compile    # nessun avviso passa
make libro      # rivaluta gli esempi del libro
make site       # il libro come sito, in _build/sinopia (lo scrive ../ocra)
nix flake check # tutto, da zero
```

## Le parti buone

Il sottoinsieme di Emacs Lisp in cui è scritta, e in cui si scrivono i progetti che la usano:
lessicale, niente nomi locali riassegnati, niente di distruttivo, niente macro proprie. La casa delle
regole è qui, e gli altri le prendono:

- il perché, con gli esempi: [libro/06-parti-buone.org](libro/06-parti-buone.org);
- il controllo: `tools/good-parts.el`, che un altro progetto carica nei suoi test;
- la skill `good-parts`, per gli agenti: la porta [Taccuino](https://github.com/avit-io/taccuino), con
  `from.good-parts = sinopia.lib.skills.good-parts`.

## Averlo in Emacs

Poi `(require 'sinopia)`.

Con Nix, il flake dà un overlay che aggiunge `sinopia` ai pacchetti di ogni Emacs:

```nix
inputs.sinopia.url = "github:avit-io/sinopia";
# nixpkgs.overlays = [ sinopia.overlays.default ];
emacs.pkgs.withPackages (epkgs: [ epkgs.sinopia ])
```

Senza Nix basta `lisp/` nel `load-path`, o
`(package-vc-install '(sinopia :url "https://github.com/avit-io/sinopia" :lisp-dir "lisp"))`.

## Uno script

Una *giornata* è la porzione d'affresco dipinta in un giorno. Uno script comincia così, e
`giornata` lo esegue con gli argomenti intatti (`--version` è dello script, non di Emacs):

```elisp
#!/usr/bin/env giornata
;;; -*- lexical-binding: t -*-
(sinopia-script-main
 (lambda (ingresso)
   (list (sinopia-effect-out (format "%S\n" (sinopia-script-input-argv ingresso))))))
```

Un comando che legge si chiede (`sinopia-effect-ask`), uno che cambia si esegue
(`sinopia-effect-run`): così `sinopia-effect-dry` sa dire il primo cambiamento invece di farlo.
Uno lungo si esegue in diretta (`sinopia-effect-live`): ciò che stampa si vede man mano. Più in
generale un comando dice che cosa racconta mentre arriva (`sinopia-effect-told`); se fallisce,
il suo errore standard si racconta comunque.
Le opzioni si leggono da una specifica con `sinopia-flags-parse`. Il resto (i comandi di uno
script, il suo aiuto, le sue conferme) è di chi scrive gli script, non del motore.

Per offrire uno script come programma, da un altro flake:

```nix
packages.conta = sinopia.lib.giornata pkgs {
  name = "conta";
  script = ./conta.el;
  runtimeInputs = [ pkgs.git ];   # i programmi che lo script chiede ed esegue
  runtimeEnv.LANG = "C";          # le variabili che trova nel suo ambiente
  loadPath = [ ./lisp ];          # dove `require` trova le librerie dello script
};
```

Le sue prove lo caricano senza eseguirlo, con `(sinopia-script-load "conta.el")`, e ne prendono
il piano con `sinopia-effect-denote`. L'Emacs con cui eseguirle è `sinopia.lib.emacs pkgs`.

`giornata` è `bin/giornata` in un checkout, oppure `nix run github:avit-io/sinopia#giornata`.
Un esempio con le sue prove è in [test/giornata/conta.el](test/giornata/conta.el).

## I parenti

- [Bottega](https://github.com/avit-io/bottega): dove le leggi sono teoremi. Sinopia rappresenta
  i valori allo stesso modo (`Maybe` è `nil` o una lista di un elemento, un costruttore è
  `(nome argomento …)`), così un `data` compilato da Bottega e una somma di Sinopia si parlano.
- [Intonaco](https://github.com/avit-io/intonaco): il metodo (nucleo puro, effetto al bordo).
