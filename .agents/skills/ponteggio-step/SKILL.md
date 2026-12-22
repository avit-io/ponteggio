---
name: ponteggio-step
description: How a change to Ponteggio is made and where each thing is written - design, decisions, steps, proposals, laws, guide. Use it for any work in this repository - a step of docs/passi.org, a bug, a new function, a word of the glossary, a pull request.
---

# A step of Ponteggio

One step is one pull request, and a small one. For the order inside it (word, red law, code, green
law) use the skill `law-first`. This one says where things go here.

## Read first

- `docs/design.org`: what Ponteggio is: words, values, laws. Always.
- `docs/passi.org`: what is missing and in which order. New functions come after its steps.
- The entry of `docs/decisioni.org` on what you touch: it says what was tried and left.

## Where it is written

| What                         | Where                | How                                                      |
|------------------------------|----------------------|----------------------------------------------------------|
| what Ponteggio is            | `docs/design.org`    | in the present, with no history                          |
| why, and what was discarded  | `docs/decisioni.org` | a new entry with its date; an old one is not rewritten, it says which one replaces it |
| a law the code has not yet   | `docs/passi.org`     | a row: verde, esempi, rossa, manca                       |
| what is not decided or done  | `docs/proposte/`     | a file each, with its laws; it goes when it is done      |
| how it is used               | `guida/`, `README.md` | only what works now                                     |

`test/ponteggio-disegno-test.el` holds these together. A law named in the design is a test of that
name, or has a row in `passi.org`, never both: when the test is there, take the row away.

## The language

Documents, guide and what the list shows are in Italian, with the words of the glossary. Code, its
comments, commits and pull requests are in English. Old Italian names in the code stay: nothing is
renamed only to translate it.

## What not to break

- Ponteggio decides which buffer, never where: no windows, no tabs.
- For someone who opens a file, Emacs is as it was.
- Whoever changes the world asks first, and what changes it Sinopia says (`sinopia-effect-kind`).
- A garzone is known by its id, never by the name of its buffer.
- Where Emacs has a convention, it is that one.

## Prove it

1. `make test` and `make compile`, or `nix flake check`.
2. If it touches hooks, ACP or the loop, the stand-ins in `test/` are not enough: say to the user
   exactly what to try with a real agent before the merge, step by step.
3. Say what you could not try.
