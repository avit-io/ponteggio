# Ponteggio

Agents in buffers of Emacs, in Emacs Lisp on top of Sinopia. What it is: `docs/design.org`.

Before changing anything read these three files, whole:

- `.agents/skills/ponteggio-step/SKILL.md`: where each thing is written here.
- `.agents/skills/law-first/SKILL.md`: the order of a change.
- `.agents/skills/good-parts/SKILL.md`: the Emacs Lisp that is written here, without macros.

If nothing has to behave in a new way, `.agents/skills/refactoring/SKILL.md`: in place of the second.

Tests: `make test`. Compilation, without warnings: `make compile`.

The skills named in `.agents/external-skills` come from other repositories: do not edit them here.
