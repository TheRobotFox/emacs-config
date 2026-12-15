# Emacs configuration

A personal configuration and a place to experiment. Maintenance, refactoring
and rethinking workflows are all in scope; shedding weight is always welcome.

## Shape

Bottom up: self-contained components in `lisp/my-*.el`, wired into workflows
in `config.org`, which tangles to `init.el` (never edit it directly).
org-note-graph and struktur.el, a structural editing experiment, live in
`~/projects/` with their own guidelines.

## Taste

- No bloat. Prefer built-in features; Use existing components/packages to reduce maintainance.
- Functional style: small functions, explicit data flow, side effects at the edges.
- Elegance and readability; clever solutions are welcome when they stay clear. Fewer concepts over fewer lines.
- Short prose near its subject. Remove what a change makes obsolete.
- Designs are open. Propose alternatives, and ask before changing habits.

## Practicalities

- `emacs` is an emacsclient alias here; use `/usr/bin/emacs` for batch runs.
- Tangle: `/usr/bin/emacs -Q --batch --eval '(progn (require (quote org)) (org-babel-tangle-file "config.org"))'`
- Tests are local only: `/usr/bin/emacs -Q --batch -L straight/build/org -L lisp -l tests/config-tests.el -f ert-run-tests-batch-and-exit`.
- org-note-graph: `make EMACS=/usr/bin/emacs check test` in its repository; straight rebuilds it on restart.
