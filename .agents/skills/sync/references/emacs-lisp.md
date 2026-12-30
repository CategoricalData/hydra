# sync: emacs-lisp

Run bin/sync-emacs-lisp.sh — Emacs-Lisp-host Emacs-Lisp sync. One of four Lisp-dialect entry points; shares the hydra-lisp coder. Does NOT run target tests — use the `test` skill with `emacs-lisp` for that.


## Procedure

```bash
bin/sync-emacs-lisp.sh
```

Note: the Emacs Lisp regex matcher needs `case-fold-search` bound to
nil — see [pitfalls](pitfalls.md) for the gotcha.

This script does **not** run the Emacs Lisp test suite. To validate
the generated code, run `packages/hydra-lisp/bin/run-tests.sh emacs-lisp`
or do a `/bootstrap emacs-lisp`. (Or use `/test emacs-lisp`, which rolls sync + tests into one step.)
