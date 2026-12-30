# sync: scheme

Run bin/sync-scheme.sh — Scheme-host Scheme sync. One of four Lisp-dialect entry points; shares the hydra-lisp coder. Does NOT run target tests — use the `test` skill with `scheme` for that.


## Procedure

```bash
bin/sync-scheme.sh
```

This script does **not** run the Scheme test suite. To validate the
generated code, run `packages/hydra-lisp/bin/run-tests.sh scheme` or
do a `/bootstrap scheme`. (Or use `/test scheme`, which rolls sync + tests into one step.)
