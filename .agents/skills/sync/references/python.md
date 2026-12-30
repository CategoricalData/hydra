# sync: python

Run bin/sync-python.sh — Python-host Python sync. Does NOT run target tests — use the `test` skill with `python` for that.


## Procedure

```bash
bin/sync-python.sh
```

Generates the Python kernel and coder into the Python-host workspace.

This script does **not** run the Python test suite. To validate the
generated code, run `heads/python/bin/test-distribution.sh hydra-kernel`
or do a `/bootstrap python`. (Or use `/test python`, which rolls sync + tests into one step.)
