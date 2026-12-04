# 0.18.1-syntax fixtures

Kernel modules copied verbatim from tag `0.18.1`, before the 0.18 flag-day reprint (#857).
They keep the grammar highlighting the older notation (backticked reserved words, `λx.body` without a space,
`Name[`cases`]`), which some readers' files will still use.
Unlike `tests/corpus/`, these files are frozen; `npm run test:legacy` checks their snapshots.
To refresh the snapshots after an intended grammar change: `npx vscode-tmgrammar-snap --updateSnapshot "tests/legacy-0181/*.hydra"`.
