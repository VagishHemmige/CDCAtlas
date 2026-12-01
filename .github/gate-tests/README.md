# Review gate tests

Tests for `.github/workflows/chatgpt-review-gate.yaml`. They take the
workflow's own script (the block under `script: |`), run it under Node with
mocked GitHub calls, and check the statuses it would set. Nothing here talks
to GitHub, and nothing needs installing: Node 20 or later is enough.

```sh
node --test .github/gate-tests/gate.test.mjs   # the tests
node .github/gate-tests/mutate.mjs             # mutation check
```

- `harness.mjs` extracts the script and supplies the mocks.
- `gate.test.mjs` holds the cases. Its three constants at the top (owner,
  repository and ChatGPT marker) hold this repository's own values.
- `fixtures/comments.json` holds review comments from VagishHemmige/usRds#138,
  trimmed to their first and last lines. Each entry's `source` says where it
  came from, and which entries were constructed or are synthetic.
- `mutate.mjs` removes or weakens each safeguard in the script in turn and
  confirms the tests then fail. When the script changes, update its list.

`review-gate-tests.yaml` runs both when the gate or these files change. The
folder sits under `.github/`, which `.Rbuildignore` leaves out of the package.
