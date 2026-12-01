# Reviewing CDCAtlas pull requests

Apply [REVIEWING.md](REVIEWING.md) first; this file adds what only a pull
request review needs.

<!-- Shared review core: keep this file identical in usRds, sRtr, CDCAtlas
and CDCLocator, apart from the package name in the title. A change can start
in any of them; raise it as an issue in the other three. -->

## Comparison and follow-ups

Compare a PR with its target using the merge base; a named commit or a recent
default-branch change with its parent (for a merge commit, name the parent).
Review a connected local folder in place without modifying it (status,
staged and unstaged diffs, relevant untracked source); otherwise use an
isolated copy and verify the actual default branch. A follow-up review covers
the changes since the last reviewed revision, in the context of the whole PR.
If history was rewritten (a rebase or force push), check whether the last
reviewed head is still an ancestor; if not, name the new merge base and say
which changes you reassessed, so target-branch changes are not mixed into the
review.

Generated-only changes (Rd, NAMESPACE) need only a check that they agree with
their source and that exports and imports are intact. A one-line follow-up
(for example a NEWS wording fix) gets a one-paragraph review.

## Depth checklist

Scale depth to what the change does and what depends on it, not its line
count; state the scope chosen, run focused checks first and widen them when
shared interfaces, scientific calculations, dependencies or observed failures
call for it, and do not expand into an unrelated audit. Distinguish failures
the PR introduces from existing ones by comparing with the target branch under
equivalent conditions where feasible; otherwise say that attribution is
uncertain. Report a specific gap when adequate validation is unavailable.
Read all changed human-written code and the paths it affects, and name any
changed file you did not review. Check a claimed fix on every similar path,
not only the example shown. If the PR mixes a feature with unrelated changes,
suggest splitting it. Where the change touches them, check:

- Callers and return contracts: who calls the changed code, what they rely on
  (columns, types, attributes, classes, row counts), and joins downstream.
  Whether the design fits existing APIs or duplicates them; a documented,
  intentional interface change can be fine during development, accidental
  breakage is a defect.
- Documentation and automation: help pages, articles, README and NEWS that
  describe the changed behavior, and workflows or scripts that run it.
- Edge cases derived independently of the implementation: zero rows, one row,
  `NA`, sentinel strings such as `"."` or `""`, duplicate keys and join
  cardinality, boundaries of date and value ranges.
- Dependency versions: every newly used function, argument or syntax works at
  the minimum version in DESCRIPTION. Exercise it at that version, or report
  the exact compatibility gap. A change can exceed the minimum without editing
  DESCRIPTION.
- Tests: whether each test would fail if the bug returned, whether expected
  values have a basis other than the code, whether mocks sit at a real
  boundary, and what is skipped. Passing tests can encode wrong assumptions.

## Tests to propose

Propose tests of the intended contract, not of current behavior known to be
wrong. Record known-wrong behavior as a defect, a validation gap or an issue.
A durable assertion survives the fix (for example: the reported count equals
the number of rows actually removed).

## CI

Report CI only for the reviewed SHA. If any check has already failed, name it
even while others are pending; otherwise, when checks are still running, say
"CI pending at review time" in one line. A website build is not a package
check.
