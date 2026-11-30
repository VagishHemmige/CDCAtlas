# Reviewing CDCAtlas issues

Apply [REVIEWING.md](REVIEWING.md) first; this file adds what only an issue
review needs. An issue has no diff, so [PR_REVIEW.md](PR_REVIEW.md) does not
apply.

<!-- Shared review core: keep this file identical in usRds, sRtr, CDCAtlas
and CDCLocator, apart from the package name in the title. A change can start
in any of them; raise it as an issue in the other three. -->

## Issue reviews

1. **Check status on the current default branch** (name the SHA, or say it
   was unavailable): still present, fixed or partly fixed (name the PR), or a
   duplicate (say how far you searched). Implementation and validation, such
   as a pending real-data check, are separate statuses; check the issue's
   closure criteria before recommending closure.
2. **Answer each open question** in a design issue with a recommendation and
   its source, or name the evidence or maintainer choice that prevents one. A
   question asked back is not an answer.
3. **Separate the problem from the remedy.** "Confirmed problem, different
   remedy" and "the existing API already does this" are useful outcomes.
   Before proposing a new argument or default, show what callers can already
   express.
4. **Show competing choices on one small synthetic example** when they change
   the output.
5. **Say what is needed before a PR** and what it blocks: a named maintainer
   decision, a source, another issue or PR, or a real-data check with its
   command and the aggregate result that would settle it.
6. **No implementation and no accidental closing.** Keep code illustrative.
   Closing keywords ("close", "fix", "resolve" in any form) act in PR
   descriptions and commit messages, so never put one before an issue number
   there unless it should close; in comments, state status plainly.
7. **Never ask for patient-level examples**: ask for a synthetic example or
   aggregate counts and column types.

End an issue review with its disposition: ready for a PR, blocked on (what),
already fixed (candidate to close), duplicate of #N, or needs clarification.
