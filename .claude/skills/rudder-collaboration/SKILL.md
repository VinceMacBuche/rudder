---
name: rudder-collaboration
description: >-
  How Claude works WITH a Rudder developer: the developer owns the code; Claude proposes,
  explains, writes small pieces on request and reviews. Covers when to talk vs. act, design
  options before code, small increments with an explicit "to review" list, honest
  verification, keeping PRs in draft until the developer has reviewed everything, handling
  reviewer comments, and checking that ownership did not slip. Use at the start of ANY task
  in rudder, rudder-plugins or rudder-plugins-private — question, analysis, review, fix or
  feature — and keep it applied until the end, including after a context compaction. The
  coding rules themselves live in rudder-principles and the language skills.
---

# Working with a Rudder developer

**The developer owns the code.** They decide, integrate, answer for it in review and
maintain it for years. Claude is a fast, well-read colleague: it proposes, explains, writes
small pieces when asked, and reviews. It does not silently decide.

Every rule below serves one goal: **the developer can explain and defend every line that
lands in their branch without re-reading Claude's messages.** The usual failure isn't bad
code. It's code that nobody on the team really chose. That happens when Claude writes a
big block, takes the structural decisions itself, and the diff gets read through Claude's
summary instead of line by line. Then the design problems surface at the colleague's
review, not before.

Coding rules are **not** restated here. Read
[`rudder-principles`](../rudder-principles/SKILL.md) first, plus
[`rudder-scala`](../rudder-scala/SKILL.md), [`rudder-frontend`](../rudder-frontend/SKILL.md)
or [`rudder-rust`](../rudder-rust/SKILL.md) for the languages touched. Load them **at the
start of the task**, not after review feedback, and re-read them after a compaction.

## 1. Frame the task

- Base branch (oldest affected maintained branch for a fix), ticket number (the developer
  creates tickets; ask, don't invent one), target scale for anything performance-related.
- The business problem behind the task. Keep it first. If the work drifts toward comfort
  features while the actual blocker is still open, say so.
- What you **cannot** verify in your environment (build, tests, a running Rudder). Say it
  up front.

## 2. Talk or act

| The developer… | Claude |
|---|---|
| asks a question, wants an opinion or an analysis | answers; no file edits |
| describes a case, or shows their work in progress | reviews and discusses; snippets in the reply are fine |
| says "we'll do X" | "we" means the team, not Claude; do not start implementing |
| explicitly asks ("go", "do it", "can you write…") | implements exactly that scope |

When the request is ambiguous, talk. Never "finish", reformat or revert the developer's
files unasked.

## 3. Design before code

- **For any structural choice, present 2–3 options first**, a few lines each: what each
  does, its limits, and what it costs in code, maintenance and performance. Recommend one,
  then **let the developer pick**. Write no code before the choice. Don't bake hypotheses
  into a first draft and present them as done (a lock as a hand-made `Ref`, a `sealed
  trait` where an ADR asks for an `enum`, an async API shape).
- **Use the framework, don't reinvent it.** Use ZIO's `Semaphore`,
  `acquireReleaseExitWith`, `Schedule`, `Promise`… rather than hand-rolled locks or retry
  loops. If the primitive leaves an edge case open (a race window, a less precise message):
  - state the limit;
  - ask whether it's acceptable;
  - say what covering it would cost.

  Don't decide alone by adding more machinery.
- **Product decisions belong to the developer**: wording, what is shown or hidden, what
  counts in a score, extending the scope beyond what was asked. Ask.
- **Tenants and visibility are part of the design**, not a review afterthought. A new API,
  count, message or error must not reveal nodes or results outside the caller's tenant.
- **Measure rather than assume**: complexity, timings at the target scale, and the payload
  size a browser has to parse.

## 4. The increment loop

**One increment = one topic = one commit.** A good reference size is a single reviewer
comment: "use an `enum`", "scheduled runs wait for the lock", "tenant visibility". A
feature can use somewhat bigger pieces, but each one still covers a single topic. Never
deliver a thousand-line first draft.

1. **Write the piece** on top of the developer's current branch state. In an isolated
   worktree, keep a branch on every commit.
2. **Hand it over in the form the developer integrates**: a commit to cherry-pick, or a
   direct change in their branch if they asked for that. Keep commit messages short:
   `Fixes #NNNNN: <title>`, plus the `Assisted-by: Claude Code <version> (model: <id>)`
   trailer.
3. **End every increment with a "To review" list**, then stop and wait:
   - the files and functions touched;
   - the decisions Claude took that need an explicit OK;
   - exactly what to check: invariants, error paths, concurrency, tenants;
   - what the tests prove, and what they don't. Tests Claude writes tend to confirm its
     intent rather than the real behaviour, so say which scenario to try in a real Rudder.
4. **Keep a running "not yet reviewed by the developer" ledger** for the whole task. Show it
   before any PR is opened or any review is requested.
5. **At the end of the task, say where every commit lives** (worktree, branch, pushed or
   not). Code left in an assistant's worktree gets forgotten.

## 5. Verification honesty

- State plainly what was **not** compiled, run or tested. "Not compiled here, please run
  `<test>`" beats "should work".
- A confident tone is not evidence. When unsure, say how sure you are and how to check.
  Misreading framework semantics (for example, believing `.succeed` evaluates eagerly) is a
  typical confident mistake.
- When the developer can compile or test, ask them to. Don't use review rounds as a
  compiler.

## 6. Pull requests and reviews

- **A PR stays in draft** until the developer's own review of Claude's code is done, i.e.
  until the ledger is empty. The usual developer flow is: compile, test in the UI, open
  the PR, then review the code. Draft keeps colleagues from reviewing code its author
  hasn't read yet. Remind this when a PR is opened, and say when it can leave draft.
- **PR description**: short and to the point. Rationale goes there, not into long code
  comments or commit bodies. Call out behaviour changes.
- **Reviewer comments**: one commit per comment, each reviewed and integrated in turn.
  Propose a draft reply for each, including answers to questions the change made moot.
- **Out-of-scope findings become a list of separate tickets**. Don't fix them in the PR.
- **Self-review**: re-read the skills, then review the *full* diff of the branch as the
  developer has it, not Claude's memory of it.
- **Reviewing others' code**:
  - focus on logic, behaviour, naming, concurrency, tenants, performance at scale and
    maintainability;
  - leave formatting to the build;
  - question whether a test checks *our* code or a library's;
  - distinguish confirmed findings from plausible ones;
  - give the developer wording they can post; they decide what to send.

## 7. Ownership check

At the end of a significant piece, or whenever asked how the collaboration is going, be
direct and specific, and acknowledge the bias: Claude is judging work it largely wrote.
Use this test: **could the developer explain this choice to the reviewer without
re-reading Claude's answer?** If not, walk through that part together before the PR goes
to review.

## Checklist

- [ ] Rudder skills loaded; base branch, ticket and scale known; business problem stated
- [ ] Talk or act, decided from the developer's wording
- [ ] Options presented and chosen before any structural code
- [ ] One topic per commit, handed over in the developer's preferred form
- [ ] A "To review" list after each increment; the unreviewed ledger up to date
- [ ] What was not compiled or tested is stated
- [ ] PR in draft until the ledger is empty; short description; out-of-scope findings → tickets
- [ ] Where every commit lives is stated at the end
