# Writing a flow

How agents follow one: [Flows](../../../docs/working-together.md#flows). Its format, whole, is agent-workflow's, the
package that reads it: [its flows](https://github.com/smyrgeorge/agent-workflow/blob/main/docs/workflows.md#flows).
Without that package, a project has no flows.

Four ship with the package, in its `starters/flows/`: `build`, `build-with-approval`, `build-alone` and `investigate`.
One may do, or be a start: ask the user to add it (`M-x agent-workspace-add-flow`). The three build flows end in a merge
that [code does](#a-step-that-code-does): adding one asks the user for the command that runs the project's tests, its
`suite`.

A file per kind of issue, `.agent-workspace/flows/NAME.yml`, committed:

```yaml
name: change
description: A change to the project, up to its merge.
jobs:
  build:
    role: builder
  review:
    needs: build
    role: reviewer
    outcomes:
      good: continue
      changes: rerun build
  approve:
    needs: review
    role: user
    outcomes:
      approved: continue
      changes: rerun build
      dropped: end
  merge:
    needs: approve
    uses: merge
    with:
      suite: make test
    outcomes:
      done: end
      failed: rerun build
```

- `description` says which issues it's for: whoever files one picks the flow by it. Make each flow's tell it from the
  others.
- A job is a step. Its `needs` is the step before it, and it's one of `role: NAME` (any free worker, in that role),
  `role: user` (it waits for the user), `workflow: NAME` (a workflow the user runs), or a step that
  [code does](#a-step-that-code-does).
- An issue is at one step at a time. Work done side by side is several issues.
- `outcomes` are the ways a step can end, each with where the issue goes. An agent reports one by its name
  (`agent-workspace finish --outcome good`), so make each name say when it's the one. `hand-back`, for an agent that
  can't go on, is every step's already. Without them, a step has one: `done`, which is
  `continue`.

| Outcome's value | Then |
|---|---|
| `continue` | On to the step that needs this one. None does: the issue closes |
| `rerun JOB` | Back to an earlier step, for any free worker. JOB itself: done again, by the agent that has the issue |
| `goto JOB` | On to a later step, those between skipped |
| `flow NAME`, `flow NAME JOB` | This issue closes, and another, linked to it, is at that flow's first step, or at JOB. A list: several issues |
| `end` | The issue closes |

A step may name its `parts`, in order, each by a regexp of the commands that are it. The user then sees which part an
agent is in:

```yaml
name: quick
description: A small change, built and merged by its builder.
jobs:
  build:
    role: builder
    parts:
      suite: '^make test'
      merge: '^git merge '
```

## A step that code does

A job can be a merge or a command, with no role:

```yaml
name: publish
description: A change, published and merged with no agent once it's approved.
jobs:
  build:
    role: builder
  review:
    needs: build
    role: reviewer
    outcomes:
      approved: continue
      changes: rerun build
  publish:
    needs: review
    run: scripts/publish.sh
    outcomes:
      done: continue
      failed: rerun build
  merge:
    needs: publish
    uses: merge
    with:
      suite: make test
    outcomes:
      done: end
      failed: rerun build
```

- End a flow that changes the project in a `uses: merge`, not in a merge of the reviewer's: it needs no agent. The step
  before it reports `approved`, not `merged`.
- `uses` takes only `merge`, and its `with` only `suite`, the command that tests the merge (without it, no tests run), and
  `repositories`, below.
- `run` is one command, on one line. Several go in a script of the project's.
- Its outcomes are `done` and `failed`, no others. Left out, `done` continues, and the user is asked when it fails.
- It needs a job before it: no issue is filed at one, and `agent-workspace flows` gives its `start` as null.
- **The crew's coordinator does the merge**, in code: it claims the issue as `coordinator`, merges its branch once
  `suite` passes on the merge, and moves the issue on. Never merge that branch yourself. When `done` ends the flow, the
  issue is closed and its branch deleted.
- A conflict, or a `suite` that fails, sends the issue where `failed` leads, open and nobody's, why in its notes. Only two
  failures of the step return an issue: at the third, the user is asked. So give `failed` a step that can fix it
  (`rerun build`).
- **`repositories` in a merge's `with` merges the issue's branch in other repositories too**, nested ones included: a map
  of each one's name to the command that tests it, or to nothing.

  ```yaml
  with:
    suite: make test
    repositories:
      lib: make test
      docs:
  ```

  - A name is the folder's name of a repository in a role's `repositories`, as in `holds`. `project` isn't one of them.
  - Merged are the project's branch, and that of each named repository that the issue's labels name too: all of them, or
    none. A failure's notes say which repository it was in.
  - A branch in a repository that the labels name and `repositories` doesn't isn't merged: the reason the issue is closed
    with names it. So name every repository that the flow's issues change, unless a `run` publishes it.
  - Once the issue is closed, its merged branch is deleted in each.
- **The coordinator runs a `run` too**, by bash, in the project's main checkout. So a script is the one there, not the
  one on the issue's branch: a new script is merged before a flow names it. Never run it yourself for an issue at that
  step.
  - Its environment: `AGENT_WORKSPACE_ISSUE` (the id), `AGENT_WORKSPACE_BRANCH` (the issue's branch, empty if it has
    none), `AGENT_WORKSPACE_BATCH` (below), `AGENT_WORKSPACE_PROJECT` (the main checkout) and `AGENT_WORKSPACE_STEP`
    (the job's name). A branch's name is data: quote it.
  - Its exit status: 0 is `done`. 1 is `failed`, for what a builder can fix: the issue goes where `failed` leads, with
    the command, its output's end and its log's path in the notes. Any other means that the script broke (no network,
    say): the user is asked, and it's no failure.
  - Write it safe to run twice: after a restart it runs again from its start. It gets no input.
- **`batch` lets one run of a `run`, or of a merge's `suite`, do several issues**: `batch: 4`, at most 4. For a slow
  command that issues queue for. An error on a merge with `repositories`, and if it isn't a whole number above 0.
  - As one starts, later issues that wait at the same step join it: those with a branch in a repository where the first
    has one too, that need nothing a running step or an earlier waiting issue keeps. It never waits for more.
  - An issue labelled `no-batch` joins no run, and none joins its own, at every step with a `batch`. It keeps its turn,
    and those behind it can still go together. The label counts if it's there as the step starts, and stays on the
    issue. It's for a risky or a large change.
  - A merge merges the issues' branches one after another, a merge commit each, then runs `suite` once on them all. A
    branch that conflicts, or that needs the user, leaves with its own issue, and the others are merged without it. A
    `suite` that fails is run again on each half. For several it has `BRANCHES`, one a line, and no `BRANCH`. An issue
    with nothing to merge passes by itself.
  - A `run`'s script reads `AGENT_WORKSPACE_BATCH`, a line for each issue, `id branch`:
    `printf '%s\n' "$AGENT_WORKSPACE_BATCH" | while read -r id branch; do ...; done`. With several issues,
    `AGENT_WORKSPACE_ISSUE` and `AGENT_WORKSPACE_BRANCH` are unset. With one, all three are set.
  - Its exit status: 0 moves each issue on. 1 returns none of several: the command runs again on each half, halving on, and only an issue
    that fails alone is returned. Any other status asks the user once, for all of them.
  - So don't set it on a script that knows one issue alone. Write the script to work on all or none, to leave nothing
    after status 1 that stops the next run, and to pass over what's done already.
- **`holds` says which repositories the step works on**, so that steps on different ones run at the same time:
  `holds: [project, lib]`, or one name. `project` is the project's own; another is the folder's name of a repository in
  a role's `repositories`. Any other name is an error in `problems`, and so is one that roles give to different folders.
  - `changed`, of a `run` alone, is every repository that a role lists and that has the issue's branch, whatever its labels
    say: `holds: changed`, or `[project, changed]`. For a script that works on those the issue changed, so that issues
    that change different ones don't wait for each other. An error on a merge, which finds its own.
  - A merge holds the repositories where the issue has something to merge, `project` or those of its `repositories`, and
    those its `holds` adds. With nothing to merge, it holds none, whatever its `holds` says.
  - A `run` without `holds` runs alone in the project: no other merge or `run` beside it. Name every repository that the
    script changes or reads. One left out may change under it.
  - What a repository's tests read is written once, in the project's `crew.json`, by the names `holds` has:
    `"settings": {"coordinator": {"reads": {"app": ["lib"], "project": ["lib", "app"]}}}`. A step reads those of each
    repository that `changed` gives it, or that it merges in, and shares them with others that read them. One that holds
    a repository waits for its readers, and they for it. A repository that a `run` names itself adds none.
  - What isn't known runs alone: git can't read a repository, or `reads` has a mistake, a warning that names the file.
  - Steps that hold the same repository run one after the other, in `bd ready`'s order. One that waits isn't overtaken by
    a later one that needs what it waits for. At most 2 run at once, or as many as the
    project's `crew.json` says: `"settings": {"coordinator": {"steps_at_once": 4}}`. The user's own `crew.json` wins
    over it, and `agent-workspace-steps-at-once` in Emacs applies where neither says.
- **`runs-on` runs the step's commands on another machine**, one with that label: `runs-on: heavy`, beside `uses: merge` or
  `run`. It's one label, and an error on a role's step or a workflow's.
  - It needs the package agent-workspace-remote, and a machine with the label in the project's `crew.json`
    (`settings.remote.machines`), which the user trusts. Check it first: `bin/agent-workspace-remote machines --on heavy`,
    in that package's folder.
  - A merge is still made on the user's computer: its `suite`, and each command of its `repositories`, runs on a copy of the
    merge's worktree. A `run` gets a copy of the main checkout, so don't give it to one that publishes, or changes files here.
  - The copy has no `.git`, and of what git ignores only what the project's `crew.json` names
    (`settings.remote.send`).
  - The machine failing (not reached, no such label, too long there: exit status 125 or 124), or the user cancelling its
    job there (130), asks the user, and is no failure of the step. The command never runs on the user's computer instead.
- Neither a `suite` nor a `run` is stopped for taking long: after an hour (`agent-workspace-step-limit`) the user is
  asked whether to wait or stop it. Stopped, it's no failure, and the issue waits for the user's answer.
- A `suite` or a `run` runs only if the user trusts the flow's file. Changed, the file waits for their yes again: tell
  them.
- Both packages must know them. An error `uses: not in a flow` means that agent-workflow is too old, and `too old to
  follow it` that agent-workspace is: ask the user to update both.

## Moving to flows, and before you write one

A crew that works by `hands-to` moves to flows as [moving-to-flows.md](moving-to-flows.md) says.

Before you write one:

1. Read the roles (`labels`, `hands-to`, `returns-to`, and what their instructions say of handing on), the flows there
   are, and how the last issues really moved (`bd history ID`). Agree the steps with the user.
2. Each `role` must be one of the project's, with labels: an issue reaches it by them. One without is a warning in
   `problems`: no agent takes an issue at that step.
   Two more warnings there: a step with `needs` that no other step's outcome leads to, and one whose every way goes
   round a loop, so its work never ends. Give the loop an outcome out of it.
3. Take no `approve`, `if` or `steps` from a workflow: a flow has none of them, so they're errors.
4. Once it's saved, `agent-workspace flows NAME` gives its steps, and where an issue may start. A mistake is in
   `problems`, with its file and line. An error leaves the flow out: the agents of its issues then ask the user where
   each goes next, and merge, close and hand on nothing before.

An issue filed before keeps its way: it's in no flow until it gets the label. A role's `hands-to` and `returns-to` still
hold for those in none.
