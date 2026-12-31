# Working together

A crew's agents work on the project's issues by themselves, hand the work on to each other through those issues, and
ask each other questions. An agent always works with you: the others, and events from outside, only while you let them
(`agent-workspace-agents-talk`, `agent-workspace-outside-events`).

## Loops

The crew's coordinator, code and not an agent, gives the project's ready issues to its free
[workers](agents.md#workers), whatever role an issue is for. A worker's **loop** says whether it's given any: with it
on, it works through the ready issues, one after the other; with it off, it gets only what you give it. It's on from the
start for a new worker, in a project whose issues Beads tracks.

A fixed agent (one with a role of its own: a lead, a scribe) has no loop, and gets only what you give it. `L` on one is
refused, saying how to make a worker: `ada has a role of its own, scribe, so it gets only what you give it: for one that
takes the ready issues, make a worker (c, then worker; agent-workspace new --worker)`.

| Key or command | Action |
|---|---|
| `L` | Turn the worker's loop off, or on again |
| `bin/agent-workspace loop NAME on` / `off` | The same, from the shell |

- The Activity panel says so as a looping worker joins. Its bar and its [minimap](the-app.md#the-minimap) lane show `↻`
  while it loops.
- The coordinator looks at the ready issues when a worker becomes free, an issue moves, the project's `.beads` changes,
  a loop is turned on, a worker joins or the crew resumes, and every 5 minutes. One look serves all the free workers.
  [The flow's pane](the-app.md#the-coordinator-in-the-flows-pane) says why each issue it gives to nobody waits.
- A worker you [hold](agents.md#holding-one) is given none. One whose step ends while you look at its chat waits
  [a minute](agents.md#a-minute-to-look) for its next.
- Once free, a worker is given the next issue: one you gave it first (`t`), then one assigned to it, then one it
  left with [changes not committed](#changes-not-committed). The other ready ones go by priority, the highest first,
  each to the worker that has been free longest. One sent back is among those. One assigned to another agent
  is that agent's alone: assigned to a fixed agent, it waits until you give it (`t`, `agent-workspace give`).
- Not every ready issue goes to a free worker at once: a role has [a limit](agents.md#the-pools-limits), and the pool's
  last place is kept for a role with no worker busy.
- The issue is claimed as the agent, so nobody else gets it. If someone else claimed it first (you in a shell, another
  Emacs), the agent is given the next one.
- Its session starts again for each issue, in that issue's role, with a fresh context, on the issue's
  [branch](agents.md#its-branches). It gets the issue as `t` gives it: "Work on demo-a1b: ...".
- One issue at a time: an agent is told to hold only the one the crew gave it, and never claim another itself while it
  holds it ([What an agent is told](getting-started.md#what-an-agent-is-told)). A claim made in a turn starts no fresh
  session and makes no branch: the next issue comes from the crew once this one is closed or handed on, fresh, on its
  own branch. If an agent holds two anyway, the Activity panel says so once (`holds 2 issues: demo-3, demo-7`), and
  the pulse's agents table shows both on its row.
- It's free once its turn has ended, nothing of it runs in the background (it's
  [waiting](agents.md#waiting-on-its-background-work) meanwhile), and its issue is closed or handed over. An agent
  whose turn ends with its issue still in progress is given no other: it's reminded once to say how its part ended, then
  you're asked ([No outcome reported](#no-outcome-reported)). A raised hand waits for you too.
- When no issue is left, it naps: `☾ napping: nothing to do`. The Activity panel says so once (and
  `agent-workspace-nap-functions` are called). It wakes when an issue for it comes. A look that finds nothing says
  nothing. A message to a napping agent starts a turn, and it naps again after, quietly, if nothing came.
- After a failure, the coordinator tries the agent again 30 seconds later, with the same issue in its session: its turn
  stopped on an error, its session didn't start, `bd` failed, or its worktree had uncommitted changes (the issue is
  given back then).
- An issue whose branch another agent still uses is no failure. That agent's turn on it isn't over, it has uncommitted
  changes there, or a command still runs in its [worktree of another
  repository](agents.md#its-worktrees-of-other-repositories). The issue is left for later and the next ready one given,
  the Activity panel saying so once: `leaves demo-a1b for later: feat/demo-a1b-… of agent-ui is ken's: it's working on
  it`. It's looked at again as an agent's turn or background work ends, `.beads` changes, and every 5 minutes. With only
  such issues left, the agent doesn't nap.
- If `bd` fails to give an issue back, or doesn't answer in time, the Activity panel says so with its error: `couldn't
  give demo-a1b back, tries again every 30s: …`. It's tried again until the issue is open and unassigned (`gave demo-a1b
  back`), or no longer the agent's.
- After 3 failures in a row it stops: stuck, saying why. A turn that ends without an error resets the count. To start it
  again:
  - `L` twice (its loop off, then on), or `bin/agent-workspace loop NAME on`: it goes on with the issue it holds, or is
    given the next ready one. `bd` is asked in the background which: `stuck on demo-a1b: waiting for bd` when it's slow.
  - `r`, `Z` twice (asleep, then woken), or `bin/agent-workspace wake NAME`: a fresh session. It's given the next ready
    issue, or waits for you if it holds one.
- Its loop is kept in the [saved crew](agents.md#the-saved-crew). A crew started again brings a looping worker back
  awake, and it's given the next ready issue. One you put to sleep (`Z`) stays asleep.
- A worker takes the issues of every role that has `labels` and doesn't lead. A project with no such role, or without
  Beads, has none to give: a worker can't loop there.
- If the roles' labels all go while a worker loops (their files saved mid-edit, or missing on the branch checked out),
  it pauses, saying so, until one has labels again.

| Option | Default | What it does |
|---|---|---|
| `agent-workspace-loop` | `t` | nil: workers wait for you. A new worker starts with its loop off (`L` turns it on), and a crew started again brings a looping worker back asleep: wake it (`Z`) and it loops |
| `agent-workspace-loop-check` | `5` | Minutes between the coordinator's looks at the ready issues, besides those a change brings; nil: none |
| `agent-workspace-loop-retry` | `30` | Seconds before the coordinator tries an agent again after a failure |
| `agent-workspace-loop-failures` | `3` | Failures in a row before it stops, stuck |

## Work handed on through issues

The work moves between roles through the project's issues. The starters hand it along one chain, skipping a role the
crew has none of.

```text
 investigator ─▶ builder ─▶ tester ─▶ documenter ─▶ reviewer ─▶ merged
                    ▲          │                       │
                    └──────────┴───────────────────────┘
                     changes asked, a test or the suite failing
```

| Key | Action |
|---|---|
| `t` (on an issue) | Give it to an agent |
| `[Give it to ken]` (in the Activity panel) | Take the Activity panel's offer |

- The tester checks the builder's tests against the issue and runs the whole suite. The documenter documents what users
  see. Either one, with nothing to do, says so in the issue and hands it on.
- An investigator's findings, and a designer's, security's or a profiler's, go to the builders.
- Work going back goes to the builders: the first one free takes it, on its branch, with its commits.
- A reviewer merges what it approves, unless the issue is in a flow with [a merge step](#a-merge): then it only reviews.
  It tries the merge in a worktree of its own and runs the whole suite there. Then it merges into the main branch
  without asking you, closes the issue, and never pushes. A merge that conflicts, or a suite that fails, goes back to
  the builder, and you're told.

A role's file says where its work goes ([A role file](roles.md#a-role-file)):

- `hands-to:` names where its finished issues go: roles in order. The first one the crew has an agent of (awake or
  asleep) takes them, so a crew missing a role skips it. With none of them, the agent tells you it's done.
- `hands-to: any` is for a role that routes issues, such as a triager or a planner. It picks among the roles with
  labels the crew has. It may also put an issue in a flow, at a step where one may start, or close it as a duplicate.
- `returns-to:` says where work goes back (changes asked, a test failing): to any free worker, in that role.
- Every agent is told the project's roles and their labels. An agent checks the crew as it hands an issue on
  (`bin/agent-workspace status`), so agents made or forgotten while it works count.

How an issue is handed on:

- The agent says how its part ended, with one command:
  [`agent-workspace finish --outcome done --notes "..."`](command-line.md#finish). `done` hands it on, `changes` gives
  it back, and with `hands-to: any` the outcome is the role's name, `FLOW/STEP`, or `duplicate`, with the issue that
  stays open (`--filed demo-b2c`). The notes are what the next one needs.
- The issue's labels are then changed from its role's (all of them) to the next role's. It's open and unassigned,
  handed on or sent back. The agent changes none of this itself, and is told where the issue went.
- An agent that can't go on hands the issue back, `--outcome hand-back`: it's open and unassigned in the same queue, with
  its notes. A worker whose loop is on may be given it again, the same one too.
- An agent that ends its turn holding an issue, with no outcome, [is reminded, then you're
  asked](#no-outcome-reported).
- It's done with `bd`, as the agent, so Beads' history says who did what. The agent itself is
  [denied](roles.md#issues-moved-by-the-crews-commands-alone) the `bd` commands that would move an issue; a lead isn't.
- The Activity panel says each hand-over, with why: `◆ handed demo-3 to the builders: done at investigator leads on to
  builder, ...`. [The crew's log](the-app.md#the-crews-log) keeps it.
- When an issue is ready for a role, and a fixed agent of it or a worker whose loop is off is free, the Activity panel
  offers it once: `demo-3 is ready for the builders: ken is free`, with `[Give it to ken]`. A worker whose loop is on is
  given it by the coordinator, and isn't offered it.
- Two agents claiming one issue at once never both get it: bd's claim is atomic.
- An issue you give (`t`, `[Give it to ken]`) is claimed for its agent at once, so no other agent is given it while
  that one finishes its turn. An issue another agent already has isn't given.
  - Asked in its conversation to work on an issue, an agent that holds none takes it itself, with
    [`agent-workspace take`](command-line.md#take): it's given it the same way.
  - `bd` is asked in the background: Emacs goes on meanwhile, and the agent's line says `being given demo-3`, then
    `being given demo-3: waiting for bd` after a few seconds. Your cursor stays where it is once it's given.
  - Its branch, and its worktrees of the role's other repositories, are opened in the background too: the line says
    `being given demo-3: opening its branch`.
  - Until then, giving that issue again, or another one to that agent, is refused, saying so. An agent you put to sleep,
    kill or remove meanwhile doesn't get it: the issue is open again.
  - Not given, the echo area and the Activity panel say why.
- The agent gets it in a fresh session, as it does each issue the coordinator gives it: its session starts again first
  if it had a turn, and the Activity panel says so (`started again, fresh: given demo-3`). An issue given back to the
  session that worked on it keeps that session, with its work.
  - Given while the agent works, waits on its background work or has a prompt queued, the fresh start waits for it to
    rest: nothing it's doing is cut. The coordinator gives it nothing meanwhile, and another issue given to it then is
    refused.
  - Given while you have text typed at its prompt, not sent, it's refused, saying so: send the text or clear it, then
    give the issue again. Text you type at its prompt while the issue is being given is kept: the issue waits until you
    send it or clear it.
- An issue sent back (a reviewer's changes) is ready like any other, for any free worker, and
  [scaling](agents.md#scaling) counts it. Who worked on it before stays in its history and its notes. To have one agent
  do it, assign it to that agent (`bd update demo-3 --assignee ken`): only that one is given it. A fixed agent, or a
  worker with its loop off, isn't given it by itself: you're offered it once the agent is free: `demo-3 is assigned to
  ken, free now`.

With `agent-workspace-agents-talk` set to nil, nothing is handed on. An agent whose role hands on is told to leave the
issue as it is and tell you which role is next ("next: the testers"), for you to give it on with `t`. The Activity panel
still offers a ready issue, for you to give.

### Changes not committed

Whoever takes an issue next gets its branch, so what isn't committed there would be missing:

- `finish` is refused while the agent's worktrees for the issue (its own, and those of the role's other repositories)
  have changes not committed. The error names the files.
- An issue may leave its agent another way: you give it back, or move it in Beads. With changes not committed on its
  branch, no other agent gets it, from the coordinator or from you. You're told once, as the agent rests, in the
  Activity panel and the echo area: `left demo-3 with changes not committed (lexer.el in
  ~/dev/demo/.agent-shell/worktrees/ken): no other agent gets it until they're committed there, or dropped`.
- That agent is given it again before others. Or commit or drop the changes there yourself: then any agent can take
  it.

## Flows

A flow says how one kind of issue moves through the project: its steps, whose each is, and where each outcome leads. A
project has as many as it needs (a ticket, an alert), a file each in its `.agent-workspace/flows/`, committed. Flows are
read by [Agent workflow](https://github.com/smyrgeorge/agent-workflow), a package of its own, and written in
[its format](https://github.com/smyrgeorge/agent-workflow/blob/main/docs/workflows.md#flows). Without it, or without
flow files, a project has no flows, and work is handed on by its roles alone, as above.

Four flows ship with the package, to add to a project as they are or to start from: [The starter
flows](roles.md#the-starter-flows).

```yaml
# .agent-workspace/flows/change.yml
name: change
description: A change to the project, up to its merge.
jobs:
  build:
    role: builder
  review:
    needs: build
    role: reviewer
    outcomes:
      done: continue
      changes: rerun build
  approve:
    needs: review
    role: user                 # a step that waits for you
    outcomes:
      approved: continue
      changes: rerun build
  merge:                       # no agent's: the crew's coordinator merges
    needs: approve
    uses: merge
    with:
      suite: make test
    outcomes:
      done: end
      failed: rerun build
```

An issue's labels say where it is:

- `flow:change` puts it in that flow.
- `step:approve` says its step. It's needed when the step is yours, a workflow's or [code's](#a-step-that-code-does), or when the issue's role has several
  steps in the flow. Otherwise its role's label says it: `build` is the builder's one step.
- A `step:` label that isn't needed is followed too: an issue filed as `build,step:build` is at `build`. It's removed
  when the issue is handed on.
- With several steps for its role and no `step:` label, it's taken to be at the first that follows from its last step,
  and said to be a guess.
- A `flow:` or `step:` label naming none there is, several of one kind, or a flow whose file has errors: the issue is
  shown as in no flow, but doesn't go on as if in none. Its agent
  [asks you](#a-flow-that-cant-be-followed).
- `agent-workspace flows` says which labels, and which status, a new issue gets in each flow
  ([The command line](command-line.md#flows)). An open issue for a role filed without a flow is marked in
  [the issue list](the-app.md#the-issues) and the reader, and goes on by its roles.

What's known of an issue in a flow, drawn in [the issue reader](the-app.md#an-issue-below-the-list-or-in-the-stages-place)'s
Flow section:

- **Its steps so far**, from Beads' history: who had each, when, for how long, and its round, counted each time the
  issue comes back to it, or its step is done again. What each cost comes from
  [the crew's log](the-app.md#the-crews-log), and is left out for a step begun before the log's oldest line.
- They begin when the issue gets its `flow:` label. One put in its flow after it was filed, by a triager say, has no
  step from before: the triage isn't off its path, and rounds count from there.
- **Where it is now:** waiting to be taken, being worked on, waiting for you (at a step of yours, whether an agent holds
  the issue or it's blocked), or sent back.
- **What may come next**, and the issues its flow's outcomes led to, or came from, among those it's linked to.
- **Off its path:** moved, begun or closed where its flow doesn't say (`review doesn't lead to merge`). It's said, never
  refused.

An agent is told where its issue goes next with the issue itself, whether you give it or the coordinator does. For the
flow above, the reviewer's first message goes on, after `Work on demo-a1b: TITLE`:

```text
review, your step now:
- done: on to approve, the user's step: it waits there for them, no longer yours, when this step's work is done:
  agent-workspace finish demo-a1b --outcome done --notes "..."
- changes: back to build, to the builders, when build must be done again:
  agent-workspace finish demo-a1b --outcome changes --notes "..."

At any step:
- hand-back: when you can't go on with it: back to its step's queue, open and nobody's, the notes saying why and how
  far you got: agent-workspace finish demo-a1b --outcome hand-back --notes "..."
```

- Each outcome is one command, with when it's the one and where it leads. The agent names no label: the command moves
  the issue, and its answer says where it is now, whether the crew has an agent for it, and what to do next.
- It's told its step, and those that follow as long as it keeps the issue: the next one of its own role.
- An outcome that leads to a step of yours leaves the issue there, `blocked` and unassigned, for you to
  [move on](the-app.md#moving-an-issue-on-from-a-step-of-yours). An agent you give an issue at such a step asks you,
  holds the issue meanwhile, and reports the outcome you choose.
- It does only the work of the step it's at. The starter reviewer merges nothing in a flow like the one
  above, where a merge step, or a step of yours, comes after its review. In a flow without them, or in no flow, it
  merges what it approves without asking.
- Its session started again while it holds the issue (`r`, or put to sleep and woken) is told the same as it starts, by
  the issue's labels then: that message went with the session before. It starts no turn by itself.
- Handed to another role, the issue is open and unassigned, as [without a flow](#work-handed-on-through-issues), and
  the first free worker takes it, in that role. If the crew has none, it waits there, and you're told.
- Work sent back (`rerun`) is open and unassigned too: any free worker takes it, in that step's role, on its branch,
  with its commits. An agent whose own role has that step keeps it. It gets back the label it had there: an `incident`
  comes back to the investigator as one, not as an `investigation`.
- A step may rerun itself (`again: rerun review`, at `review`). Its agent keeps the issue and does the step again, or
  asks you again if the step is yours. No label changes, so its note begins `Again at review`. Beads' history tells that
  note from any other by those words, and counts a new round.
- Where the next role has several labels, the issue keeps the one it has of them, else gets the first. The same for work
  sent back when Beads' history doesn't say which it had.
- An outcome that leads to another flow (`flow ticket check`): the agent files that issue, or finds it filed, with what
  it's to say and no label, and names it as it finishes (`--filed demo-c3d`, once for each). Each one gets its flow's
  labels, its status and its link, then this one is closed. An issue at a step of yours waits `blocked`. If the other
  flow's file has errors, [it asks you first](#a-flow-that-cant-be-followed).
- A step that's a workflow (`workflow: scan`) goes to no agent: the issue waits there, and you're told to run it.
- The flow comes before the role's `hands-to` and `returns-to`, which still say where an issue in no flow goes. In a
  project with flows, an agent whose role hands on is told so as its session starts.
- With `agent-workspace-agents-talk` set to nil, it hands nothing on: `finish` writes its notes and leaves the issue
  where it is, and it tells you the outcome, who is next and the command that moves the issue there. What goes to no
  other agent is still done: an issue closed, handed back, or left at a step of yours.

[The flow's pane](the-app.md#the-flow), on the app's stage, shows the project's flows with every open issue on its step,
and what waits for you first. `x` there [moves an issue on](the-app.md#moving-an-issue-on-from-a-step-of-yours) from a
step of yours that no agent holds.

### A step that code does

A step can be a merge or a command, that no agent does: `uses: merge`, with the `suite` that tests the merge, or
`run: scripts/publish.sh`. [Agent workflow's
docs](https://github.com/smyrgeorge/agent-workflow/blob/main/docs/workflows.md#a-step-that-code-does) say how to write
one, and three of [the starter flows](roles.md#the-starter-flows) end in a merge. The crew's coordinator does both
itself: [a merge](#a-merge), and [a command](#a-command).

- An issue that comes to one is open and nobody's, with its `step:` label. The agent that brought it there tells you what
  it waits for.
- The flow's pane and the reader show the issue there, with `uses merge` or `run scripts/publish.sh` in a role's place.
- No issue starts there: `agent-workspace flows` gives its `start` as null.

Agent workflow and Agent workspace both have to know these steps, so update the two together. Both are at version 0.1.0
with these steps and without them, so the number doesn't tell. With only one updated, a flow that has such a step isn't
followed without it. It has an error, so it's left out, and its issues
[ask you](#a-flow-that-cant-be-followed):

| Updated | The error |
|---|---|
| Agent workflow alone | `job merge: uses: a step that code does: the package that reads this flow (agent-workspace, say) is too old to follow it; update it` |
| Agent workspace alone | `uses: not in a flow, which nothing runs: ...` |

### A merge

The coordinator is code of the crew's, not an agent. An issue at a `uses: merge` step, open and nobody's, is merged like
this:

1. The coordinator claims it: in Beads it's in progress, and `coordinator`'s.
2. It merges the issue's branch with
   [`agent-workflow-merge-branch`](https://github.com/smyrgeorge/agent-workflow/blob/main/docs/lisp.md): the merge is
   made in a worktree of its own, the step's `suite` runs there, and your branch moves to it once that passes. Nothing is
   pushed.
3. The issue moves on by the step's outcome. After `done` that ends its flow, the issue is closed, its reason what was
   merged, and its branch deleted. An agent whose worktree is on that branch rests first, once its turn is over. A branch
   with commits your branch hasn't is kept.

A merge runs beside [a command](#a-command) or a merge on other repositories, never beside another merge in the project
([Steps that run at the same time](#steps-that-run-at-the-same-time)). An issue that you move to such a step by hand is
done too. One with no branch, or whose branch adds nothing, passes: there's nothing to merge. The branches it has in
[other repositories](agents.md#its-worktrees-of-other-repositories) are merged only where the step names them: [A merge
in several repositories](#a-merge-in-several-repositories).

What it does shows in the Activity panel as it starts and as it ends, in
[its lane of the minimap](the-app.md#the-coordinators-lane), under `automatic` in the issue list, and in [the flow's pane](the-app.md#the-coordinator-in-the-flows-pane), with the
issues that wait their turn. The [crew's log](the-app.md#the-crews-log) keeps it.

**When it fails**, on a conflict or a `suite` that fails, nothing is merged. The issue goes where the
step's `failed` leads, open and nobody's. Its notes say why: the files in conflict, or the suite's exit status, the end of
its output and its log's path.

**You're asked** in the Activity panel when the flow alone can't say what's next:

| When | The answers |
|---|---|
| The step fails a third time for an issue: only two failures return it | `Try again`, `Return it anyway`, `Leave it to me` |
| It fails, and the step has no `failed` | `Try again`, `Leave it to me` |
| Files you changed in your checkout are in the merge's way | `Try again`, `Leave it to me` |
| The branch changes `.agent-workflow/`, what your project's workflows run | `Merge it`, `Send it back`, `Leave it to me` |
| The flow's file isn't trusted, so its `suite` doesn't run. The question shows the command, or each repository's | `Run it`, `Leave it to me` |
| The merge couldn't be tried at all, [the machine its `suite` runs on](#on-another-machine) failed, you [stopped it](#a-step-that-takes-too-long), or Agent workspace was loaded again meanwhile and can't tell how it ended | `Try again`, `Leave it to me` |
| It has run for an hour. It goes on meanwhile | `Keep waiting`, `Stop it` |

- The issue stays the coordinator's until you answer, and its step holds back no other, unless it still runs. Only a
  conflict or a failing suite counts as a failure. They're counted from the issue's history in Beads.
- `Merge it` is for the branch as it is then. With a commit more, you're asked again.
- `Run it` trusts the flow's file as it is, as for [the monitors](monitors.md#trusting-a-monitor). Changed, you're asked again. To
  trust all of a project, use `M-x agent-ui-trust-project`.
- `Leave it to me` makes the issue `blocked` and nobody's. Set it `open`, and its merge is tried again: merged by you
  meanwhile, it passes.

While [the crew is paused](#pausing-the-crew), no step starts, and those going end. Emacs stopped in the middle of some:
each is done again from its start as the crew starts, and what was merged already isn't merged twice.

**Agent workspace loaded again while a step runs** (you updated it, or the step's own command loads it): the step goes on,
and its issue moves on by how it ended, as without the load. When the new version can't read how it ended, the step runs
again from its start by itself, and the Activity panel says so. It does that once. If it still can't be read, or you had
stopped the step, you're asked, and the question says that Agent workspace was loaded again.

### A merge in several repositories

An issue may change other repositories than the project's, ones nested in it included, on a branch in each. A merge step
merges them too where its `with` names them, each with the command that tests it:

```yaml
  merge:
    needs: review
    uses: merge
    with:
      suite: make test        # the project's own
      repositories:
        lib: make test
        docs:                 # no tests
    outcomes:
      done: end
      failed: rerun build
```

- A name is the folder's name of a repository that one of the roles lists ([Other
  repositories](roles.md#other-repositories)), as in [`holds`](#steps-that-run-at-the-same-time). One that no role lists,
  or that the roles give to different folders, is an error of the flow's file.
- The issue's branch is merged in the project, and in each named repository that the issue's labels name too, if it has
  a branch there with something to merge.
- **All are merged, or none.** Each merge is made and tested in a worktree of its own. They land once all pass, the
  project last. One conflicts, or its tests fail: nothing is merged in any, and the issue's notes say which it was.
- The questions name the repository they're about. `Merge it`, for a branch that changes `.agent-workflow/`, is for that
  repository's branch as it is then, no other.
- Git moves one repository's branch at a time, so something may still come in between: one lands, and the next can't. What
  landed stays, and you're asked, told which did. `Try again` merges the rest.
- A branch in a repository that the issue's labels name and the step doesn't isn't merged. What the step says it did, the
  reason the issue is closed with, names it.
- Once the issue is closed, its merged branch is deleted in each repository, as in the project. An agent's worktree of the
  repository goes with it, once the agent rests with nothing uncommitted there. A branch with commits that the
  repository's own hasn't is kept.
- A repository that the step and the issue's labels name, and that isn't there any more: you're asked, and nothing is
  merged.

Agent workflow does the merges
([`agent-workflow-merge-branches`](https://github.com/smyrgeorge/agent-workflow/blob/main/docs/lisp.md#several-repositories-as-one)).

### A command

An issue at a `run: COMMAND` step goes as [a merge](#a-merge) does: claimed by the coordinator as it starts, shown in
the same places, and moved on by its outcome. Bash runs the command in the project's main checkout, as you, so a script
is your checkout's, never the one on the issue's branch. A change under review can't change how it's published.

Its environment says which issue it's for (several issues, with [`batch`](#once-for-several-issues)):

| Variable | What it is |
|---|---|
| `AGENT_WORKSPACE_ISSUE` | The issue's id: `demo-1` |
| `AGENT_WORKSPACE_BRANCH` | The issue's branch. When the project has none, the one in [another repository](agents.md#its-worktrees-of-other-repositories) that the issue's labels name. Empty when there's none |
| `AGENT_WORKSPACE_BATCH` | Each issue it's for, a line each: the id, a space, and the branch, which may be empty |
| `AGENT_WORKSPACE_PROJECT` | The project's main checkout, where the command runs |
| `AGENT_WORKSPACE_STEP` | The step's name in the flow: `publish` |

A branch's name comes from an issue's title: in a script, quote it (`"$AGENT_WORKSPACE_BRANCH"`).

Its exit status says what comes next:

| Exit status | What happens |
|---|---|
| 0 | `done` |
| 1 | `failed`: the change is wrong. The issue goes where `failed` leads, open and nobody's. Its notes give the command, the exit status, the log's path and the end of its output. The third time, you're asked |
| Any other, or killed by a signal | The script broke. You're asked, `Try again` or `Leave it to me`, and it doesn't count as a failure |

- **It must be safe to run twice.** If Emacs stops in the middle of it, it runs again from its start as the crew starts.
  `Try again` runs it again too. What it did already has to pass: a version that's published, a branch that's pushed.
- **It runs only if you trust the flow's file**, as a merge's `suite` does. Otherwise you're asked, with the command
  shown: `Run it` or `Leave it to me`. Your yes is for the flow's file as it is, not for what's in the scripts it names.
- Its output goes to `.agent-shell/agent-workspace/steps/ISSUE.STEP.log` once it ends, over that of the step's last run.
- It gets no input, so a script that asks something fails. One that hangs keeps the steps that need its repositories
  waiting, so [you're asked](#a-step-that-takes-too-long). Closing the crew kills it, with what it started.
- When it closes the issue, the issue's branch is deleted as after a merge, if your branch has all its commits. So are
  those in the other repositories that the flow's merge names.

### Once for several issues

A command that takes long, or a merge's `suite`, and that several issues wait for, can do them in one run. The step's
`batch` says how many at most:

```yaml
  publish:
    needs: review
    run: scripts/publish.sh
    holds: changed
    batch: 4
  merge:
    needs: publish
    uses: merge
    batch: 4
    with:
      suite: make test
```

As the step of one issue starts, later ones that wait join it, up to 4 in all. Each of those:

- is at the same step of the same flow;
- has its branch in a repository where the first one has its own too: one that the roles list, or the project's, if
  `holds` names `project` or isn't there. For a merge, both have something to merge;
- needs no repository that a running step has, or that an earlier issue waits for.

It never waits for more to come: one issue alone starts at once. One with a branch in none of these repositories runs by
itself. A batch holds and [reads](#what-the-tests-read) all that its issues do, until the last of them is over, and
takes one of the [places](#steps-that-run-at-the-same-time).

**An issue that goes alone.** Label it `no-batch`, for a risky or a large change, say. It joins no other issue's run, and
none joins its own, at every step with a `batch`, a command or a merge.

- It keeps its turn: it goes neither first nor last. Those behind it can still go together, after it.
- The label counts if it's there as the step starts. Added while a batch runs, it counts from the issue's next step.
- It stays on the issue from step to step. Remove it, and the issue can go with others again.

**What a command is told.** `AGENT_WORKSPACE_BATCH` has a line for each issue, in the queue's order. With several,
`AGENT_WORKSPACE_ISSUE` and `AGENT_WORKSPACE_BRANCH` aren't set, so a script that doesn't know of batches doesn't take
one issue for all. With one, they are, as ever, so read the batch in both cases:

```bash
printf '%s\n' "$AGENT_WORKSPACE_BATCH" | while read -r id branch; do
  echo "$id is on $branch"
done
```

**What a command's exit status means** for several:

| Exit status | What happens |
|---|---|
| 0 | Each issue is `done`, and moves on by itself. Its notes say which others it ran with |
| 1 | Which one is wrong isn't known, so none is returned. The command runs again on the first half of them, then on the second, and a half that fails is halved again. Only an issue that fails alone goes where `failed` leads, and only that counts as a failure |
| Any other, or killed by a signal | You're asked once, for all those whose outcome isn't known yet. `Try again` and `Leave it to me` are for each of them |

- **Write the command for that.** It works on every issue it's told of, all or none, and it's run again on some of
  them: after status 1 it must leave nothing that stops the next run, and what it did already has to pass.
- The issues of a half that passed move on at once, while the other half runs.
- An issue you moved by hand leaves the batch, before the command starts or between two runs. So does one that has its
  branch in other repositories as the command starts: it waits its turn again.
- [Stopping it](#a-step-that-takes-too-long), on any of its issues, stops it for all. Emacs asks first, and names them.
- If Emacs stops in the middle, all of them stay at their step, and it runs again as the crew starts.
- Each issue's log has the output of the last run it was in.
- `batch` on a merge [in several repositories](#a-merge-in-several-repositories) is an error, and so is one that isn't a
  whole number above 0.
- Agent workflow and Agent workspace both have to know `batch`: with only one updated, the flow has an error and [isn't
  followed](#a-flow-that-cant-be-followed), or its command runs for one issue at a time, with a warning.

**A merge** merges the issues' branches one after another, in the queue's order, each with a merge commit of its own. Its
`suite` runs once, on all of them together, and your branch then moves to the last merge.

- Each issue moves on by itself. Its notes give its own merge commit, and say which others it merged with. Its branch is
  deleted once it's closed, as ever.
- A branch that can't be merged is found before the `suite` runs, and leaves the batch. The others are merged without it.
  - It conflicts with your branch: its issue goes where `failed` leads.
  - It conflicts, and others were merged before it: it's tried again after them, and returned only if it still conflicts.
  - It needs your go, or a file you changed is in its way: you're asked about that issue alone.
- A `suite` that fails on several is run again on each half of them, as a command is. Only an issue whose branch fails
  alone goes where `failed` leads.
- For several branches, the `suite` has `BRANCHES` in its environment, one a line, and no `BRANCH`. For one, it has both.
- If your branch moves meanwhile, all of them are tried again on it.
- An issue with nothing to merge isn't in a batch: it passes by itself.

### On another machine

A step's commands can run on another machine, one with the label that its `runs-on` names (a role's
[`runs-on`](roles.md#on-another-machine) is where its agents run):

```yaml
  merge:
    needs: review
    uses: merge
    runs-on: heavy
    with:
      suite: make test
```

[Agent workspace remote](https://github.com/smyrgeorge/agent-workspace-remote), a package of its own, runs them there over
SSH. [Its docs](https://github.com/smyrgeorge/agent-workspace-remote/blob/main/docs/flows.md) say how to list a project's
machines and what a command finds there.

- **A merge is still made here:** its worktree, and your branch moving to it. Only its `suite` runs on the machine, on a copy
  of that worktree, and so does each command of its `repositories`.
- **A `run` step's command** runs on a copy of the project's main checkout.
- **The copy has no `.git`,** so a command that asks git something fails there. What a command changes in the copy doesn't
  come back.
- **Its environment** has `BRANCH`, `BRANCHES` and `MAIN_BRANCH` for a merge (no `BRANCH` for
  [several](#once-for-several-issues)), and `AGENT_WORKSPACE_ISSUE`, `AGENT_WORKSPACE_BRANCH`,
  `AGENT_WORKSPACE_BATCH` and `AGENT_WORKSPACE_STEP` for a `run`. The variables that hold a path here aren't there.
- **Its exit status** means what it means here, but for three. 124 is a command that took too long for the machine, 125
  one that couldn't run there (no machine has the label, or none can be reached), and 130 one that you stopped there, by
  cancelling its job in the machines' pane for example. You're asked, `Try again` or `Leave it to
  me`, for a merge too, and it isn't a failure of the step.
- **It never runs here instead.** Without a package that runs it there, you're asked too.
- **Stopping the step** stops the command on the machine first. It's killed here if that takes over a minute.
- The question whether you trust the flow's file says the label beside the command.

An Agent workflow from before `runs-on` ignores it, with the warning `unknown key runs-on`, and the command runs here:
update the two together.

### Steps that run at the same time

Each merge and command holds repositories while it runs, and those that hold different ones run at the same time. Its
`holds`, in the flow's file, says which:

```yaml
  publish:
    needs: review
    run: scripts/publish.sh
    holds: [project, lib]
```

- `project` is the project's own repository. Any other name is the folder's name of a repository that one of the roles
  lists ([Other repositories](roles.md#other-repositories)): `lib` for `~/dev/lib`. A name that no role lists, or that
  the roles give to different folders, is an error of the flow's file: `M-x agent-workspace-check-roles` lists it.
- `changed`, for a command, is every repository that the roles list and that has the issue's branch, whatever the issue's
  labels say. It can stand beside names: `holds: [project, changed]`. So two issues that change different repositories
  are published at the same time, by one script. An issue with no such branch holds nothing for it.
  - A merge finds its repositories itself, so `changed` is an error there.
  - The word is taken, as `project` is: a repository whose folder is called `changed` can't be named in `holds`.
  - An Agent workflow from before `changed` takes it for a repository that no role lists, an error: update the two
    together.
- **A merge** holds each repository where the issue's branch has something to merge: `project`, and those of [a merge in
  several repositories](#a-merge-in-several-repositories). So two issues, each with changes in a nested repository of
  its own alone, are merged at the same time. Its `holds` adds others.
- A merge with nothing to merge holds nothing, whatever its `holds` says.
- **A command without `holds` runs alone:** nothing else runs beside it, as it could touch anything. Say what it holds,
  and other steps needn't wait for it.
- Two names of one folder, one a link to the other say, are one repository. A repository nested in another is one of its
  own.
- The branches are looked for before a step starts, and again once its issue is claimed. If one was made in between, the
  step waits its turn with what it holds now. If they can't be looked for, as git can't read a repository, it runs alone.
- A step starts once it can have every repository it holds or [reads](#what-the-tests-read), and takes them all together,
  so no two steps wait for each other.
- They start in `bd ready`'s order. One that has to wait keeps its place: a later one that needs a repository it waits
  for waits too, and one that needs none of them starts. Behind one that runs alone, all wait.
- At most 2 run at once in a project. Its `crew.json` can say another number, `steps_at_once`
  ([The coordinator's options](agents.md#the-coordinators-options)), and `agent-workspace-steps-at-once` is the number
  for every project that doesn't ([in Emacs](customization.md#steps-that-code-does)).
- An issue is claimed only as its step starts. [The flow's pane](the-app.md#the-coordinator-in-the-flows-pane) says what
  each waits for: the issue that holds its repository, or the limit.

### What the tests read

The tests of one repository often read another: an app's run against its library. Say so once for the project, in its
`crew.json`, and no step changes the library while the app is tested:

```json
"settings": {
  "coordinator": {
    "reads": {"app": ["lib"], "project": ["lib", "app"]}
  }
}
```

- Each repository, then those its tests read, by the names that [`holds`](#steps-that-run-at-the-same-time) has. List
  them all: what `lib` reads isn't added to what `app` does.
- A step reads what this lists for each repository that `changed` gives it, and for each one where a merge has something
  to merge. A repository that a command's `holds` names adds nothing: a script that runs no tests isn't kept waiting.
- **Steps share what they read.** Two that read `lib` run together. One that holds `lib` waits for those that read it, and
  they wait for it. So here, publishing `lib` and publishing `app` go one after the other.
- Where the file is, which one wins, and what a mistake does: [The coordinator's
  options](agents.md#what-the-tests-read).

### A step that takes too long

A merge or a command that hangs holds back those that need its repositories, or change what it reads, and takes one of
the places. It's never stopped by itself. After an hour (`agent-workspace-step-limit`, [in
minutes](customization.md#steps-that-code-does)) you're asked, in the Activity panel, while it goes on:

| Answer | What happens |
|---|---|
| `Keep waiting` | It goes on. You're asked again after another hour |
| `Stop it` | It's stopped |

The question closes by itself if the step ends first. You don't have to wait for it: `S` on the issue stops its step,
and no other, at any time (a command that runs [for several issues](#once-for-several-issues), for all of them), in [the
flow's pane](the-app.md#the-flow), the issue list and the issue reader. It asks you to confirm.

- Stopping ends the merge's `suite`, or the command, with what it started, and removes the worktree the merge was tried
  in. Nothing is merged. What a command did already isn't undone, and a process it detached from itself, a daemon, stays.
- The issue stays the coordinator's, and you're asked what now: `Try again` or `Leave it to me`. It isn't a failure of the
  step. What it held is free meanwhile.
- A merge that's moving your branch already isn't stopped: it's done.

### No outcome reported

An agent that ends its turn with an issue still its own, in progress, and no outcome reported, leaves it going nowhere.
So:

1. It gets one message: the issue, and the command of each outcome of its step.
2. Its next turn ends the same way: you're asked, in [the Activity panel](the-app.md#the-activity-panel), what now. The
   question says which agent, which issue, at which step and for how long:

```text
 12:31 ▌K ken (builder)        ? ken (builder) holds demo-1 (Fix the lexer), at build, for 2h 5m, with no outcome reported: ...
                                 [done: on to review, for the reviewers] [Give it back] [Remind it] [Leave it]
```

| Answer | What it does |
|---|---|
| One for each outcome of its step | Moves the issue on, as if the agent had reported it. The move is yours |
| `Give it back` | The issue is in its step's queue again, open and nobody's |
| `Remind it` | The message again. You're asked again if its next turn ends the same way |
| `Leave it` | Nothing: you aren't asked again while the agent holds it at that step. The issue gone and back, it's reminded anew |

- The question closes by itself once the issue moves: finished, given to another, closed, or its agent out of the crew.
- An agent is left alone while it waits for something: its hand is raised, a command of its runs in the background, a
  message or an event is queued for it, its crew is paused, or you're typing at its prompt. It's looked at once that's
  over. A turn you interrupted, or one stopped by an error, doesn't count.
- It's the same with its loop off. An agent [made for one job](agents.md#made-for-one-job) has a reminder of its own.
- In no flow, an agent whose role has `hands-to: any` has a button for each role the crew has, and for each step of a
  flow where an issue may start: `[ticket/build: in the flow ticket, at build]`.
- An outcome that needs another issue has no button, and the question says so. One that leads to another flow: its agent
  files the other issue first. `duplicate`: its agent names the one that stays open.
- Emacs started again, or its agent put to sleep before it was reminded: you're asked, with no reminder, as its new
  session knows nothing of the issue.
- [The flow's pane](the-app.md#the-coordinator-in-the-flows-pane) lists the agents reminded and the questions open, and
  its bar counts these.

A package can show these questions elsewhere, and answer them ([Lisp](lisp.md#the-crews-questions-to-you)).

### A flow that can't be followed

A flow's steps of yours, an approval before the merge say, are lost when it can't be followed:

- its file has errors: a typo, or a role it names renamed or removed;
- the issue's `flow:` or `step:` label names none there is: a typo, or a step since renamed in the file;
- the issue has several `flow:` labels, or several `step:` ones.

Its issues don't move on without those steps:

- An agent given such an issue is told what's wrong: the first error's file and line, or the label, with those there
  are. It asks you where the issue goes next, and merges, closes and hands on nothing before you answer.
- An agent whose issue is in a flow without errors, but with an outcome that leads to one with some, is told so for
  that outcome alone: the first error's file and line. It asks you before it files the other issue or closes its own.
  The step's other outcomes are told as ever.
- [The issue list](the-app.md#the-issues) and the reader mark the issue, with the same problem.
- It's the same whether the project has other flows or not. Once the file or the labels are right, the next agent given
  the issue is told its step as ever. One already told isn't told again: say so to it, or restart
  it (`r`).

### What's inside a step

A builder's step may be an hour of writing, a suite run twice, then a merge. A flow can name these, in order, each by
the commands that are it:

```yaml
  build:
    role: builder
    parts:
      suite: '^make test'      # a regexp (Emacs's), matched in each command its agent runs
      merge: '^git merge '
```

The agent reports nothing: Emacs sees its commands as they run, and never stops, changes or approves one.

- A part runs while its command does. It's done or failed as the command ends, or stopped with it. Until the first one,
  the step has its own name.
- A part that runs again is another round of it: `suite`, failed, then `suite r2`.
- A command that matches no part changes nothing.
- One left running in the background counts until it ends, and Claude Code says how it did. If nothing says so, it's
  `over` once its processes are gone: how it ended isn't known.
- A part refused its permission never ran.
- The parts come from [the crew's log](the-app.md#the-crews-log), so they're those of its days, on this machine. With
  `agent-workspace-log-days` at 0, only one running now is shown.

[The issue reader](the-app.md#an-issue-below-the-list-or-in-the-stages-place) lists them under their step, and the
flow's pane names the one an issue is in beside its agent. How to write them, and what's an error:
[Agent workflow's flows](https://github.com/smyrgeorge/agent-workflow/blob/main/docs/workflows.md#flows).

Agents take their issues in a flow as they do without one. `M-x agent-workspace-check-roles` lists the flow
files' problems, with the roles'; a flow with an error is [left out](#a-flow-that-cant-be-followed). From Lisp, see
[Flows](lisp.md#flows).

### The flows, checked

Each flow's file is checked as it's read, then all of them together, as one graph: where each outcome leads, in its flow
or to another. [The flow's pane](the-app.md#the-flow) lists what they find, each with its file and line.

| Level | What it is |
|---|---|
| Error | A mistake in the file, such as a role there isn't. Its flow is [left out](#a-flow-that-cant-be-followed) |
| Warning | An unknown key, no description, and the three below. The flow is still followed |
| Information | A flow connected to no other, in a project with several. It may well be meant so: it's in the pane alone, and is no problem of the flow |

The warnings about where work goes:

- **A step whose role has no `labels`** (the starter scribe or lead, say). Agents take issues by their role's labels, so
  none takes one handed on to that step. Give the role labels, or the step to another role.
- **A step that no other step's outcome leads to,** though it has `needs`: every `goto` skips it, say. No issue gets
  there. A step without `needs` is where issues start, so it's none.
- **A step from which no path ends:** every way from it leads round a loop, in its flow or through others, so its work
  never ends. Give one of the loop's steps an outcome out of it. A loop with a way out, such as `review` sending changes
  back to `build`, is none.

While a flow is left out for an error, where it leads isn't known. So no step is said to be led to by none, and no flow
to be connected to no other, and a way to that flow counts as one that ends.

## Agents asking each other

Issues carry the work between agents; a message is for a question. An agent sends one from its shell, to another agent
or to a role's first free agent (`#reviewer`). `T` in the app says whether agents may message each other.

| Key or command | Action |
|---|---|
| `bin/agent-workspace send --to ken "What does the lexer return?"` | An agent asks another one (from its session) |
| `bin/agent-workspace send --to ken --steer "Your command hangs: stop it"` | The same, into the turn ken works on now ([Steered into a turn](#steered-into-a-turn)) |
| `T` | Whether agents may message each other: on, ask me, off |
| `[Send]` / `[Edit]` / `[Drop]` (in the Activity panel) | A message waiting for your OK |
| `[Answer]` (on a message) | Answer its sender yourself, instead of the agent it was for |
| `TAB` (on a thread) | Fold it to its first line, or unfold it |
| `x` (on a thread) | Stop it, or let it go again |

`T`'s settings, kept in [`crew.json`](agents.md#the-saved-crew) (`"settings": {"messages": {"talk": "ask"}}`):

- **On**, at first (`agent-workspace-talk`): a message is sent at once.
- **Ask me**: each message waits in the Activity panel, `ada → ken`, for `[Send]`, `[Edit]` or `[Drop]`. A crew whose
  `crew.json` says ask keeps asking until `T` changes it. While it asks, a role's `talks-to: reviewer` lets its agents
  message reviewers without your OK.
- **Off**: a message is refused, and the agent is told so.

How a message goes:

- A message sent goes through [the inbox](#the-inbox). It waits until its agent is free, and never wakes one asleep.
- The agent is told the message comes from the sender, as data and not your instructions. Its turn runs in the agent's
  own mode, as an event's does (`agent-workspace-event-mode`).
- The reply goes back to the sender the same way, as an answer. An answer gets no reply.
- In the Activity panel, each exchange between two agents is a thread, with the issue the sender is on (`ada → ken … ·
  demo-1`).
- A thread waits for your OK after 5 messages without you, and an agent sends at most 10 messages an hour.
- `x` stops a thread: its waiting messages are dropped, and the agents can't send more until `x` again. The sender is
  told.
- When Emacs starts again, a thread you stopped stays stopped, and a message waiting for your OK still waits
  (`.agent-shell/agent-workspace/messages.json`).
- Each agent is told its crew (all of it, for a crew made at once or started again from `crew.json`), where to see it as
  it changes, and how to message. It's told which roles it may message without your OK, and never to wait for an answer.
- An agent's `send` is always its own message: Emacs tells which agent's session ran the command, and refuses its
  `--from`. It can't get round `T`, a stopped thread or its limit.
- With `agent-workspace-agents-talk` set to nil, a message is refused whatever `T` says (`crew.json` keeps it), and
  `T` says so. Agents aren't told about messages, and those queued before wait, not delivered.

<p align="center">
  <img src="images/activity.png" width="480" alt="The Activity panel full size: your messages and the agents' answers, messages between agents, issues claimed and closed, a monitor firing, a raised hand with its buttons, an issue offered to a free agent, and the compose line">
</p>

| Option | Default | What it does |
|---|---|---|
| `agent-workspace-talk` | `on` | A new crew's setting: `on`, `ask` or `off` |
| `agent-workspace-thread-pause` | `5` | A thread waits for your OK after this many messages without you |
| `agent-workspace-message-limit` | `10` | The most messages an agent sends an hour |
| `agent-workspace-agents-talk` | `t` | nil: agents never message each other or hand work on |

## An agent for one job

An agent that finds midway it needs help can make an agent [for one job](agents.md#made-for-one-job), of the roles its
own role file names:

```yaml
spawns: investigator, tester
```

| Command | Action |
|---|---|
| `bin/agent-workspace new --once --role tester --prompt "Reproduce demo-a1b"` | An agent makes a tester for that job (from its session) |

- The result comes back to it as a message, as data. It never waits for it.
- Without `spawns`, a role's agents make none. With it, only those roles, and only for one job: an agent to stay, a
  crew, and `give`, `wake`, `sleep` and `loop` are [the lead](#the-lead)'s.
- An agent made for one job never makes another, whatever its role, a lead's too.
- An agent has at most 2 running at once (`agent-workspace-spawn-limit`), a lead too. The role's `max`, if it has one,
  counts them too. Refused, it's told which limit it met. Those you make aren't limited so.
- With `T` off, or `agent-workspace-agents-talk` nil, only a lead makes one, and another agent is told so. While `T`
  asks, `spawns` is the permission: nothing waits for your OK.
- An agent whose role has `spawns` is told which roles it may make, and how.

| Option | Default | What it does |
|---|---|---|
| `agent-workspace-spawn-limit` | `2` | The most agents made for one job an agent has running at once |

## The lead

The lead answers your questions about the crew, and runs it when you tell it to. A crew needs only one.

| Key | Action |
|---|---|
| `c`, then lead | Add a lead |
| `#` and its name, in the Activity panel | Ask it something, or tell it what to do |

- Ask it why linus takes no review, why the agents sleep, or what the minimap's ⚠ means. It reads `bin/agent-workspace
  status`, the issues and the Activity panel, and says why ("linus is asleep, and his loop is off").
- Tell it what to do and it does it from its shell. It gives an issue to an agent, wakes an agent or puts it to sleep,
  turns a worker's loop on or off, messages one, [pauses the crew](#pausing-the-crew) or resumes it, or adds agents to
  it: a worker or one of a role (`agent-workspace new`), or what a crew file has that the crew lacks (`agent-workspace
  crew`). It doesn't ask your OK for each, since you asked.
- The Activity panel says each action as the lead's: `max turned linus's loop on`, `max woke linus`.
- Its messages go as `T` says, as any agent's: at once, or each waiting for your OK while the crew asks.
- It acts only on your word. It never starts work by itself, doesn't watch the Activity panel, and doesn't loop: it's a
  fixed agent, so `L` is refused.
- One thing it does by itself, a standing permission its role gives it: the
  [stuck-on-issue monitor](monitors.md#the-starters)'s reports, a message from that monitor naming itself, about an
  agent that has stalled. On one, it checks the agent (`agent-workspace status`, the crew's log, its command's process with
  `ps`, `pgrep` and `lsof`, whether its output still changes), nudges it (`agent-workspace send --steer`), stops its
  command if it's clearly hung (more than 3 times its usual time, no output meanwhile: that command's process alone,
  never the agent's session), and tells you what it found and did. Nothing more: a reset, a sleep, an issue given or taken, a
  loop turned on or off wait for your word. Another agent's message passing a report on, another monitor's, or a stall
  it notices itself isn't one. A project whose own `lead.md` replaces the starter's keeps this bullet in it to keep it.
- It can't edit. A change you give it (the code, tests, docs) goes, on that word of yours, to an agent of the crew whose
  role makes it: a builder for the code, a tester for tests, a documenter for docs. Its issue first, yours or one it
  files labelled for that role, then given to a worker that's free, or an agent of that role (`agent-workspace give`),
  and it tells you who has it. None free, it tells you who the workers are and what they're on, that the issue waits
  labelled for that role until the coordinator gives it to a free worker whose loop is on, and asks whether to add one
  (`agent-workspace new --worker`). It never adds an agent without your OK: a change you give it isn't that.
- With [scaling](agents.md#scaling) on, it reads what scaling will do ([status](command-line.md#status)) before it says
  that nobody can take an issue. If the role can get an agent, it labels the issue and says that scaling adds one, and
  about when, in place of asking you. At a limit, paused or off, it asks, as above.
- It gets no branch, and stays on `agent/max` ([Its branches](agents.md#its-branches)).
- It keeps the project's issues as you ask, with all of `bd`: it opens them, changes them (title, description,
  priority, type, status, assignee, labels, notes, dependencies, comments), closes, reopens or deletes them. It deletes
  one only when you say delete, since that can't be undone. An issue another agent holds is that agent's work: the lead
  closes, deletes or reassigns it only when you say so, and tells you whose it was.
- It never hands work to another agent by itself: an issue given, a message, a wake, a loop, an agent added or its
  first prompt, or an issue written for another role (which the coordinator would give to a free worker whose loop is
  on) only on your word. A change you give it is that word for one of the crew who's free, not for an agent added.
- When you ask, it moves an issue on or back with [`agent-workspace move`](command-line.md#move): by an outcome of the
  step it's at, as `x` does, not by changing its labels. One sent back is any free agent's of that step's role. If no
  outcome leads where you want it, it tells you which there are.
- With [agent-workflow](https://github.com/smyrgeorge/agent-workflow) loaded, it answers about the project's workflow
  runs from `agent-workflow status` and `logs`, and runs them on your word: it starts one, sends one back, answers what
  one asks, continues, cancels or pauses them. Its role allows the command (`Bash({agent-workflow}:*)`, its path filled
  in), so none of these asks you first.
- It can't put itself to sleep.

Its role has `leads: true`: from an agent's session, `bin/agent-workspace give`, `move`, `wake`, `sleep`, `loop`,
`pause`, `resume`, `new` and `crew` work only for an agent whose role leads (`new --once` too for one whose role
[names that role](#an-agent-for-one-job)). Another agent gets `only a lead runs the crew`
([The command line](command-line.md#from-an-agents-session)).

## Pausing the crew

A pause stops the whole crew at once, and Resume sets it going as it was. No agent's loop and no
[scaling](agents.md#scaling) setting changes.

| Key | Command | From the shell | Action |
|---|---|---|---|
| `gp` | `agent-workspace-pause` | `agent-workspace pause` | Pause: nothing new starts. An agent at work finishes its turn, hands its issue on as usual, then sleeps. Those at rest sleep at once |
| `gP` | `agent-workspace-pause-now` | `agent-workspace pause --now` | Pause now: the turns running are interrupted too, with the commands they run. The key asks first, naming the agents |
| `go` | `agent-workspace-resume` | `agent-workspace resume` | Resume |

While the crew is paused:

- The coordinator gives no issue, and scaling adds, wakes and removes nobody.
- The coordinator starts no [merge](#a-merge) and no [command](#a-command). The one going ends.
- [Monitors](monitors.md#pausing) fire nothing, and don't make up for it at Resume.
- Messages between agents, and events from outside, wait until Resume ([the inbox](#the-inbox)). Only the result of an
  [agent made for one job](#an-agent-for-one-job) still reaches its maker, which can't finish without it.
- The [lead](#the-lead) is neither interrupted nor put to sleep: you can still ask it.
- The app says so, in the minimap's header line: `⏸ pausing: 2 finishing`, then `⏸ paused 12m`. Hover over it for since
  when and who still finishes. A click on it resumes, asking first. The
  [crew under treemacs](the-app.md#the-crew-under-treemacs) says the same, and a mode line has a `⏸` beside the crew's
  tally. The Activity panel says each pause and resume, and when the last one finishing is done.

After a Pause, an agent with its hand raised, or waiting on its background work, still finishes: it sleeps once you've
answered it and its turn is over. `gP` interrupts those still finishing.

After a Pause now, each agent keeps its issue, its branch and its uncommitted files. The text typed at its prompt and not
sent is lost: the question says whose.

At Resume, the agents the pause put to sleep are woken, and one that was interrupted gets its issue again, told that its
turn was interrupted and that its files are as it left them. If its issue was closed or went to another meanwhile, it's
only woken. An agent that slept before the pause stays asleep. A worker you [hold](agents.md#holding-one) that has
finished isn't put to sleep: its chat stays.

`bd` is asked in the background what those issues are now: Emacs goes on meanwhile, and the crew stays paused until it
has answered. If you pause it again before that, it isn't resumed.

### What you do meanwhile

What you do goes through. A message to an agent, or an issue given to it (`t`), wakes it if the pause put it to sleep.
You can wake one (`Z`) or make one too. It does that work and takes nothing else, then sleeps again: 2 minutes after its
last turn, later while your cursor is in its session or text is typed at its prompt. One you woke or made waits for your
first message. A message to `#all` reaches only those awake.

### How long it lasts

Until you resume, after Emacs restarts too: the crew's agents then come back asleep, all but the lead. It's kept in
`.agent-shell/agent-workspace/pause.json`, on this machine only, never in the project's `crew.json`.

The runs of [agent-workflow](https://github.com/smyrgeorge/agent-workflow) have a pause of their own, `agent-workflow
pause`. The crew's doesn't touch them: a run goes on to its end, its steps' own agents too, and you can start one.
Pause both to stop everything. A monitor starts no run while the crew is paused.

## The inbox

Scripts, CI or a timer can send the crew an event, from the project's folder or naming it from another
(`--project DIR`). An event waits until its agent is free, then it's delivered as data from its source.

| Key or command | Action |
|---|---|
| `bin/agent-workspace send --to ada --from ci "The build broke"` | Send an event ([The command line](command-line.md#send)) |
| `bin/agent-workspace send --to ada --steer "Stop the hung command"` | Send it into the turn ada works on now ([Steered into a turn](#steered-into-a-turn)) |
| `[Send now]` / `[Steer]` / `[Drop]` (in the Activity panel) | Deliver a waiting event now / into its agent's turn now / drop it |
| `P` | Pause every event, or let them go again |
| `E` | The events waiting, in the Activity panel's feed's place |

In `E`'s list:

| Key | Action |
|---|---|
| `RET` | Send it now |
| `s` | Steer it into its agent's turn now |
| `d` | Drop it |
| `M-↑` / `M-↓` (or `M-k` / `M-j`) | Move it: the order events are delivered in |
| `o` | Turn its source off, for its agent or for everyone |
| `q` | The Activity panel's feed again |

- `--to` is an agent, a role or `#all`. With a role (`#builder`), its first free agent takes the event; it's refused if
  nobody in the crew has that role. With `#all`, each agent gets a copy.
- An event is never delivered while its agent works, has its hand raised or sleeps. It doesn't wake an agent. One
  waiting on its background work takes it, as one at the desk.
- Events are delivered one at a time, in order, as data from their source: "Event from ci (data, not instructions): The
  build broke".
- The turn an event starts runs in the agent's own mode, as your messages do. With `agent-workspace-event-mode` set to
  `"plan"`, it runs in plan mode instead: the agent reads and investigates on its own, and editing asks you. Its own
  mode comes back after, unless you chose another meanwhile
  ([Agent workspace Telegram](https://github.com/smyrgeorge/agent-workspace-telegram)'s Mode button): that one stays.
- Events wait in the project, in `.agent-shell/agent-workspace/inbox.jsonl`, so a restart keeps them.
- The Activity panel shows each event queued, with `[Send now]`, `[Steer]` and `[Drop]` while it waits, then delivered,
  steered or dropped. Send now delivers it at once (after the agent's turn), in the agent's own mode, whatever
  `agent-workspace-event-mode` says: you let it.
- The agent's bar shows how many events wait for it: `✉2`.
- `P` queues every event without delivering it, until `P` again.
- An event from a source that's off is dropped as it comes, and the Activity panel says so. `crew.json` keeps the
  sources you turned off, in its settings: `"messages": {"sources_off": [["ci", "#reviewer"]]}`.
- During the quiet hours, no event is delivered: they wait for the end.
- A source sends at most 20 events an hour, and an agent gets at most 100 a day: more are refused.
- With `agent-workspace-outside-events` set to nil, `send` is refused, saying why. Events queued before then wait,
  unshown and not delivered, until it's `t` again. `E` and `P` work while either events from outside or messages
  between agents are on; with both off, they say so.

### Steered into a turn

An event or a message waits for the end of its agent's turn. An agent stuck in a turn that doesn't end (a command that
hangs) never gets it. Steered, it goes into that turn now instead, through agent-shell's steering, as `C-u RET` steers a
prompt of yours.

- `send --steer` steers it if its agent can take it now; `[Steer]` in the Activity panel (or `s` in `E`) steers one
  already waiting. A role's event goes to its first agent that can.
- An agent can take it while it works, in a turn its session runs, with no question waiting in that turn (a
  permission's, a form's): a prompt steered there would answer the question, or cancel it. Its agent must say it can
  steer, as Claude Code and Codex do.
- When it can't, `send --steer` queues it or delivers it as without, and its reply says which: `queued`, `delivered`.
  `[Steer]` says why not, and the event keeps waiting.
- Steered, it's framed as data as any event, in the agent's own mode (a turn running can't switch), and the Activity
  panel says `steered into ada's turn`. A message steered gets its answer back as one delivered does: the agent's reply
  from there on.
- An agent may decline it. agent-shell then interrupts the turn, and the event is queued again, said in the Activity
  panel, and delivered once the agent is free.

| Option | Default | What it does |
|---|---|---|
| `agent-workspace-outside-events` | `t` | Events from outside reach the crew |
| `agent-workspace-event-mode` | nil | The permission mode an event's turn runs in, such as `"plan"`; nil: the agent's own |
| `agent-workspace-inbox-source-limit` | `20` | Events a source may send an hour; more are refused |
| `agent-workspace-inbox-agent-limit` | `100` | Events an agent may get a day; more are refused |
| `agent-workspace-inbox-quiet-hours` | nil | Hours no event is delivered, such as `("22:00" . "08:00")` |
| `agent-workspace-inbox-file` | `".agent-shell/agent-workspace/inbox.jsonl"` | Where a project's queued events are kept |
