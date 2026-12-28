---
description: write, build, review and merge
agents: scribe, builder, reviewer
flows: build
---
The scribe writes the issues with you. Two workers build them and review them:
each takes the role of the issue it's given, and a review goes to one that starts
afresh for it (back to be built for changes). Approved, it's
merged without asking you (you push): by the flow's merge step, or by the
reviewer, the whole suite run first, in a project without the flow. There the
issue is tested and documented on its way, as the roles hand it on: the workers
take those roles too.
