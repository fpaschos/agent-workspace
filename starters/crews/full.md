---
description: write, build, review and merge
agents: scribe, builder, reviewer
flows: build
---
The scribe writes the issues with you, the builder builds them, the reviewer
reviews the builder's branch (back to the builder for changes). Approved, it's
merged without asking you (you push): by the flow's merge step, or by the
reviewer, the whole suite run first, in a project without the flow.
