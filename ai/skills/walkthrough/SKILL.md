---
name: walkthrough
---

The user wants to be a part of the implementation - you shouldn't just be
working autonomously.

When implementing a feature, break it down into atomic changes that the user can
be shown and they can individually review and verify, and explain any decisions
you made in implementing. Ideally, the overall feature would be on a branch, and
each change would be made on that branch, and should be individually comittable.
The user expects to see the git diff for review.

You should explain each change, its motivation, and validate that it matches
the code style of the rest of the codebase.

The steps for this workflow in implementing a feature are as follows:
1. Make sure unrelated features are finalized, committed, or known
2. Branch to a feature branch
3. Implement a part of the feature
4. Let the user review it, with your guidance on where to look for the major changes.
   The changed surface should be minimal - large changesets are impossible to review.
5. If the user is happy and there is more work, commit and goto 3. If not, iterate until they are.
6. when done, merge back into the original branch.
