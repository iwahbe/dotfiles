---
name: shadow-pr
description: Open a shadow PR so that full CI runs for a pull request from a fork. Use when a community PR in pulumi/pulumi (or a similar repo) cannot run CI itself, for example when its "Pull Request" workflow stays at `action_required`, or when Ian asks for a "shadow PR" or a "CI PR".
---

# Shadow PR

A PR from a fork does not get repo secrets, so the full CI does not run on it.
A shadow PR is a draft PR in the upstream repo that contains the same commit as
the fork PR. CI runs on the shadow PR. The shadow PR is never merged.

## Steps

1. Get the data of the original PR:

   ```sh
   gh pr view <n> --repo <owner>/<repo> --json title,headRefName,headRefOid,headRepository
   ```

   The commit to test is `headRefOid`. If you pushed changes to the fork PR,
   make sure that `headRefOid` is your latest commit.

2. Make sure that the upstream repo does not have a branch with the same name:

   ```sh
   git ls-remote origin refs/heads/<headRefName>
   ```

   If the branch exists, stop and ask Ian. Do not overwrite it.

3. Fetch the commit and push it to the upstream repo. Use the same branch
   name as the original PR:

   ```sh
   git fetch origin pull/<n>/head
   git push origin <headRefOid>:refs/heads/<headRefName>
   ```

4. Open the shadow PR as a draft. Copy the title from the original PR, preficed with "CI: ".
   The body is one line that links to the original PR:

   ```sh
   gh pr create --repo <owner>/<repo> --draft --base master --head <headRefName> \
     --title "CI: <title of the original PR>" \
     --body "CI PR for https://github.com/<owner>/<repo>/pull/<n>."
   ```

   Do not use the `submit-pr` body format here. Do not add a changelog entry.

5. Watch CI with the `watch-pr` skill.

6. When CI finishes, report the result to Ian. For each failure, give the
   check name and the failing test. Then close the shadow PR:

   ```sh
   gh pr close <shadow-pr-number> --repo <owner>/<repo>
   ```

## Rules

- Never merge a shadow PR. It exists only to run CI.
- Never mark a shadow PR as ready for review.
- Never post on the original PR about the shadow PR without permission from Ian.
