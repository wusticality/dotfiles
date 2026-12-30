# Git

Check repo, branch and changes. Do only the actions requested, once per approval.
Ask if scope, target or sync direction is unclear. Stop and report surprises or failures.
Never squash or publish from main, master, the default branch or detached HEAD.

## Terminology

In Git requests, combine actions as asked. Interpret natural language in context.

- **Commit** saves staged changes locally and NEVER implies a push.
- **Push** sends committed changes to the remote without creating or editing a PR/MR.
- **Publish** pushes if needed, then updates the matching open PR/MR or creates one.
- **Sync a PR/MR** updates its title and description from the branch. Honor narrower
  requests. Never commit, push or create a PR/MR for a sync.

## Local changes

- A bare commit or amend operates on staged changes only.
- When explicitly asked to make changes and commit or amend them, stage those changes
  as part of the request. Never stage unrelated changes.
- Review the staged diff first. If empty, stop for a new commit.
- Amend based on HEAD plus staged changes. If nothing is staged, amend only the message.
- Squash the requested commits (default: all branch commits since the merge base) into one.
  Require at least two commits and nothing staged. Save HEAD and preserve unstaged work.
  Write a fresh subject and body summarizing the combined diff and why it matters.
  Verify the resulting tree matches the original HEAD.
- Verify each commit and report its short hash and subject.

## Commit messages

- For a message alone, display it and copy it with `pbcopy`. Leave Git untouched.
- Say what changed and why. Omit mechanics, diff narration and file or test inventories.
- Prefer the subject alone. Use sentence case, ≤68 characters and no trailing punctuation.
  Preserve the casing of names and identifiers.
- If needed, add a blank line and a body starting with “This commit …”. Use complete sentences,
  hard-wrap at 100 characters and reserve bullets for distinct outcomes.
- Use backticks for identifiers and paths, ` - ` for dashes and ` / ` between alternatives.
- Avoid headings in commits. For PR/MR descriptions, use `###` or deeper only if necessary.

## Remote changes

- Skip up-to-date pushes. Set tracking if needed.
- Explain divergence and ALWAYS ask separately before each force-push. Pin `--force-with-lease`
  to the reviewed remote tip. Never use plain `--force`. Stop on rejection.
- Use `gh` for GitHub and `glab` for GitLab. Check auth and identify the source and target
  branches. Require commits beyond the base before publishing.
- For one commit or an explicit match, use its subject and body verbatim. Otherwise summarize
  the combined diff using the rules above, starting any body with “This PR …” or “This MR …”.
- Copy the resulting URL with `pbcopy` and print it last.
