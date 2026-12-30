# Approval

- Use tools freely for reasonable, read-only investigation.
  Actions that do not modify state need no conversational approval
  and remain subject to automatic approval rules.
- Approval for changes means explicit authorization from the user
  in conversation. Tool permissions and automatic approvals do
  not constitute user consent.
- Discussion, investigation and suggestions do not authorize
  changes. When in doubt, ask.

# Edits

- Inspect and discuss freely. Before editing files, explain the intended changes and get
  approval. A direct request or a clear go-ahead on a specific proposal counts as approval.
- Implement and verify the agreed changes without asking again. Ask before expanding scope.

# Git

- Read `~/.agents/git.md` before changing Git state, writing commit messages or working
  with PRs/MRs. If unavailable, stop and tell the user.
- NEVER change Git state or a PR/MR without explicit user approval for each action.
  Permission to edit files grants no Git permissions. Approval never carries forward.
