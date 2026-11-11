---
name: jujutsu
description: Conventions for a Jujutsu (jj) repository, recognized by a `.jj` directory; check for it before the first version control command in any repository, and invoke this skill before any git or jj command there.
---

# Jujutsu

## Colocated with Git

- A `.git` directory alongside `.jj` means the repository is colocated: use git read-only, for what jj lacks (`git grep`); never `git status` or `git rev-parse`, which misread a jj working copy

## Committing

- To commit only specific files, use `jj commit <paths> --message "..."` (similar to `git commit <files>`)
- `--message` takes a single value; unlike git, repeated `--message` don't form paragraphs (the last one wins). For a subject plus a `Co-Authored-By` trailer, pass one `--message` with an embedded blank line

## Pull Request

- Open a pull request for a change with `jj pr-create <rev> --body '...'`. It pushes the change, takes the title from the first line of its description, and passes the remaining flags to `gh pr create --draft`; giving `--body` or `--body-file` is what keeps it from prompting

## Megamerge

- A merge commit among `@`'s ancestors is a megamerge: the user's branches merged so that they are worked on together. Work on top of it, and don't start a change from `trunk()`, even when the change is headed for a pull request against trunk
- Once the user judges a change ready to share, move it into the megamerge rather than leaving it on top:
  - Make it a new branch with `jj megamerge <rev>`
  - If it serves an existing branch's purpose (a fix or addition that branch's pull request should include), `jj squash --into <rev>` that branch instead
  - Ask the user only when the choice is open, such as when several branches could take the change

## Amending a Commit

- Don't `jj edit` a finished commit to amend it: work in a fresh `jj new` working copy and `jj squash` it in. `jj describe <rev>` for a message-only change is fine

## Conflicts

- A rewrite succeeds even when it leaves conflicts in descendants; that is the design, not a reason for `jj undo`
