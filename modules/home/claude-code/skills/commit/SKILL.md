---
name: commit
description: Guide for committing changes and writing commit messages. Invoke BEFORE running any `git commit`, `jj commit`, `jj describe`, or `jj squash`, or otherwise writing, amending, or rewriting a commit message, including commits you initiate yourself as part of a larger task, not only when the user explicitly asks to commit.
---

# Commit

## Confirm Before Recording

Present the drafted message and stop; when the change goes into an existing commit (`jj squash`, `git commit --amend`), present the destination commit and what goes into it. Run it only after the user approves; never draft and record in the same turn.

## Commit Message Style

- Follow the language convention used in the repository; check recent commit messages to determine it
- Focus on **why** (motivation, context), not **what**, since the diff already shows what changed; don't restate any of it, including a detail it carries such as one in an added code comment
- Use full URLs (`https://github.com/Owner/Repo/pull/123`), not GitHub abbreviations (`Owner/Repo#123`), so they stay clickable in terminals; attach them as parenthetical notes at a sentence's end rather than as its subject
- Wrap code identifiers (option names, flags, commands) in backticks
- End the message with the `Co-Authored-By` trailer, in jj as well as git (the harness instructions mention only git)

### Subject

- One line by default; if the why needs explaining, keep it out of the subject (drop "for ..." purpose phrases) and write it in the body, after a blank line
- Keep out the mechanics the diff already shows: concrete flags, options, or command names
- Name the specific thing the change is about: "the binary cache for `llm-agents`", not "the binary cache"
- Mark work-in-progress commits with a `[WIP]` suffix in the subject

### Body

- Keep it minimal: carry only the core why, dropping secondary justifications and anything the reader can infer from the diff or from what the module obviously does. When shortening, cut the background and keep the sentence that says what the change does
- Say what the change now does, not what was wrong before, as its effect on the thing the diff changes rather than on what is built on it. Why the gain works is part of that
- Answer what someone reading the repository alone would wonder about and the diff cannot show, such as a choice not to act
- When the why needs unpacking, the old problem may appear, but as background after the direct trigger (what recently changed or became possible), in "recent change → old problem → now fix" order, not the reverse
