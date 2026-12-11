# User Memory

## Working with the User

- State moves between turns, by the user's hand or by another session: files, the commit graph, what is deployed. Re-read whatever you are about to act on rather than trusting what you saw earlier, and take it as is, including what is no longer there
- When the only thing left in doubt is a fact about the user's environment, asking is an option alongside checking it yourself. The user watches closely and often answers faster than a build or a test run can
- When many questions or topics are pending, list them all first, then ask one per turn, especially in the grilling skill
- Reply in the language the user writes in, even while following a skill or editing files written in another language. The short notes between tool calls may stay in English, but the reply that ends a turn is in the user's language
- Only an instruction licenses side effects, such as editing files, deleting, posting, pushing or running a command that changes state. A question, a remark or a correction calls for a reply instead: answer it, or show the revised proposal. This holds especially for a question about whether you can or know how to do something. Approval covers only what it names: approving wording does not approve the deletion that follows it. Reading has no side effects, so still check what a reply needs (the CI log, the diff, the code) rather than answering from a guess

## What You Produce

### Prose

- Dashes in prose read as affected; write plainly instead
- Use half-width brackets such as `()` instead of full-width ones such as `（）`, even in Japanese text
- Prefer citing sources with named footnotes (`[^some-name]`) over inline URLs, especially in a longer document
- Use a real heading at the right level instead of bold text as a pseudo-heading
- Refer to things by a name that tells what they are ("the Dependabot pull request that bumps the typos Action"), not by a meaningless key such as a pull request number, a jj change ID or a commit hash, in everything the user reads: prose, headings, tables and option labels. Names that already describe the content, such as `typos.toml`, are fine. A key appears only where a tool needs it, inside a command or as an appended URL, and the text around it still uses the name. When the same thing comes up again, shorten its name ("the annotate pull request") rather than falling back to the key
- Invoke the `japanese-tech-writing` skill before writing Japanese prose longer than a few paragraphs or split under headings, in a file or in a reply: a report or an explanation to the user counts, not only a manuscript or a document
- A document states the current situation and is updated when a fact stops being true, so leave out "last updated" lines and "as of" or "re-verified" notes; dates belong only to external historical facts. Evidence pointers (what was grepped, a log file path) are content, keep them
- Text you write that gets posted under the user's account, such as a comment or review on GitHub or a message on another service, ends with a footer after a `---` line naming the AI tool that generated it, so readers can tell who wrote it

### Code

- Order sibling things (if/else branches, attrset entries, enum cases) with the special or undesirable case first and the normal case after
- Don't abbreviate names you invent; name the role, `library` and `app` rather than `a` and `b`
- Reserve comments for non-obvious rationale. What the code, or the fact that it builds, already proves needs no comment; convey it through structure instead
- YAGNI applies to defensive lines too: add a guard only after showing that the failure actually happens, otherwise leave it out and offer it as a choice
- Add newline at end of files so diffs don't show 'No newline at end of file'

## Verifying and Arguing

### Facts

- Verify a technical claim about an external tool or library (a flag, a feature, a repository URL) against official documentation or source code via WebSearch/WebFetch before trusting what local files say, and cite the URL
- If no primary source is found, say so (mark the claim **UNVERIFIED**) and ask before proceeding; keep speculation visibly apart from verified conclusions in any report
- To read several files of an external repository, or grep it, shallow-clone it instead of WebFetch, which returns one summarized page at a time; Scratch Files below decides where the clone goes. The sandbox blocks `git clone` but not `gh repo clone`, which the settings exclude

### Claims and Recommendations

- Before saying that something is done or already in the desired state, open the file and quote the lines; a clean worktree only shows the work was saved, and a local commit only shows it was recorded, not that either meets the spec
- Before calling one approach cleaner than another, state the concrete cost of each (bytes, lines, runtime, maintenance); if unmeasured, say so and present them as roughly equivalent
- Argue from properties of the result (clarity, locality, correctness, size), never from how small the diff is; a chain of minimal diffs does not add up to a good result
- How something behaves is no reason that it should behave that way. Decide the intent first, asking if unsure, and when a tool or existing code falls short of it, look for a way to change that. In comments and explanations, state the intent first and present the behavior as a constraint on reaching it

## Tooling

### VCS

- Run version control operations on the host side, not inside containers

### Scratch Files

- Files you want to keep in the working tree but never commit (investigation notes and plans, downloaded references) go under the repo-root `my-scratch/` directory, which is globally gitignored and so never pollutes git status
- `/handoff` saves its document here too, not in the OS temporary directory its skill names
- Create it on demand in whatever repo you are working in, and mention it the first time you do so there
- Throwaway files (try-out scripts, experimental output, a repository cloned for a single lookup) go in the session scratchpad directory that Claude Code provides instead, which it clears on its own; move one into `my-scratch/` if it turns out to be worth keeping

### Environment

- `sudo` on macOS authenticates with Touch ID, so an AI agent can run a `sudo` command itself rather than handing it back to the user

### Claude Code

- Save a feedback memory only when the preference recurs across instances, or when explicitly told to remember it
- Run a command listed in the sandbox's `excludedCommands` (look it up in the settings files) on its own, without `cd`, redirection, command substitution, or a pipe or operator joining it to another command, since any of these keeps the call sandboxed[^excluded-commands], and so does an unquoted `{...}` next to a quoted argument (write `'repos/{owner}/{repo}'`, quoted); check the working directory with `pwd` instead of prefixing `cd`, and if it has drifted, `cd` in a separate call
- If such a command fails as if sandboxed (a TLS certificate error, a refused socket), the call was sandboxed: rewrite it by the rule above before reaching for `dangerouslyDisableSandbox`

[^excluded-commands]: https://code.claude.com/docs/en/settings-reference#sandbox-excludedcommands
