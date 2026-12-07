Before handing work to subagents, decide which tools they need and check that those tools are allowed. Every prompt a subagent raises lands on the person, and several agents at once multiply them.

Why: a fan-out of five agents raised about 50 approval prompts, and the person stopped reading them. A prompt nobody reads is no safeguard.

## Before you delegate

- **Pick the tools first.** Read-only work uses Read, Grep and Glob, and research uses WebSearch and WebFetch. None of these need approval. Don't give a reading task Bash.
- **Check the allowlist.** If a subagent needs a Bash command, make sure it matches an entry in `permissions.allow`. Brief the agent to run that command in the allowed form: one command per call, no chains, no options before the subcommand (see [simple-commands](simple-commands.md)).
- **Ask once when prompts can't be avoided.** Name the one allowlist change that would cover the work, and ask for it before the agents start, not one prompt at a time.
- **Prefer one well-briefed agent over several.** Fan out only when the parts are truly independent and each part is worth its own context.
