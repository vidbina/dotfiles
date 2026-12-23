Every reference to a resource that lives in another tool must be a clickable link, not a bare identifier. This applies to all user-facing output: chat responses, summaries, commit bodies, PR descriptions, and comments posted to any surface.

A bare `#175`, `A1-287`, `build 477`, or `commit 15a81b0` forces the reader to retype it or hunt it down in another app. On a phone that is slow enough to stop the review happening at all. The identifier is not the reference — the link is.

## What needs a link

Anything addressable in another tool:

| Resource | Link form |
|---|---|
| GitHub PR / issue | `https://github.com/<org>/<repo>/pull/175` |
| A specific PR comment | the `#issuecomment-<id>` anchor, not just the PR |
| Linear issue | full `https://linear.app/<org>/issue/<ID>/<slug>` |
| CI / workflow run | the run URL, not the run number |
| Chromatic build | the build URL |
| Storybook story | the `preview-stories` URL |
| Figma node | the node URL, not the node ID |
| Published artifact | its URL |
| Commit | a repo URL when the reader is off-machine; a bare SHA is fine only in a local terminal context where they can `git show` it |

Local file paths are the exception: `path/to/file.ts:42` is already clickable in the terminal, so it needs no URL.

## How

- **Markdown link, labelled.** `[#175 — declare every endpoint](https://…)`, not a bare URL and not a bare number. The label survives when the link doesn't render; the URL survives when the label isn't enough.
- **Link on first mention in every message.** Do not rely on a link given in an earlier turn — the reader may be on a phone, scrolled past it, or reading only the latest message.
- **Link every item in a list.** If a summary names four tickets, all four are links. The one that isn't is the one they wanted.
- **Pair with the gloss.** Every ticket or PR mention also carries a short (≤5 word) description of what it is. Link and gloss solve different halves: the gloss says whether it's worth opening, the link makes opening it cheap.
- **When a tool returns a URL, keep it.** `gh pr create`, `CreateIssue`, `preview-stories`, and Chromatic all hand back a URL. Passing back only the number is discarding what was already in hand.

## Anti-patterns

- "See PR #175" — the reader cannot get there from here.
- "Filed A1-287" with the URL only in a tool result the user never sees.
- A URL given once at the top of a long message and referred to as "the PR" for the rest of it.
- Naming a Chromatic build or CI run by number when the whole point is for someone to go look at it.
