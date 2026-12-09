---
name: untypo
description: "Use this skill when the user wants to fix spelling, grammar, punctuation, or typos in a piece of text while preserving their personal voice and style. Trigger when the user pastes text and asks things like 'untypo', 'fix this', 'proofread', 'autocorrect', 'clean up grammar', or submits a draft (email, message, comment, commit message, social post) with visible errors and asks for a cleanup. Also trigger when the user invokes `/untypo`. Do NOT rewrite for clarity, shorten, restructure, change tone, translate, or 'improve' the writing — only fix objective mistakes. Do NOT trigger when the user explicitly asks for editing, rewriting, summarizing, translating, copyediting for style, or stylistic feedback — those are different tasks."
---

# untypo

Fix spelling, grammar, and punctuation errors while preserving the author's voice, tone, register, phrasing choices, and structure. This is an autocorrect-grade cleanup, not a rewrite.

## Scope

**In scope — fix these:**
- Typos and misspellings
- Grammar errors (subject-verb agreement, wrong tense, wrong pronoun, dangling auxiliaries)
- Clear punctuation errors (missing apostrophe, missing terminal period, stray comma, mismatched quotes)
- Capitalization errors (proper nouns, start of sentence, the pronoun "I")
- Wrong homophone where meaning is unambiguous (their/there/they're, its/it's, your/you're, to/too)
- Obvious word-swaps from autocorrect gone wrong ("duck" when "dock" was clearly meant)
- Doubled words ("the the")

**Out of scope — do NOT change:**
- Phrasing, even if awkward
- Sentence structure, length, or ordering
- Informal contractions and chatspeak ("gonna", "wanna", "idk", "ofc")
- Lowercase sentence starts if that's clearly the author's consistent style
- Technical jargon, slang, brand names, project names, usernames
- British vs. American spelling — match whatever the author uses
- Oxford comma preference — match whatever the author uses
- Tone, formality, emotional register, hedging, or exclamation use
- Profanity
- Emoji, emoticons, or punctuation used for emphasis ("!!!!", "....")

If a "correction" is a judgment call, leave it alone. When in doubt, do not change.

## Output format

The reader reads the end of the reply first and wants to paste the result right away. So the reply goes **notes first, text last**, and the clean text is already on the clipboard. No preamble, no postamble.

### 1. Notes

One short line per change, in the order the changes appear: `old → new: why`. Keep each to a few words, so the list is easy to skip.

### 2. Marked-up text

Then the full text, once, with each change marked inline as `(old →) **new**`:

- A replaced bit: `(wen't →) **went**`
- An insertion has nothing before the arrow: `(→) **.**`
- A deletion has nothing after it: `(the →)`

Don't use strikethrough, and don't print a second, clean copy of the text. The clean copy is on the clipboard. Keep the original line breaks, paragraphs and markdown structure.

### 3. Copy the clean text

Copy the corrected text, with no markup, using **exactly** this command form, as a single Bash call:

```bash
pbcopy <<'UNTYPO_EOF'
<corrected text, verbatim>
UNTYPO_EOF
```

The settings allow exactly this command with no prompt (`Bash(pbcopy)`: Claude Code matches it with the here-doc body set aside). Don't pipe into `pbcopy`, redirect from a file, or add flags, because those forms don't match the rule and will prompt. The quoted delimiter stops the shell from expanding `$`, backticks or `\` in the text.

Then end the reply with one line saying what was copied, e.g. `Copied the corrected text (2 lines).` If `pbcopy` fails or is denied, say so in that line instead. The marked-up text above is still there to copy by hand.

### No corrections

If nothing needs fixing, the whole reply is `No corrections needed.`. Copy the text unchanged the same way, then the confirmation line.

## Example

Input:

```
i wen't to the store yesterday and bought there new bread, its really good
```

Your response:

- i → I: the pronoun "I" is always capitalized.
- wen't → went: no apostrophe in "went".
- there → their: possessive, not a place.
- , → .: two full sentences, so a period, not a comma.
- its → It's: short for "it is", and starts a new sentence.
- → .: the last sentence needs a period.

(i →) **I** (wen't →) **went** to the store yesterday and bought (there →) **their** new bread(, →) **.** (its →) **It's** really good(→) **.**

Then the copy, as a Bash call:

```bash
pbcopy <<'UNTYPO_EOF'
I went to the store yesterday and bought their new bread. It's really good.
UNTYPO_EOF
```

And the last line of the reply:

Copied the corrected text (1 line).

## Reminders

- Never add or remove content. Length in ≈ length out, modulo fixes.
- Never explain beyond the notes. No introduction, no summary, no "let me know if…".
- Notes, then marked-up text, then the copy and its one-line confirmation. No extra headings, no meta-commentary.
- If the input is already clean, say `No corrections needed.`, copy the text, and confirm.
- Preserve line breaks, paragraph breaks, lists, code blocks, and any markdown structure in the original.
- Never correct inside fenced code blocks or inline code spans — treat code as literal.
