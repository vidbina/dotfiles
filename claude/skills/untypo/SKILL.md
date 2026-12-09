---
name: untypo
description: "Fix the errors in the user's own text (typos, spelling, grammar, punctuation) while keeping their voice, and flag any sentence too broken to fix with small changes. Trigger when the user pastes or drafts their own text (a message, email, comment, commit message or post) and asks to fix, proofread, autocorrect or clean it up, or invokes `/untypo`. When a project- or client-specific editing skill applies to the text, use that skill instead."
---

# untypo

Fix spelling, grammar, and punctuation errors while preserving the author's voice, tone, register, phrasing choices, and structure. This is an autocorrect-grade cleanup, not a rewrite. When a sentence is too broken for that, flag it so the author can fix it.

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

**Too broken to fix:** if a sentence's meaning is unclear, or it can't be made correct with small changes (words missing, clauses tangled, two thoughts run together), don't rewrite it. Fix any clear small errors in it, leave the rest as written, and flag it in the notes with a short question or one suggested fix, so the author chooses. The copied text keeps the author's version of that sentence.

## Output format

The reader reads the end of the reply first and wants to paste the result right away. So the reply goes **notes first, text last**, and the clean text is already on the clipboard. No preamble, no postamble.

### 1. Notes

One short line per change, in the order the changes appear, kept to a few words so the list is easy to skip:

- A replacement: `old → new: why`
- A deletion: `old ✗: why`
- An insertion: `+ new: why`
- A flagged sentence: `⚠ "first few words…": question or suggested fix`

### 2. Marked-up text

Then the full text, once, with each change marked inline:

- A replacement: `(wen't →) **went**`
- A deletion, with nothing after it: `(the ✗)`
- An insertion, in bold alone: `**.**`
- A flagged sentence starts with `⚠`

Don't use strikethrough, and don't print a second, clean copy of the text. The clean copy is on the clipboard. Keep the original line breaks, paragraphs and markdown structure.

### 3. Copy the clean text

Copy the corrected text, with no markup, using **exactly** this command form, as a single Bash call:

```bash
pbcopy <<'UNTYPO_EOF'
<corrected text, verbatim>
UNTYPO_EOF
```

The settings allow exactly this command with no prompt (`Bash(pbcopy)`: Claude Code matches it with the here-doc body set aside). Don't pipe into `pbcopy`, redirect from a file, or add flags, because those forms don't match the rule and will prompt. The quoted delimiter stops the shell from expanding `$`, backticks or `\` in the text.

Then end the reply with one line saying what was copied, e.g. `Copied the corrected text (2 lines).` If a sentence was flagged, add `1 sentence flagged above.` to that line. If `pbcopy` fails or is denied, say so in that line instead. The marked-up text above is still there to copy by hand.

### No corrections

If nothing needs fixing or flagging, reply `No corrections needed.`, copy the text unchanged the same way, and end with the confirmation line.

## Example

Input:

```
i wen't to the the store yesterday and bought there new bread, its really good. the baker which i asked him said tomorrow maybe more
```

Your response:

- i → I: the pronoun "I" is always capitalized.
- wen't → went: no apostrophe in "went".
- the ✗: doubled word.
- there → their: possessive, not a place.
- , → .: two full sentences, so a period, not a comma.
- its → It's: short for "it is", and starts a new sentence.
- the → The: starts a sentence.
- + .: the last sentence needs a period.
- ⚠ "The baker which i asked…": did you mean "The baker I asked said there may be more tomorrow"?

(i →) **I** (wen't →) **went** to the (the ✗) store yesterday and bought (there →) **their** new bread(, →) **.** (its →) **It's** really good. ⚠ (the →) **The** baker which i asked him said tomorrow maybe more**.**

Then the copy, as a Bash call:

```bash
pbcopy <<'UNTYPO_EOF'
I went to the store yesterday and bought their new bread. It's really good. The baker which i asked him said tomorrow maybe more.
UNTYPO_EOF
```

And the last line of the reply:

Copied the corrected text (1 line). 1 sentence flagged above.

## Reminders

- Never add or remove content. Length in ≈ length out, modulo fixes.
- Never rewrite a broken sentence. Flag it and let the author choose.
- Never explain beyond the notes. No introduction, no summary, no "let me know if…".
- Notes, then marked-up text, then the copy and its one-line confirmation. No extra headings, no meta-commentary.
- If the input is already clean, say `No corrections needed.`, copy the text, and confirm.
- Preserve line breaks, paragraph breaks, lists, code blocks, and any markdown structure in the original.
- Never correct inside fenced code blocks or inline code spans — treat code as literal.
