# codepilot.el — context, profiles, transports, edits

Codepilot has one built-in workflow: next-edit. Generic profiles and Lisp
builders adapt other model formats to the same edit UI. Model-specific presets
and transport-specific producer callbacks are not part of the interface.

## Modules and dependency boundaries

| module | responsibility |
|---|---|
| `codepilot.el` | mode, context gathering, debounce, request ownership, commands and spinner |
| `codepilot-edit.el` | context/edit/suggestion types, backend generic, minimization, preview and acceptance |
| `codepilot-diff.el` | pure word alignment, source-prefix inference and character-refined diff spans |
| `codepilot-profile.el` | next-edit preset, literal templates, boundary maps, insertion/marked decoders, builder interface |
| `codepilot-edit-openai.el` | OpenAI-compatible requests, optional API key lookup, curl lifecycle, SSE framing and text extraction |
| `codepilot-chatgpt.el` | Responses serialization, helper lifecycle, JSON-lines framing, login/diagnostic UI |
| `scripts/codepilot_chatgpt.py` | protected credentials, OAuth, renewal, catalog cache, Responses SSE |
| `codepilot-history.el` | edit-history capture and text/diff rendering |
| `codepilot-logging.el` | log severity filtering and formatting |

The editor requires the edit, context/history and profile code. It loads a
built-in backend only when requesting completion; ChatGPT commands are
autoloaded. Neither the edit UI nor the profile module depends on a transport
or knows its wire event format. Backends depend on the shared profile builder.

## Shared types

- `codepilot-context`: source buffer, cursor, file, before/after text windows,
  editable-region bounds, recent edit history, and related-file excerpts.
- `codepilot-edit`: buffer, start/end markers, replacement text. Equal bounds
  mean insertion; an empty replacement means deletion.
- `codepilot-suggestion`: ordered edits, focus and streaming indicators. The
  first nonempty edit is active; consumed edits may remain as decoder anchors.
  An alternative suggestion is a different list of edits.

Current built-in decoders edit the origin buffer only. Related files supply
context. Markers preserve positions during Codepilot's intentional insertions;
ordinary edits and motion invalidate suggestions instead of rebasing them.

Related files and edit history share a local Emacs project root. Each history
entry records its scope when captured. Without a local project, that scope is
the originating buffer. Both renderers use only the history in the request
context, even when the filtered history is empty.

## One profile interface

`codepilot-profile` defaults to `next-edit` on both backends. It accepts a named
configuration, an inherited plist, or a function of one `codepilot-context`.
`codepilot-profiles` contains the single built-in preset and optional user
entries. A function can call `codepilot-profile-build` with a data profile and
wrap its result, or construct a descriptor directly.

Every path through `codepilot-profile-build` returns a validated descriptor:

```elisp
(:format       chat-or-prompt
 :instructions <optional-string>
 :prompt       <string>
 :parameters   <optional-local-body-defaults>
 :init         <fresh-suggestion>
 :on-text      (lambda (text suggestion) -> suggestion-or-nil)
 :finalize     (lambda (suggestion) -> suggestion-or-nil)) ; optional
```

Callbacks receive normalized answer text. Each invocation creates candidate-local
state; a decoder that needs accumulated text owns its buffer. Transports do not
keep another full answer for finalization. A nil callback return retains the
existing suggestion. Finalization must reject incomplete or malformed output.
Errors follow the transport's terminal failure path and discard unaccepted
previews. Custom builders never need HTTP objects, subprocesses or SSE callbacks.

Declarative profiles compose chat/raw input with insertion/marked-edit output.
Literal single-pass templates expose the same fields to every format, including
editable-window fields for custom raw prompts. Source text cannot evaluate Lisp
or expand nested placeholders. Raw prompts use the local `/v1/completions`
endpoint. Chat input uses local Chat Completions or subscription Responses;
ChatGPT requires nonempty instructions. Local request parameters are not copied
into subscription requests.

### Decoder and frontend interaction

Every edit is an exact, immediately applicable replacement. The frontend trims
shared character edges and may accept edits between updates. Decoders must
account for that mutation:

- Insertion creates one edit and appends deltas to its remaining text. Empty
  edits retain the decoder's insertion anchor; the UI skips them.
- Marked edits retain the original window, boundary offsets and raw response.
  They resolve a proposed window from that original source, then use
  `codepilot-edit-diff` against the current buffer between two window markers.
  This reconciles accepted text without duplication and restores source when
  a later boundary corrects a speculative replacement into an insertion.
- Custom decoders can follow either pattern, or buffer output and emit edits
  only after successful final validation.

The marked decoder validates known, ordered, non-overlapping boundary pairs.
Repeated IDs mean insertion; an empty closed body means deletion; empty output
means no suggestion. Incomplete control tokens are withheld during streaming.
An open block aligns to a prefix of its remaining source, retaining the
unconsumed suffix. A closing marker fixes the end and permits trailing deletion.
Finalization validates completeness; it does not change a closed block's diff.

### Word alignment

`codepilot-diff` is a pure text function returning `(beg end text)` spans.
Words, horizontal whitespace, newlines and punctuation are lossless tokens.
Dynamic programming prefers same-kind substitutions (cost 1) over insertions
or deletions (cost 2); cross-kind substitution costs 4. Exact matches split
hunks, whose common character edges are trimmed. Equal-cost prefix endpoints
retain the longest source suffix. A final partial token can match the beginning
of an old token without proposing deletion of its ungenerated remainder.

Only boundary information changes the alignment endpoint: an open prefix may
end anywhere in the source, while a known boundary anchors the end. Shared
character edges are removed before alignment. Prefix search examines at most
twice as many old tokens as generated tokens: farther deletion cannot beat
inserting the whole prefix. No model, transport or request-lifecycle state
enters this module.

## Backend and request lifecycle

```elisp
(cl-defgeneric codepilot--request-edits (backend context callback))
;; Return an idempotent zero-argument cancellation function.
;; CALLBACK receives (suggestion &key candidate done error).
```

Candidate IDs are stable within one request and default to 0. Updates replace
that candidate's suggestion; a decoder may mutate it or return a fresh object.
Finalize all candidates before delivering final suggestions. Only the last
callback carries `:done t`; it can pass nil when there is no additional update.
Failure passes nil, `:done t`, and `:error`, discarding that request's candidates
while preserving earlier saved alternatives. The finish hook runs once per
successful request, with the final callback's suggestion.

The local adapter builds one decoder per requested `n` against the original
source, then routes indexed choices independently. ChatGPT delivers candidate 0.
This keeps model-specific prompts and decoders independent of candidate count.

A buffer owns at most one request. Replacement, dismissal, external writes,
mode changes, buffer kill and mode disable retire it. Callback identity guards
prevent stale deliveries from affecting a replacement request, including across
user hooks and display predicates. Cancellation is silent and releases spinner
accounting once. Manual completion outside the minor mode has the same lifecycle
protection. Automatic requests compare point and the text modification tick
after each command. Unchanged commands preserve the preview and pending timer.
Debounce timers carry both their origin buffer and an identity.

Retirement stops the transport without clearing installed edits. Invalidation
also cancels debounce and clears rendering. Public dismissal invokes retirement;
internal rendering cleanup lets granular acceptance exhaust a preview while
retaining the stream. Accepting an edit does not start another request.

The buffer retains a source context for generating more alternatives. Next
selects a saved candidate or starts another request at the end; previous only
browses saved candidates. There is no background prefetch or request queue.
A pending selection sits just beyond the saved list, so previous immediately
returns to the last saved candidate. Updates to another candidate never take
selection away from the user. Ordinary edits/motion and dismissal invalidate
the context. Acceptance discards competing candidates and the saved context;
granular acceptance keeps only the selected candidate's updates. Accepting an
older candidate retires the new request. This avoids rebasing unchosen edits
against modified source, while preserving the chosen stream's existing partial
acceptance behavior. Spinner and fresh-text highlighting remain unchanged.

Both transports roll back failed startup and finalize before reporting success.
The curl transport applies `codepilot-edit-timeout` to the entire transfer.
It buffers LF/CRLF lines, joins SSE data fields and dispatches
only complete frames. Malformed JSON and EOF without `[DONE]` fail. The ChatGPT
adapter consumes bounded JSON lines from its helper; success requires the
helper's verified `response.completed`. Both queue nested output in order and
defer exit handling until queued terminal events have drained.

The curl transport looks up API keys only for the exact OpenAI HTTPS origin.
Keyed requests read the authorization header from a pipe, skip curl's startup
config and suppress raw server messages in logs. The subscription backend
never falls back to an API key.

The Python helper owns tokens and HTTP. Prompts travel on stdin, credentials
stay out of argv and Emacs output, login/renewal use an interprocess lock, and
session writes are private and atomic. Completion checks a catalog cached for
five minutes, bound to the verified account, registration and grant. Catalog
network requests run outside locks. Authentication/model failures invalidate
matching cache entries without retrying inference. Limits, incomplete streams
and usage errors fail the request; explicitly accepted text remains.

## Preview and acceptance

Rendering depends on edit shape, never on the model, backend or request state.
Insertions show ghost text; replacements/deletions strike the removed span.
The spinner and fresh-text face indicate generation without affecting edits.

- Jump/accept first focuses an edit away from point, then applies it and arms
  the next edit.
- Whole acceptance applies the displayed edit and stops generation. Remaining
  displayed edits stay applicable with their inferred unchanged suffixes.
- Character/word/line acceptance deletes the active hunk's old span immediately
  and inserts the requested amount of new text. Remaining new text becomes an
  insertion. Pure deletions are accepted atomically. Granular acceptance keeps
  the selected candidate's stream running; future diffs use the current buffer.
- Alternative navigation covers candidates from repeated requests and multiple
  choices within one request; jump/accept steps through edits within a candidate.

These rules are shared by the default next-edit preset, declarative custom
profiles, and function-built decoders. Offline tests exercise request reentrancy,
fragmented streams, partial acceptance, adjacent edits, transport equivalence,
and custom decoder state isolation.
