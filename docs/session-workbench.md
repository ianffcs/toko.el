# Toko conversation workbench

Load `toko-ade-session.el` and run `M-x toko-ade-session` with a thread card ID. The workbench opens the existing Toko conversation, estimates context size, flags likely private strings in a local preview, compares branch message lists, and offers reviewed compaction and handoff notes. It also offers reusable prompt starters and a rewind/fork entry point.

Context estimates use roughly four characters per token. Privacy matching is heuristic and only reports likely matches; it does not redact content. Compaction and handoff create linked Org cards after an explicit confirmation where a generated compaction draft is involved. These operations never send to an agent. Rewind uses Toko's existing fork command so prior messages remain available.

The composer helper can collect several questions into one editable follow-up, or prepare a reply with a quoted earlier message. Both leave the composer open and never send automatically. `@agent` completion uses configured Toko agents. `/skill` completion is available when a `toko-agent-skills` catalogue is configured. Toko's existing composer handles actual interactive agent questions, quoted replies, and sends; this module leaves sending as a deliberate user action.
