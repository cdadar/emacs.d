# Org-mode & AI Integration

## AI Integration (init-ai.el)

The configuration includes multiple AI coding assistants:

1. **ellama** - Local LLM integration via Ollama (if available)
2. **aider** - AI pair programming (bound to `C-c C-a`; model and flags come from `~/.aider.conf.yml`)
3. **pilish** - Pi's Emacs frontend (the renamed `pi-coding-agent`, 3.0), talking to the `pi` CLI over JSON-RPC; `C-c C-p` starts or focuses the project's session, `M-x pi` is an alias.
4. **ai-code** - Universal AI backend switcher for other CLIs; left at its own default backend, `C-c A` opens the menu (`init-ai.el`)

When modifying AI-related code:
- API keys are set via environment variables (e.g., `ANTHROPIC_API_KEY`)
- Auto-revert is enabled globally in `init-editing-utils.el`, not here, so AI changes appear without a manual revert


## Org-mode Configuration

The `init-org.el` contains extensive org-mode setup:
- GTD (Getting Things Done) workflow support
- Org capture bound to `C-c c`
- Org clock commands under `C-c o` prefix
- Org buffers soft-wrap long headings and body text with visual wrap markers, without auto-enabling `prose-mode`
- LaTeX export keeps five Org headline levels as real headings (`section` through `subparagraph`) instead of degrading deep headings into enumerate/list items
- LaTeX quote export rewrites `\\` + blank lines inside quote blocks to preserve left alignment in generated PDFs
- Diagram support configures existing PlantUML / ditaa tools from local jars or `PLANTUML_JAR` / `DITAA_JAR`; it does not auto-download them at startup
- `prose-mode` is bound to `C-c z` in Org buffers: it centers the text with `writeroom-mode`, switches on `mixed-pitch` and a bar cursor. `olivetti` is deliberately not used — it and `writeroom-mode` both control the margins. It is defined in `init-org.el` at top level, not inside the deferred `use-package org` body, because packages hook onto it
- `C-c o` is the manual-maintenance prefix: clocking under `j l i o r`, and the commands that have no other entry point under `m a t n k f F c h p P` (Markdown→Org, archive done, clock summary by tag, monthly nth weekday, kill link, refile anywhere, agenda refile anywhere, circled numbers, Hebrew/Greek wrapping, async PDF export, sync Beamer `*_ppt.org`). Add new one-off commands there rather than inventing a chord in `org-mode-map`
- `toc-org` keeps the table of contents under a `:TOC:`-tagged heading up to date on save
- `ox-gfm` provides `C-c C-e g g`. It is loaded instead of being listed in `org-export-backends`, because that variable's Customize `:set` drops every registered backend it does not name, which breaks `org-ref`'s backend
- Configured for various export formats

