# AGENTS.md

This file provides guidance to project-level coding agents (Claude Code, OpenAI Codex, OpenCode, and similar) when working with code in this repository.

`CLAUDE.md` is a symlink to this file: edit `AGENTS.md` and both agents see the change. Do not replace the symlink with a copy.

## Overview

This is a personal Emacs configuration based on [Purcell's emacs.d](https://github.com/purcell/emacs.d). The configuration is modular, with each feature separated into its own file in the `lisp/` directory.

## Development Principles

These rules are authoritative for all code changes in this repository:

1. 不保留向后兼容。过时的直接删，别加兼容层、别写 migration、别留 fallback。
2. 选能满足当前需求的最简单实现。不要预防性抽象，不要多此一举的配置层。
3. 系统分层长。先跑通一个最小的端到端版本，再往上加东西。绝不为了未完成的复杂度拆掉能跑的东西。
4. 组件保持模块化，关注点分离。
5. 优先用成熟的、有人维护的库。没有明确理由别自己重写。
6. 先翻项目里已有的依赖能做什么，再考虑加新包或自己写。别上来就假设库里没有。
7. 内置能做到就用内置：Emacs / Org 自带的命令、变量、钩子能直接用的就用（强调＝`org-emphasize`、列表项＝`C-c -`、标题＝`C-c *` 这类），最多补个绑定或一层薄封装，不要另写一套功能重实现；写完才发现内置有，把自己那套删掉。
8. 架构决策往长了做。不接受"先这样以后再换"的临时方案。
9. 先看成熟产品怎么解决同一个问题，用已验证的模式，别从零发明。

## Repository Structure

- `init.el` - Main entry point that loads all configuration modules
- `early-init.el` - Pre-initialization (Emacs 29.1+), handles GC, native compilation, and UI optimization
- `lisp/` - Contains 100+ configuration modules (e.g., `init-org.el`, `init-python.el`, `init-ai.el`)
- `site-lisp/` - Local packages not available in package archives
- `elpa-{VERSION}/` - Package installation directory (versioned per Emacs version)
- `snippets/` - YASnippet templates
- `custom.el` - Auto-generated customization settings
- `init-mini.el` - Minimal configuration for fast startup

## Testing Configuration

Test the full configuration startup:
```bash
./test-startup.sh
```

Test with minimal configuration:
```bash
emacs -Q -l ~/.emacs.d/init-mini.el
```

The CI workflow in `.github/workflows/test.yml` automatically tests startup on multiple Emacs versions (29.1-30.2).

## Reference Guides (Read on Demand)

- Architecture, package management, load order, `eglot`/`dape` language setup → [docs/agents/architecture.md](docs/agents/architecture.md)
- AI integrations (`pilish`/`aider`/`ellama`/`ai-code`) & Org-mode (`prose-mode`, `C-c o`, LaTeX/`ox-gfm` rules) → [docs/agents/org-and-ai.md](docs/agents/org-and-ai.md)
- `use-package` refactoring rules (`cdadar/` prefix, `:custom` vs `:config`, local `when`+`require`, batch & `./test-org-export.sh` commands) → [docs/agents/refactoring.md](docs/agents/refactoring.md)

## Important Notes

- Spell checking is disabled by default (`*spell-check-support-enabled*` is nil)
- Server mode starts automatically after initialization
- Custom file is separate (`custom.el`) to avoid polluting init files
- The config supports but doesn't require native compilation (configured in `early-init.el`)
- macOS appearance is read from the `AppleInterfaceStyle` default through `defaults` (`init-themes.el`). Do not reintroduce an AppleScript / `auto-dark` probe: `ns-do-applescript` fails with "AppleScript error 1" in a Finder/Dock-launched Emacs, and the error is raised from `auto-dark-mode` itself, so the mode never installs its timer and the appearance is not followed at all
- Frame tiling lives under `C-c v` (`init-gui-frames.el`); `C-M-<arrow>` deliberately stays with `backward-sexp` / `forward-sexp` / `backward-up-list` / `down-list`. On NS `set-frame-size` overshoots by the window decorations, so the tiling measures the outer rectangle and corrects itself — do not replace that with fixed offsets
