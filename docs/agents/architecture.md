# Emacs Configuration Architecture & Language Support

## Key Architecture Patterns

### Package Management
- Uses `use-package` for declarative package configuration
- Package directory is version-specific: `elpa-{major}.{minor}/` to prevent bytecode incompatibility
- Packages are installed from MELPA repository
- Helper function `require-package` in `init-elpa.el` for on-demand package installation

### Module Loading
The `init.el` loads configuration modules in a specific order:
1. Core utilities (`init-utils.el`, `init-site-lisp.el`, `init-elpa.el`)
2. Performance tuning (gcmh for garbage collection)
3. Optional local customizations (`init-preload-local.el`)
4. UI and editing (`init-themes.el`, `init-editing-utils.el`, etc.)
5. Version control (`init-git.el`, `init-github.el`)
6. Language-specific modes (Python, JavaScript, Haskell, Go, etc.)
7. User customizations at the end (`init-ai.el`, `init-personal.el`, `init-fonts.el`)

### Customization Strategy
To add personal customizations without modifying core files:
- Create `lisp/init-local.el` for custom configuration
- Create `lisp/init-preload-local.el` for early initialization code
- Both files are loaded conditionally and won't break if missing

### Version-Specific Code
The configuration uses constants to enable/disable features based on Emacs version:
- `emacs/>=29p`, `emacs/>=30p`
- Platform-specific: `*is-a-mac*`, `*linux*`, `*win64*`


## Language Support

LSP integration via `eglot` (configured in `init-lsp.el`):
- Auto-enabled for most programming modes except emacs-lisp, lisp, makefile
- Configured with optimized settings: 4MB `read-process-output-max` (set in `init.el`), autoshutdown enabled
- Debugging is `dape` (`init-dap.el`, bound to `<f9>`); `init-gud` stays commented out in `init.el`

Major language configurations available:
- Go: `init-go.el`
- Python: `init-python.el`
- JavaScript/TypeScript: `init-javascript.el`
- Ruby: `init-ruby.el`
- Rust: `init-rust.el`
- Haskell: `init-haskell.el`
- And many others (see full list in `init.el`)

