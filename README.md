# eglot-python-preset

[![MELPA](https://melpa.org/packages/eglot-python-preset-badge.svg)](https://melpa.org/#/eglot-python-preset)
![Made for GNU Emacs](assets/badges/made-for-gnu-emacs.svg)

Configures Python LSP support for Emacs using
[Eglot](https://github.com/joaotavora/eglot), including support for
[PEP-723](https://peps.python.org/pep-0723/) script metadata and automatic
project detection.

This package configures Eglot to work with Python files using
[ty](https://github.com/astral-sh/ty),
[basedpyright](https://github.com/DetachHead/basedpyright),
[pyrefly](https://pyrefly.org/), [Zuban](https://zubanls.com/), or
[rassumfrassum](https://github.com/joaotavora/rassumfrassum) as the language
server frontend. It automatically handles environment synchronization for
[uv](https://github.com/astral-sh/uv)-managed scripts with inline dependencies.

See also
[eglot-typescript-preset](https://github.com/mwolson/eglot-typescript-preset)
for TypeScript, JavaScript, CSS, Astro, Vue, and Svelte support.

## Why to use this library

- You want Python LSP support in Emacs that just works, without spending time
  configuring it yourself.
- You maintain an [Emacs starter kit](https://github.com/mwolson/emacs-shared)
  and want reliable LSP defaults for your users.
- You use [PEP-723](https://peps.python.org/pep-0723/) inline script metadata
  and want automatic `uv` environment synchronization, with each script getting
  its own isolated Eglot server instance.
- You work in polyglot projects and want Python LSP setup scoped correctly to
  Python buffers, without interfering with other languages.
- You want project-local `.venv/bin` executables to be preferred automatically,
  with a fallback to globally installed tools.
- You want to combine tools like ty, basedpyright, pyrefly, or zuban with ruff
  through a single Eglot connection via `rass`, without writing presets by hand
  or using the existing rass presets.
- You work in (or browse) quite a few different projects, each needing a
  slightly different tool setup, and you want easy per-project configuration via
  `.dir-locals.el` or `dir-locals-set-directory-class`.
- You'd rather have someone else find all the edge cases and fix them in
  advance, with tests to prevent them from recurring.

## Why not to use it

- You already have a Python LSP setup in Eglot that works for you.
- The existing `rass python` preset works fine and you haven't noticed any
  problems.
- You prefer [lsp-mode](https://emacs-lsp.github.io/lsp-mode/) over Eglot.

## Prerequisites

- Emacs 30.2 or later
- [uv](https://docs.astral.sh/uv/) - fast Python package installer and resolver
- One of the following language servers:
  - [ty](https://github.com/astral-sh/ty) (>= v0.0.8) - Astral's new Python type
    checker. It can be installed globally or in a project-root `.venv`.
  - [basedpyright](https://github.com/DetachHead/basedpyright) - fork of pyright
    with additional features. It can be installed globally or in a project-root
    `.venv`.
  - [pyrefly](https://pyrefly.org/) - Meta's Python type checker and language
    server, with Django and Pydantic support. It can be installed globally or in
    a project-root `.venv`.
  - [Zuban](https://zubanls.com/) - Python language server and type checker with
    Mypy-compatible configuration and Django support. It can be installed
    globally or in a project-root `.venv`.
  - [rassumfrassum](https://github.com/joaotavora/rassumfrassum) (>= v0.3.5) -
    optional stdio multiplexer for combining multiple Python tools.

## Installation

Choose one of the following ways to install. After that, opening Python files
will automatically start the LSP server using Eglot.

### Using package-vc (recommended)

For Emacs 30.2+, use the built-in `package-vc` via `use-package`:

```elisp
(use-package eglot-python-preset
  :vc (:url "https://github.com/mwolson/eglot-python-preset"
       :main-file "eglot-python-preset.el"))
```

This will download and install the package automatically if it is not already
installed. By default, `:vc` installs the latest release rather than the latest
commit. `ty` is used as the default language server.

To track the development version instead, use `:rev :newest`:

```elisp
(use-package eglot-python-preset
  :vc (:url "https://github.com/mwolson/eglot-python-preset"
       :main-file "eglot-python-preset.el"
       :rev :newest))
```

The package sets up Eglot integration automatically when Eglot loads, so no
explicit setup call is needed.

If you're interested in trying out some beta software to improve `package-vc`
further, take a look at [vcupp](https://github.com/mwolson/vcupp).

### Manual installation

Clone this repository:

```bash
mkdir -p ~/devel
git clone https://github.com/mwolson/eglot-python-preset ~/devel/eglot-python-preset
```

Then add it to your Emacs configuration:

```elisp
(add-to-list 'load-path (expand-file-name "~/devel/eglot-python-preset"))
(require 'eglot-python-preset)
(setopt eglot-python-preset-lsp-server 'ty) ; or 'basedpyright, 'pyrefly,
                                            ; 'zuban, or 'rass
```

or:

```elisp
(use-package eglot-python-preset
  :load-path "/path/to/eglot-python-preset")
```

### From MELPA

```elisp
(use-package eglot-python-preset
  :ensure t
  :custom
  (eglot-python-preset-lsp-server 'ty)) ; or 'basedpyright, 'pyrefly, 'zuban, or 'rass
```

## Usage

### Standard Python Projects

For standard Python projects (those with `pyproject.toml` or
`requirements.txt`), the package automatically detects the project root and
starts Eglot with appropriate configuration.

### PEP-723 Scripts

[PEP-723](https://peps.python.org/pep-0723/) allows embedding dependency
metadata directly in Python scripts using special comments:

```python
# /// script
# requires-python = ">=3.10"
# dependencies = [
#     "requests>=2.31.0",
# ]
# ///

import requests

response = requests.get("https://example.com")
print(response.status_code)
```

When you open a file containing PEP-723 metadata:

1. The package detects the script metadata automatically
2. It locates or allows you to manually create an isolated environment via `uv`
3. The LSP server is configured to use that environment for type checking

Scripts can also select a Python interpreter via a `mise` or `uv` shebang on the
first line:

```python
#!/usr/bin/env -S mise x python@3.12 -- uv run --python python
# /// script
# dependencies = ["requests"]
# ///
```

By default, `eglot-python-preset-pep-723-command-functions` enables both `mise`
shebang resolution (`eglot-python-preset-pep-723-mise-shebang`) and `uv`
resolution (`eglot-python-preset-pep-723-uv-command`). Supported `mise` shebangs
accept `mise x` or `mise exec` with numeric `python@VERSION` (and optional
`uv@VERSION`) specs and safe `uv run` flags such as `--python`, `-p`,
`--no-managed-python`, `--script`, and `-q`/`--quiet`. Passive interpreter and
cache lookups set `MISE_AUTO_INSTALL=0` and `MISE_EXEC_AUTO_INSTALL=0` and warn
with `M-x eglot-python-preset-mise-install` if a requested tool is not installed
yet, so opening a file never downloads missing tool versions automatically.
Other shebangs are never shell-evaluated and fall through to direct `uv`.

### Commands

- **`M-x eglot-python-preset-sync-environment`** - Sync dependencies for the
  current PEP-723 script using `uv sync --script`, then restart Eglot. Use this
  after adding or modifying dependencies in your script's metadata block.

- **`M-x eglot-python-preset-remove-environment`** - Remove the cached uv
  environment for the current PEP-723 script. Useful when you want to force a
  clean reinstall of dependencies or troubleshoot environment issues. After
  removal, run `eglot-python-preset-sync-environment` to recreate it.

- **`M-x eglot-python-preset-run-script`** - Run the current PEP-723 script
  using `uv run`. Opens a compilation buffer with the output.

- **`M-x eglot-python-preset-mise-install`** - Install the `mise` tool versions
  declared in the current script's `mise` shebang in a compilation buffer. Use
  this before `eglot-python-preset-sync-environment` when a required Python
  version is not installed in `mise` yet.

## Configuration

### `eglot-python-preset-auto-setup`

Controls whether Eglot integration is set up automatically when Eglot loads
(default: `t`). Set to `nil` before the package loads to suppress automatic
setup and call `eglot-python-preset-setup` manually instead:

```elisp
(use-package eglot-python-preset
  :vc (:url "https://github.com/mwolson/eglot-python-preset"
       :main-file "eglot-python-preset.el")
  :custom
  (eglot-python-preset-auto-setup nil)
  :config
  (eglot-python-preset-setup))
```

### `eglot-python-preset-lsp-server`

Choose which language server to use:

```elisp
(setopt eglot-python-preset-lsp-server 'ty)         ; default
;; or
(setopt eglot-python-preset-lsp-server 'basedpyright)
;; or
(setopt eglot-python-preset-lsp-server 'pyrefly)
;; or
(setopt eglot-python-preset-lsp-server 'zuban)
;; or
(setopt eglot-python-preset-lsp-server 'rass)
```

### `eglot-python-preset-rass-tools`

When using the `rass` backend, this list controls the generated preset.
Supported symbolic tools get local `.venv` executable resolution and special
handling for PEP-723 where available.

Literal commands in a vector are passed through to `rass`:

```elisp
(setopt eglot-python-preset-rass-tools
        '(ty
          ruff
          ["custom-lsp" "--stdio"]))
```

If you want to pass arguments to a built-in tool, spell that entry out as a
literal vector. For example, Ruff supports top-level `--isolated` before the
`server` subcommand, which can be useful when you want to ignore ambient Ruff
configuration files:

```elisp
(setopt eglot-python-preset-rass-tools
        '(ty
          ["ruff" "--isolated" "server"]))
```

For Pyrefly projects, the most useful `rass` combination is usually Pyrefly plus
Ruff. Pyrefly provides Python language services and type diagnostics, while Ruff
provides lint diagnostics, fixes, formatting, and import organization:

```elisp
(setopt eglot-python-preset-lsp-server 'rass)
(setopt eglot-python-preset-rass-tools '(pyrefly ruff))
```

Zuban can also be combined with Ruff when you want Zuban for Python language
services and type diagnostics, while keeping Ruff diagnostics, fixes,
formatting, and import organization:

```elisp
(setopt eglot-python-preset-lsp-server 'rass)
(setopt eglot-python-preset-rass-tools '(zuban ruff))
```

Combining Pyrefly or Zuban with ty or basedpyright is not recommended as a
default, because those tools all act as primary Python type or language servers.

### `eglot-python-preset-rass-command`

If you want to bypass the generated preset entirely, set an exact `rass` command
vector. When this is non-nil, it is used verbatim and
`eglot-python-preset-rass-tools` is ignored:

```elisp
(setopt eglot-python-preset-rass-command ["rass" "python"])
```

Or with a custom preset path:

```elisp
(setopt eglot-python-preset-rass-command
        ["rass" "/path/to/custom-preset.py"])
```

Note that this will remove support for PEP-723 scripts unless the preset is
updated to handle it.

### `eglot-python-preset-rass-generated-directory`

Directory where generated `rass` presets are written:

```elisp
(setopt eglot-python-preset-rass-generated-directory
        (expand-file-name "eglot-python-preset/" user-emacs-directory)) ; default
```

### `eglot-python-preset-python-modes`

Major modes for Python files:

```elisp
(setopt eglot-python-preset-python-modes
        '(python-mode python-ts-mode))  ; default
```

### `eglot-python-preset-python-project-markers`

Files that indicate a Python project root:

```elisp
(setopt eglot-python-preset-python-project-markers
        '("pyproject.toml" "requirements.txt"))  ; default
```

### `eglot-python-preset-pep-723-command-functions`

Functions that resolve the command used for PEP-723 script operations
(`cache-dir`, `python-find`, `sync`, and `run`). Functions are tried in order
until one returns a non-nil command:

```elisp
(setopt eglot-python-preset-pep-723-command-functions
        '(eglot-python-preset-pep-723-mise-shebang
          eglot-python-preset-pep-723-uv-command))  ; default
```

To use only direct `uv` (disabling `mise` shebang parsing), or only `mise`:

```elisp
(setopt eglot-python-preset-pep-723-command-functions
        '(eglot-python-preset-pep-723-uv-command))
```

To integrate another wrapper or custom `uv` flags, add a function accepting
`(action script-path default-command)` and returning either an argv list of
strings, a plist `(:command ARGV :env ENV-LIST)`, a plist `(:warning MESSAGE)`
when a prerequisite is missing, or `nil` to fall through:

```elisp
(add-hook 'eglot-python-preset-pep-723-command-functions
          (lambda (action _script-path command)
            (when (memq action '(sync run))
              (append '("my-wrapper" "--") command))))
```

### `eglot-python-preset-rass-max-contextual-presets`

Contextual `rass` presets are the ones that embed per-script or project-local
state, such as PEP-723 Ty configuration or a project-local `.venv` executable
path. Older contextual presets are pruned automatically to keep the generated
directory from growing without bound:

```elisp
(setopt eglot-python-preset-rass-max-contextual-presets 50) ; default
```

### `eglot-python-preset-pyrefly-display-type-errors`

Controls Pyrefly's `pyrefly.displayTypeErrors` initialization option:

```elisp
(setopt eglot-python-preset-pyrefly-display-type-errors 'default) ; default
```

Valid values are `default`, `force-on`, `force-off`, and
`error-missing-imports`. With Pyrefly's default behavior, type-check diagnostics
are shown when a Pyrefly configuration covers the file, such as `pyrefly.toml`
or a `[tool.pyrefly]` section in `pyproject.toml`.

### Workspace Configuration (basedpyright)

To customize basedpyright settings, set `eglot-workspace-configuration`. Your
settings will be merged with PEP-723 script configurations (which add the Python
interpreter path).

Example to disable auto-import completions and set type checking mode:

```elisp
;; With use-package
(use-package eglot-python-preset
  :vc (:url "https://github.com/mwolson/eglot-python-preset"
       :main-file "eglot-python-preset.el")
  :custom
  (eglot-python-preset-lsp-server 'basedpyright)
  (eglot-workspace-configuration
   '(:basedpyright.analysis
     (:autoImportCompletions :json-false
      :typeCheckingMode "basic"))))

;; Or manually (can be spread across multiple init.el sections)
(setopt eglot-python-preset-lsp-server 'basedpyright)
(setopt eglot-workspace-configuration
        (plist-put eglot-workspace-configuration
                   :basedpyright.analysis
                   '(:autoImportCompletions :json-false
                     :typeCheckingMode "basic")))
```

### Per-project Configuration

Some projects may need different settings than your global defaults. There are
two approaches, depending on whether you want the settings stored in the project
itself.

#### Using `.dir-locals.el` (project-local file)

Create a `.dir-locals.el` file in the project root. The following variables are
recognized as safe with appropriate values, so Emacs will apply them without
prompting:

```elisp
;;; .dir-locals.el
((python-ts-mode
  . ((eglot-python-preset-lsp-server . basedpyright)
     (eglot-python-preset-rass-tools . (ty ruff)))))
```

- `eglot-python-preset-lsp-server` accepts `ty`, `basedpyright`, `pyrefly`,
  `zuban`, or `rass`.
- `eglot-python-preset-rass-tools` accepts lists of known tool symbols (`ty`,
  `ruff`, `basedpyright`, `pyrefly`, `zuban`).
- `eglot-python-preset-pyrefly-display-type-errors` accepts `default`,
  `force-on`, `force-off`, or `error-missing-imports`.
- `eglot-python-preset-python-modes` accepts lists of symbols.
- `eglot-python-preset-python-project-markers` accepts lists of filename
  strings.
- `eglot-python-preset-pep-723-command-functions` accepts lists containing the
  built-in resolver symbols (`eglot-python-preset-pep-723-mise-shebang` and
  `eglot-python-preset-pep-723-uv-command`). Custom functions are not treated as
  safe in `.dir-locals.el`.

#### Using `dir-locals-set-directory-class` (init file, no project changes)

If you prefer not to add Emacs-specific files to the project, configure
per-directory settings from your init file instead:

```elisp
(dir-locals-set-class-variables
 'my-project-x
 '((python-ts-mode
    . ((eglot-python-preset-lsp-server . basedpyright)))))

(dir-locals-set-directory-class
 (expand-file-name "~/devel/project-x") 'my-project-x)
```

This uses the built-in Emacs directory-class mechanism. The settings take effect
whenever you visit files under that directory, without any files added to the
project.

## Troubleshooting

- Eglot publishes diagnostics through Flymake. If you are using Flycheck, you
  will need separate bridge or integration configuration in your Emacs setup.
- If `ty`, `basedpyright-langserver`, `pyrefly`, or `zuban` is installed only in
  a project-local `.venv`, make sure you are using v0.3.0 or later so this
  package can prefer that executable automatically.
- If you use the `rass` backend, the package generates a preset under
  `eglot-python-preset-rass-generated-directory` and updates it as needed.
  Context-free presets are reused across buffers, while PEP-723 and
  project-local `.venv` cases keep separate generated files when the preset
  content depends on that local context.

## Notes

- The package uses `uv` for all Python environment management. Ensure `uv` is
  installed and in your PATH.
- For standard Python projects, the package prefers `ty`,
  `basedpyright-langserver`, `pyrefly`, or `zuban` from a project-root `.venv`
  and otherwise falls back to PATH. The same resolution is used for supported
  tools in generated `rass` presets.
- For PEP-723 scripts, environments are cached by `uv` and shared across
  sessions.
- If you see a warning about the environment not being synced, run
  `M-x eglot-python-preset-sync-environment`.
- When using the `rass` backend, the package enables streaming diagnostics so
  that LSP servers using pull diagnostics (like some linters) work correctly
  with Eglot's push-based diagnostics model.
