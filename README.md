<p align="center"><img src="docs/assets/banner.png" alt="leaf.el: Flexible, declarative, and modern init.el package configuration" width="880"></p>

<p align="center"><strong>Flexible, declarative, and modern init.el package configuration</strong></p>

<p align="center"><a href="https://github.com/conao3/leaf.el/actions/workflows/test.yml"><img src="https://github.com/conao3/leaf.el/actions/workflows/test.yml/badge.svg?branch=master" alt="CI"></a> <a href="https://elispore.conao3.com/?q=repo:conao3/leaf.el"><img src="https://img.shields.io/static/v1?label=elispore&message=leaf.el&color=c96442" alt="Elispore"></a> <a href="https://github.com/conao3/leaf.el/releases"><img src="https://img.shields.io/github/v/tag/conao3/leaf.el" alt="Latest tag"></a> <a href="LICENSE"><img src="https://img.shields.io/github/license/conao3/leaf.el" alt="License: GPL-3.0"></a> <a href="leaf.el"><img src="https://img.shields.io/badge/Emacs-24.1%2B-7F5AB6" alt="Emacs 24.1+"></a> <a href="https://github.com/conao3/leaf.el/stargazers"><img src="https://img.shields.io/github/stars/conao3/leaf.el?style=flat" alt="GitHub stars"></a></p>

<p align="center"><a href="#quick-start">Quick Start</a> | <a href="#example">Example</a> | <a href="#keywords">Keywords</a> | <a href="#package-locks">Package Locks</a> | <a href="#customize">Customize</a> | <a href="#license">License</a></p>

<h1>leaf.el</h1>

Growing Emacs `init.el` files accumulate scattered `setq`, `add-hook`, `define-key`, and `with-eval-after-load` forms that are hard to read, byte-compile cleanly, or extend. `leaf.el` is a declarative, macro-based package configuration system for Emacs 24.1+ with zero external dependencies, predictable `macroexpand-1` output, nestable package blocks, and optional package lockfiles.

## Quick Start

Install `leaf` (and optionally [leaf-keywords.el](https://github.com/conao3/leaf-keywords.el) for external-package keywords) from MELPA at the top of your `init.el`:

```emacs-lisp
(eval-and-compile
  (customize-set-variable
   'package-archives '(("org" . "https://orgmode.org/elpa/")
                       ("melpa" . "https://melpa.org/packages/")
                       ("gnu" . "https://elpa.gnu.org/packages/")))
  (package-initialize)
  (unless (package-installed-p 'leaf)
    (package-refresh-contents)
    (package-install 'leaf))

  (leaf leaf-keywords
    :ensure t
    :config
    (leaf-keywords-init)))
```

## Example

Declarative configuration with version guards, keybindings, custom variables, hooks, and nested child packages:

```emacs-lisp
(leaf flycheck
  :doc "On-the-fly syntax checking"
  :emacs>= 24.3
  :ensure t
  :bind (("M-n" . flycheck-next-error)
         ("M-p" . flycheck-previous-error))
  :custom ((flycheck-emacs-lisp-initialize-packages . t))
  :hook (emacs-lisp-mode-hook lisp-interaction-mode-hook)
  :config
  (leaf flycheck-package
    :ensure t
    :config
    (flycheck-package-setup)))
```

Inspect what any `leaf` block generates at any time with `macroexpand-1`:

```emacs-lisp
(macroexpand-1
 '(leaf autorevert
    :custom ((auto-revert-interval . 0.1))
    :global-minor-mode global-auto-revert-mode))
```

## Key Capabilities

- **Predictable macro expansion**: Every keyword normalizes into a clean, inspectable Elisp pipeline (`macroexpand-1`), making debugging and byte-compilation transparent.
- **Zero external dependencies**: Ships with built-in keybinding (`leaf-key`) and Emacs standard library integration; extra keywords for `straight`, `elpaca`, `hydra`, `blackout`, and more live in [leaf-keywords.el](https://github.com/conao3/leaf-keywords.el).
- **Nestable blocks**: Group related packages and extensions inside parent `leaf` declarations.
- **Byte-compiler friendly**: Built-in `:defun`, `:defvar`, `:autoload`, and `:commands` declarations keep compiled `init.el` warning-free.
- **Optional package locks**: Pin archive versions and `:vc` Git commits with `leaf-lock`.

## Keywords

All built-in keywords and their `macroexpand-1` test examples are documented in [docs/keywords.md](docs/keywords.md).

| Category | Keywords |
| --- | --- |
| Basic | `:require`, `:package`, `:ensure`, `:vc`, `:preface`, `:init`, `:config`, `:defer-config`, `:commands`, `:autoload`, `:after`, `:bind`, `:bind*`, `:bind-keymap`, `:bind-keymap*`, `:repeat-map` |
| Variables | `:custom`, `:custom*`, `:custom-face`, `:pre-setq`, `:setq`, `:setq-default`, `:setf`, `:push`, `:pre-setf`, `:pre-push` |
| Lists & Hooks | `:mode`, `:interpreter`, `:magic`, `:magic-fallback`, `:hook`, `:load-path`, `:load-path*` |
| Conditions | `:disabled`, `:if`, `:when`, `:unless`, `:emacs<`, `:emacs<=`, `:emacs=`, `:emacs>`, `:emacs>=` |
| Byte-Compile & Docs | `:defun`, `:defvar`, `:doc`, `:req`, `:tag`, `:file`, `:url` |
| Misc & System | `:global-minor-mode`, `:advice`, `:advice-remove`, `:pl-*`, `:leaf-protect`, `:leaf-defer`, `:leaf-autoload`, `:leaf-defun`, `:leaf-defvar` |

Run `(leaf-available-keywords)` in Emacs to list all active keywords in evaluation order.

## Package Locks

Load `leaf-lock` before expanding declarations to pin `:ensure`/`:package` archive versions (Emacs 24.4+) and `:vc` Git commits (Emacs 29.1+):

```emacs-lisp
(eval-and-compile (require 'leaf-lock))
(package-initialize)
(when (file-exists-p leaf-lock-file)
  (leaf-lock-load))

(leaf dash :ensure t)
(leaf magit :vc (:url "https://github.com/magit/magit.git" :lisp-dir "lisp"))
```

Run `M-x leaf-lock-write` to generate `leaf-lock.eld` and `M-x leaf-lock-verify` to check all pins against installed packages. See [docs/keywords.md#optional-package-locks](docs/keywords.md#optional-package-locks) for details.

## Customize

- `leaf-defaults`: Default arguments appended to every `leaf` block.
- `leaf-expand-<keyword>`: Set to `nil` to disable expansion of a specific keyword.
- `leaf-expand-minimally`: Disable non-essential keywords when debugging.
- `leaf-default-plstore`: Default `plstore` for `:pl-*` keywords.
- `leaf-alias-keyword-alist`: Keyword alias mapping (defaults to `'((:ensure . :package))`).

## Documentation and Development

- [docs/keywords.md](docs/keywords.md): Complete keyword reference with `macroexpand-1` examples (excerpts from [leaf-tests.el](leaf-tests.el)) and `leaf-find` tips
- [docs/internals.md](docs/internals.md): Macro expansion pipeline and how to add custom keywords
- [CONTRIBUTING.org](CONTRIBUTING.org): Contribution guide (FSF copyright assignment applies for core PRs)

Run byte-compilation, lint, and tests locally:

```shell
make test
make lint
```

## License

GPL-3.0. See [LICENSE](LICENSE) for details. Copyright (C) conao3.

Contributors: [Kzflute](https://github.com/Kzflute), [KeenS](https://github.com/KeenS), [d125q](https://github.com/d125q), [grugrut](https://github.com/grugrut), [tpadioleau](https://github.com/tpadioleau), with feedback from the [Emacs-JP](http://emacs-jp.github.io/) community.
