# mise

[![License GPL 3](https://img.shields.io/badge/license-GPL_3-green.svg?style=flat)](LICENSE)
[![MELPA](http://melpa.org/packages/mise-badge.svg)](http://melpa.org/#mise)

A GNU Emacs library which uses the [mise][mise] tool
to determine per-directory/project environment variables and then set
those environment variables on a per-buffer basis.

Heavily inspired from [envrc][envrc] which created by Purcell.

<!-- markdown-toc start -->

## Contents

- [mise](#mise)
  - [Install](#install)
    - [dependencies](#dependencies)
    - [package](#package)
  - [Usage](#usage)
  - [Keeping environments current](#keeping-environments-current)
  - [Customization](#customization)
  - [Development](#development)
  - [Donate](#donate)

<!-- markdown-toc end -->

## Install

### dependencies

- Emacs, version >= 29.1
- [inheirtenv](https://github.com/purcell/inheritenv)
- [mise][mise], version >= 2025.7.1

### package

- Manually

Clone and add to `load-path`, require the package.

- Melpa

This package is available on [MELPA]. Install with `M-x package-install` `RET` `mise` within Emacs.

## Usage

```elisp
;; Directly
(require 'mise)

;; enable globally
(add-hook 'after-init-hook #'global-mise-mode)

;; or turn on in some buffer
(add-hook 'emacs-lisp-mode-hook #'mise-mode)
```

## Keeping environments current

Each directory is resolved with `mise env --json` and `mise config ls --json`,
run asynchronously; buffers in the same directory share one resolution.
A directory is resolved again when a file `mise hook-env` watches changes:
the loaded configs, the trusted configs, or the data directory mise touches
after every install and uninstall. File notifications, focus changes and
buffer display trigger the check, so editing a config or running
`mise install` elsewhere updates open buffers without a reload.

- `mise-refresh` re-resolves every `mise-mode` buffer.
- An untrusted config shows as `mise[untrusted]` in the mode line. Once per
  directory, when one of its buffers is selected and Emacs is idle, focused
  and not reading input, mise.el asks whether to trust it
  (`mise-ask-to-trust`). `mise-trust` trusts it at any time.
- `mise-environment-changed-hook` runs in a buffer whose environment changed,
  for example to restart a language server.

## Customization

- `mise-update-on-eshell-directory-change`: eshell buffers follow environments across `cd`.
- `mise-exclude-predicate`, `mise-exclude-modes`, `mise-exclude-regexps`: buffers `global-mise-mode` leaves alone.
- `mise-auto-propagate-commands`: commands that run with the buffer's environment in temp buffers.
- `mise-check-delay`: seconds a change settles before environments are checked.
- `mise-resolve-timeout`: seconds `mise-mode` waits for the first environment of a directory.

## Development

```sh
emacs -Q --batch -L . -L test -L path/to/inheritenv \
  -l test/mise-environment-test.el -l test/mise-test.el \
  -f ert-run-tests-batch-and-exit
```

[melpa]: http://melpa.org/#/git-cliff
[mise]: https://mise.jdx.dev/
[envrc]: https://github.com/purcell/envrc
