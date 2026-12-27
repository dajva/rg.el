# rg.el

[![License GPL 3](https://img.shields.io/badge/license-GPL_3-green.svg?style=flat)](LICENSE)
[![MELPA Stable](https://stable.melpa.org/packages/rg-badge.svg)](https://stable.melpa.org/#/rg)
[![MELPA](https://melpa.org/packages/rg-badge.svg)](https://melpa.org/#/rg)
[![Build Status](https://github.com/dajva/rg.el/actions/workflows/build.yml/badge.svg?branch=master)](https://github.com/dajva/rg.el/actions/workflows/build.yml)
[![Coverage Status](https://coveralls.io/repos/github/dajva/rg.el/badge.svg)](https://coveralls.io/github/dajva/rg.el)

**Use [ripgrep](https://github.com/BurntSushi/ripgrep) from inside Emacs.**

Ripgrep is a fast and versatile search tool written in Rust that
replaces both grep-like (search one file) and ag-like (search many
files) tools. For an introduction and benchmarks, see
[ripgrep is faster than {grep, ag, git grep, ucg, pt, sift}](https://blog.burntsushi.net/ripgrep/).

`rg.el` puts a convenient Emacs interface on top of it.

![screenshot](screenshot.png)

## Features

- Search by regexp or literal string, in a directory, the current
  project or with "do what I mean" defaults based on the symbol at
  point.
- Filter by file type using ripgrep's built-in type aliases, plus your
  own.
- Refine a search from the result buffer: toggle case sensitivity,
  ignore files, change the directory, file type or query and rerun.
- Edit the results in place and write the changes back to the files
  with [wgrep](https://github.com/mhayashi1120/Emacs-wgrep).
- Save searches in named buffers and manage them in an `ibuffer`-like
  list.
- An optional magit-style menu built with
  [transient](https://github.com/magit/transient).
- Define your own search commands with `rg-define-search`.

## Requirements

[ripgrep](https://github.com/BurntSushi/ripgrep#installation) must be
installed and available as `rg` in your `PATH`. For supported Emacs
versions and package dependencies, see the
[installation documentation](https://rgel.readthedocs.io/en/latest/usage.html#installation).

## Installation

### package.el

The package is available on
[MELPA Stable](https://stable.melpa.org/#/rg) and
[MELPA](https://melpa.org/#/rg):

<kbd>M-x</kbd> `package-install` <kbd>RET</kbd> `rg` <kbd>RET</kbd>

### use-package

``` el
(use-package rg
  :ensure t
  :config
  (rg-enable-default-bindings))
```

### Guix

Available as [emacs-rg](https://packages.guix.gnu.org/packages/emacs-rg/):

``` shell
guix package -i emacs-rg
```

### Manual

Put `rg.el` and the rest of the elisp files somewhere in your
`load-path` and require the package:

``` el
(require 'rg)
```

`rg` and friends are autoloaded, so loading can be deferred if you
have autoloads set up.

## Quick start

Enable the default key bindings:

``` el
(rg-enable-default-bindings)
```

This binds <kbd>C-c s</kbd> to `rg-menu`, a
[magit](https://github.com/magit/magit)-like menu where you can toggle
ripgrep flags such as `--hidden` or `--word-regexp` before starting a
search. For a quick search with the defaults, just press the key for
the search right away:

| Key                  | Command                  | Description                                          |
|----------------------|--------------------------|------------------------------------------------------|
| <kbd>C-c s r</kbd>   | `rg`                     | Regexp search, prompting for files and directory     |
| <kbd>C-c s t</kbd>   | `rg-literal`             | Literal (non-regexp) search                          |
| <kbd>C-c s p</kbd>   | `rg-project`             | Search in the current project                        |
| <kbd>C-c s d</kbd>   | `rg-dwim`                | Search for the thing at point in the current project |
| <kbd>C-c s c</kbd>   | `rg-dwim-current-dir`    | Search for the thing at point in the current directory |
| <kbd>C-c s f</kbd>   | `rg-dwim-current-file`   | Search for the thing at point in files named like the current file |
| <kbd>C-c s l</kbd>   | `rg-list-searches`       | List all search buffers                              |
| <kbd>C-c s s</kbd>   | `rg-save-search`         | Save the current search buffer                       |
| <kbd>C-c s S</kbd>   | `rg-save-search-as-name` | Save the current search buffer with a name           |

In a search results buffer, the same key opens the menu with commands
for refining the current search instead: change the regexp, files or
directory, rerun it, or move back and forward in the search history.

The menu is built with [transient](https://github.com/magit/transient),
so it can be customized the same way as in magit.

This sets up the bindings eagerly. If you care about startup time, see
the [documentation](https://rgel.readthedocs.io) for how to load the
package lazily.

### Prefer a plain key map?

To bind <kbd>C-c s</kbd> to a regular prefix key map instead of the
menu, turn the menu off before enabling the bindings:

``` el
(setq rg-use-transient-menu nil)
(rg-enable-default-bindings)
```

The key map has the same keys as the table above, except
<kbd>c</kbd> and <kbd>f</kbd>, and adds <kbd>C-c s k</kbd>
(`rg-kill-saved-searches`) to kill all saved search buffers.

### Custom searches

Create your own search commands, optionally with a menu entry:

``` el
(rg-define-search search-everything-at-home
  "Search files including hidden in home directory"
  :query ask
  :format literal
  :files "everything"
  :flags ("--hidden")
  :dir (getenv "HOME")
  :menu ("Search" "h" "Home"))
```

### Old defaults

`rg.el` 2.0.0 changed several defaults to improve the look and feel
and make the key bindings more consistent. To get the old behavior
back:

``` el
(rg-use-old-defaults)
```

## Documentation

Full documentation is available online at
<https://rgel.readthedocs.io> and as an Info manual included in the
package (<kbd>C-h i</kbd> <kbd>m</kbd> `RG` <kbd>RET</kbd>).

## Contributing

Contributions are welcome! To get started:

1. Install [Cask](https://github.com/cask/cask).
2. Install the dependencies:

   ``` shell
   make deps
   ```

3. Run the tests:

   ``` shell
   make test
   ```

See the
[contribution guide](https://rgel.readthedocs.io/en/latest/contribute.html)
for more details.

## License

GPL-3.0 or later. See [LICENSE](LICENSE).
