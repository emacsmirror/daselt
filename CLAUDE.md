# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

D-Emacs is the Emacs module of [Daselt](https://gitlab.com/nameiwillforget/daselt), a system-wide keyboard layout and shortcut meta-layout. Bindings are written against **key coordinates** rather than key names, so one set of bindings works on every Daselt layout. Requires Emacs 30.1+. Sibling checkouts live next to this one (`../daselt` holds the `dxkb` xkb file, `../d-stump`, `../d-tri` read the bindlists themselves).

## Commands

Tests use [Eldev](https://emacs-eldev.github.io/eldev/) and ERT:

```sh
eldev test                                   # all tests in test/
eldev test -f daselt-configuration-test.el   # one file
eldev test daselt-config-kind-from-filename  # one test by name (ERT selector)
eldev compile                                # byte-compile the core files (lint for warnings)
```

`Eldev` excludes `mode-configs/`, `tmp/` and `daselt-configuration-data.el` from the main fileset, so the abv tests under `mode-configs/abv/` are **not** run by `eldev test`. Run them directly; they need the external `abv` and `ei-interface` packages (not on MELPA, local checkouts in `~/.emacs.d/site-lisp/`):

```sh
emacs -Q --batch -L . -L mode-configs/abv \
  -L ~/.emacs.d/site-lisp/abv -L ~/.emacs.d/site-lisp/ei-interface \
  -l mode-configs/abv/daselt-abv-layout-tests.el \
  -f ert-run-tests-batch-and-exit
```

Each `daselt-abv-<module>.el` has a matching `daselt-abv-<module>-tests.el`. They all require `daselt-abv-tests--setup.el`, which hardcodes `~/proj/d-ext/d-emacs` and generates real layouts from `~/proj/d-ext/daselt/d-xkb/dxkb`.

`daselt-configuration.el` requires `ei-interface`, so anything loading `daselt` needs it on the load path (the `Eldev` file adds `~/.emacs.d/site-lisp/ei-interface/`).

## Architecture

### Core libraries (repo root), in dependency order

`daselt.el` is the entry point: it defines `daselt-emacs-dir` and `daselt-stump`, then requires everything below.

- `daselt-base` — generic list/string/buffer/recursion utilities used everywhere.
- `daselt-eieio` — EIEIO classes (`daselt-coords`, `daselt-placeval`, `daselt-layer`, `daselt-layout`, `daselt-binding`, `daselt-bindlist`) plus persistent-object readers/writers.
- `daselt-coords` — coordinate system: absolute ↔ relative conversion, layer/row shifts, formal places, drawing layouts as tables.
- `daselt-xkb` — parses the `dxkb` xkb file into layout constants (`daselt-xkb-<name>-layout`).
- `daselt-dfk` — Dual Function Keys config generation; adds modifiers as **layer 0** on top of an xkb layout to produce `daselt-dfk-layout`.
- `daselt-bind` — bindlists: validation, sorting/formatting, coordinate → key-string translation, key translations (the `C-g` handling branches on `daselt-stump`), applying to keymaps.
- `daselt-configuration` — the persistent configuration object (below).
- `daselt-mode` — the global minor mode; loads and applies the configuration at startup.

### Coordinates and bindlists

A coordinate is `(LAYER ROW COL)`, with row and column **relative to the layout midpoint** (negative = left/up; `daselt-coords-abs-mid` and the shift customs define the mapping). A bindlist is headed by a keymap symbol and holds bindings whose key is a string, a coordinate, or a `(MODIFIERS . KEY)` cons:

```elisp
(global-map
 (("C-" . (1 0 -4)) . #'scroll-down-command)   ; modifier prefix + coordinate
 ((0 1 -7) . #'event-apply-alt-modifier)       ; bare coordinate
 ("<f7>" . #'event-apply-hyper-modifier)       ; plain key string
 (("M-" . (4 -1 2))))                          ; no value = unbind
```

`example-user-defined-bindlist.dbl` is the documented reference. The `;;;;` outline comments inside bindlists are produced by the sort-and-format function, which rewrites the list and drops hand-written comments.

### The configuration object (branch `configuration-rewrite`)

`daselt-configuration` (an `eieio-persistent`) is the single source of truth. It replaced both the old `daselt-dirs` directory walk and the cache system. It holds:

- `packages` — one `daselt-package-config` per `mode-configs/<pkg>/` directory, each with an `enabled` flag and lists of `daselt-config-entry` objects,
- layout data (`layout-data`, `xkb-digest`, boundaries, key translations),
- `code` — the compiled forms of the `.el` files under `mode-configs/`, with per-machine fingerprints in `compile-info`.

It is serialized to the tracked file `daselt-configuration-data.el`. That file is generated — don't hand-edit it; change the source file and re-import.

Entry files under `mode-configs/<pkg>/` are classified by extension:

| ext | slot | content |
|---|---|---|
| `.dbl`, `.deio` | `bindlists` | bindlist |
| `.dbf` | `bindforms` | form evaluating to a bindlist |
| `.dcl` | `constantlists` | `(VAR . VALUE-FORM)` list |
| `.dal` / `.daf` | `advicelists` / `adviceforms` | advice specs / form evaluating to them |
| `.dhl` | `hooklists` | `(FUNCTION . HOOK)` pairs |

and by **filename modifier** into a `kind` (`daselt-configuration--kind-from-filename`): `-init` in the directory or file name → `init` (applied immediately at startup); `special` in the file name → `special` (saved as a variable, never applied); `-user-defined` → `user-defined`; otherwise `normal` (deferred until the package loads). The `daselt-<pkg>.el` files beside them hold the commands the bindlists refer to; they are compiled into the object's `code` slot rather than loaded as ordinary libraries.

Flow:

- **Import**: `daselt-configuration-import` (whole `mode-configs/` tree), `daselt-configuration-import-file` (one file; `C-c C-i` in `daselt-configuration-entry-mode`), `daselt-configuration-import-compiled-code`.
- **Export**: `daselt-configuration-export` writes entries back to their source files, for diffing and sharing.
- **Startup** (`daselt-mode`): load the object → if the layout data is stale (xkb digest mismatch) or the object is missing, run `daselt-mode--full-generation` (xkb parse, layout choice, dfk import, boundaries) and re-import → if the code fingerprint doesn't match this machine or the sources changed, re-import compiled code → `daselt-configuration-apply`.
- **Editing**: `daselt-configuration-navigate` and the `daselt-configuration-edit-*` buffers go through `ei-interface`.

### mode-configs/abv

The largest package config: Daselt's integration with the external `abv` abbreviation package, specializing abv generics for the Daselt layout. `daselt-abv.el` only requires the component modules in order (layout → ergonomics → typing → distill → inflection → names → syntax-help). Its keybindings are in `abv.dbl`, documented in `doc/keybindings.org`.

## Stale material

Some files predate the configuration rewrite and describe machinery that no longer exists: the commentary in `daselt.el` (mentions `daselt-dirs`, `daselt-stump`, `daselt-tri`), `verify-cache-fix.sh` and `fix-quick-key-generation.patch` (old cache system), `mode-configs-eieio/`, and the `#…#` autosave files. In-Emacs generation of StumpWM/Tridactyl/Nyxt configs was removed. Trust `README.md` and the commentary of `daselt-configuration.el` / `daselt-mode.el` over these.
