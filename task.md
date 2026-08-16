# Task: Fix cache v2 integration with daselt-mode for package-specific bindlists

### Project

Daselt — a keyboard shortcut layout system for Emacs. Source: `/home/alex/proj/d-ext/d-emacs/`

### Background

Daselt has a caching system to speed up `daselt-mode` startup. The original cache
(`daselt-cache.el`, v1) used MD5 hashing of all config files for invalidation. A new cache
(v2, now renamed to `daselt-cache.el`) was written to use filesystem metadata (modtime + size)
instead of hashing, with hook-based incremental updates via `after-save-hook`.

### What's Done

1. `daselt-cache.el` (v2) is written and working. It provides:
   - `daselt-cache-save` / `daselt-cache-load` — save/load cache to/from a file
   - `daselt-cache--initialize-data` / `daselt-cache--update-file-entry` — populate cache data
   - `daselt-cache-valid-p` — returns `t` if at least one cached file's metadata still matches
     the filesystem
   - `daselt-cache-get-config-files` — returns alist of `(filepath . contents)` for valid files
   - `daselt-cache-apply` — no-op in v2 (layout is always regenerated)
   - `daselt-cache--install-hooks` / `daselt-cache--uninstall-hooks` — manage `after-save-hook`
     for incremental updates
   - `daselt-cache-populate-from-directory` — bulk populate from directory
   - Cache data structure: alist with keys `config-files`, `metadata`, `timestamp`
   - Metadata is NOT persisted in the cache file; it's rebuilt on load via
     `daselt-cache--rebuild-metadata`

2. `daselt-mode.el` has been modified to:
   - `(require 'daselt-cache)` (now loads v2)
   - Added `(daselt-cache--install-hooks)` after cache save during mode startup (~line 740)
   - Added `(daselt-cache--uninstall-hooks)` during mode teardown (~line 752)
   - Has a cache fast path (line ~705) that calls `daselt-mode--process-cached-config-files`
     when cache is valid

3. Save/load cycle is verified working — cache file is valid Elisp, loads correctly,
   `valid-p` correctly detects modified files.

### The Problem

Package-specific bindlists are not applied when using the cache fast path. Keys stay at their
old positions.

### Root Cause

The function `daselt-mode--process-cached-config-files` (line ~447 in `daselt-mode.el`) is
broken. It was recently rewritten but the rewrite has issues:

1. It calls functions that don't exist. The rewrite references:
   - `daselt-dirs-with-eval-load-elc-or-lispcode-in-file` — **doesn't exist**. The actual
     function is `daselt-dirs-load-elc-or-lispcode-in-file` (line 549 of `daselt-dirs.el`).
   - `daselt-dirs-save-and-with-eval-apply-bindforms-in-file` — **doesn't exist**
   - `daselt-dirs-with-eval-apply-bindforms-in-file` — exists (line 794 of `daselt-dirs.el`)

2. The original cache path manually read sexps from cached contents and applied them directly,
   bypassing `eval-condition` handling. This meant:
   - Package-specific bindlists that use `with-eval-after-load` (deferred until a package
     loads) were applied immediately instead, which failed silently
   - `(buffer-file-name)` was nil in the temp buffer, so
     `daselt-bind-save-bindlist-as-variable` couldn't determine the package name or map symbol

3. The correct approach: Call the same per-file `daselt-dirs-*` functions that the full path
   uses, passing the **real filepath**. These functions call
   `daselt-dirs-act-on-sexps-in-file` which uses `find-file-noselect` to read the file. The
   cache path still saves time by:
   - Skipping expensive layout generation (xkb, dfk, boundaries)
   - Skipping directory traversal
   - Only processing known valid files

### What the Full Path Does (for reference)

The full path (line ~713-726 of `daselt-mode.el`) calls
`daselt-dirs-act-on-pkg-files-by-type-and-maybe-kill` with these operations in order:

```elisp
`((daselt-dirs-with-eval-load-elc-or-lispcode-in-file .  "del")                          ; Note: has special prefix
  (daselt-dirs-save-and-with-eval-apply-bindlists-in-file . ("dbl" "-special"))          ; -special = negative match
  (daselt-dirs-save-bindlists-in-file . ("dbl" "special"))                               ; special = positive match
  (daselt-dirs-save-bindforms-in-file . "dbf")
  (daselt-dirs-with-eval-set-constantlists-in-file . ("dcl" "-special"))
  (daselt-dirs-with-eval-add-advicelists-in-file . ("dal" "-special"))
  (daselt-dirs-with-eval-add-adviceforms-in-file . ("daf" "-special"))
  (daselt-dirs-with-eval-process-hooklists-in-file . ("dhl" "-special")))
```

Important: The type suffixes `"-special"` and `"special"` are negative/positive matchers.
`("dbl" "-special")` means "files with extension `dbl` whose name does NOT contain `special`".
`("dbl" "special")` means the opposite.

> **Verified:** `daselt-dirs-with-eval-load-elc-or-lispcode-in-file` is a typo in the full
> path — it is a void function. The real function is
> `daselt-dirs-load-elc-or-lispcode-in-file` (line 549). The full path's `condition-case`
> silently swallows the void-function error, so `.del` files are currently not loaded on the
> full path either.

### Key Functions in `daselt-dirs.el`

- `daselt-dirs-act-on-sexps-in-file` (line 511): Opens file with `find-file-noselect`,
  iterates over sexps calling a function for each
- `daselt-dirs-save-and-with-eval-apply-bindlists-in-file` (line 725): Saves bindlist as
  variable, handles eval conditions with `with-eval-after-load`, applies bindlist
- `daselt-dirs-save-bindlists-in-file` (line 711): Saves bindlists as variables only
  (no application)
- `daselt-dirs-with-eval-apply-bindlists-in-file` (line 697): Applies bindlists (no save)
- `daselt-dirs-save-bindforms-in-file` (line 781): Evaluates sexps, saves results as variables
- `daselt-dirs-with-eval-apply-bindforms-in-file` (line 794): Evaluates sexps, applies them
- `daselt-dirs-with-eval-set-constantlists-in-file` (line 835): Sets constants with eval
  conditions
- `daselt-dirs-with-eval-add-advicelists-in-file` (line 961, generated): Adds advice with eval
  conditions
- `daselt-dirs-with-eval-add-adviceforms-in-file` (line 976, generated): Evaluates, adds advice
- `daselt-dirs-with-eval-process-hooklists-in-file` (line 998): Processes hooks with eval
  conditions

All of these take an optional filepath argument (defaulting to `(buffer-file-name)`) and call
`daselt-dirs-act-on-sexps-in-file` internally.

### What Remains

1. Fix `daselt-mode--process-cached-config-files` (line ~447 of `daselt-mode.el`):
   - For each cached file, determine the extension and whether it's "special"
   - Call the correct `daselt-dirs-*` function for that file type, passing the real filepath
   - Match the same dispatch logic as the full path (see above), including the
     special/non-special distinction
   - The function should guard with `(file-exists-p filepath)` since cached files might have
     been deleted
   - Wrap in `(let ((undo-tree-auto-save-history nil)))` like the full path

2. The correct dispatch for `.dbl` files:
   - If the filename contains `special`: call `daselt-dirs-save-bindlists-in-file` (save only)
   - If not: call `daselt-dirs-save-and-with-eval-apply-bindlists-in-file` (save AND apply with
     eval conditions)

3. The correct dispatch for `.dbf` files:
   - The full path only has `daselt-dirs-save-bindforms-in-file` for ALL `.dbf` files. It does
     NOT separately apply them. Check if this is correct or if application happens elsewhere.

4. The correct dispatch for `.del` files:
   - The full path uses `daselt-dirs-w…load-elc-or-lispcode-in-file`. Verify the exact function
     name with `grep "load-elc" daselt-dirs.el`. The `w…` abbreviation likely means `with-eval`
     prefix.

5. Test end-to-end: Toggle `daselt-mode` on with cache enabled, verify that package-specific
   keybindings work correctly (e.g., keys in `org-mode-map`, `magit-mode-map`, etc. are
   rebound).

6. Handle the special vs -special matching: In the full path,
   `daselt-dirs-act-on-pkg-files-by-type-and-maybe-kill` uses the second element of each spec
   as a filter. `("dbl" "-special")` means "dbl files NOT containing 'special'". `("dbl"
   "special")` means "dbl files containing 'special'". The cache path must replicate this
   dispatch.

### Files

| File | Purpose |
| --- | --- |
| `/home/alex/proj/d-ext/d-emacs/daselt-cache.el` | Cache v2 (renamed from `daselt-cache-v2.el`) — working |
| `/home/alex/proj/d-ext/d-emacs/daselt-mode.el` | Mode definition — needs `daselt-mode--process-cached-config-files` fixed |
| `/home/alex/proj/d-ext/d-emacs/daselt-dirs.el` | Directory/file processing functions — read-only reference |
| `/home/alex/proj/d-ext/d-emacs/daselt-bind.el` | Bindlist application — read-only reference |

### Notes

- Lexical binding is used throughout (`-*- lexical-binding: t; -*-`)
- When using `let` with bindings that reference each other, use `let*` (sequential binding),
  not `let` (parallel binding) — this caused a persistent bug in v2
- The `undo-t…save-history` variable (abbreviated in the source as `undo-t…save-history`,
  likely `undo-tree-auto-save-history`) should be bound to `nil` during file processing
- File permissions: these files may be owned by `alex`, not `openclaw` — use `cp` or `sed` if
  edit fails with `EACCES`
