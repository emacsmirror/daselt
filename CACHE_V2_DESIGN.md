# Daselt Cache v2 - Hook-Based Incremental Caching

## Problems with v1 (Hash-Based Cache)

1. **Fragile hash invalidation**: Any file change (including autosave) invalidates the cache
2. **All-or-nothing approach**: One file changed = full cache rebuild
3. **Expensive hash computation**: Needs to read all files to compute hash
4. **No true speedup**: Still processes all files, just uses cached contents

## v2 Design - Hook-Based Incremental Caching

### Core Concepts

1. **Per-file metadata tracking**: Each cached file has metadata (modtime, size)
2. **Incremental updates**: File save hooks update cache for that specific file
3. **Selective validity**: Only cache entries for unchanged files are used
4. **No hashing**: No need to hash entire directory trees

### How It Works

#### Cache Data Structure

```elisp
daselt-cache--data =
  (list
    (cons 'config-files
          '(("/path/to/file1.dbl" . "contents...")
            ("/path/to/file2.dcl" . "contents...")))
    (cons 'metadata
          '(("/path/to/file1.dbl" . (modtime . size))
            ("/path/to/file2.dcl" . (modtime . size))))
    (cons 'timestamp 1782577800.0))
```

#### Cache Lifecycle

1. **Initial population**: When daselt-mode first starts, it reads all config files and populates the cache
2. **Incremental updates**: When a config file is saved, the `after-save-hook` updates just that file's cache entry
3. **Cache loading**: On subsequent starts, cache is loaded and metadata is rebuilt from filesystem
4. **Selective application**: Only cache entries that match current file metadata are used

#### File Save Hook

```elisp
(defun daselt-cache--maybe-update-on-save ()
  "Update cache for the current buffer if it's a config file."
  (when (and daselt-cache-on-save
             (file-in-directory-p (buffer-file-name)
                                  daselt-dirs-pkg-configs-directory))
    ;; Update cache for this file
    (daselt-cache--update-file-entry (buffer-file-name)
                                     (buffer-string))
    (daselt-cache-save)))
```

### Integration with daselt-mode

#### Load Path (Cache Hit)

```elisp
(let ((cached-files (daselt-cache-get-config-files)))
  (when cached-files
    ;; Process only valid cached files
    (daselt-mode--process-cached-config-files cached-files)))
```

#### Miss Detection

If a file has been modified:
- `daselt-cache--metadata-unchanged-p` returns nil
- File is not included in `daselt-cache-get-config-files` results
- File must be read from disk

#### Hybrid Approach

For files that have changed:
1. Read from disk
2. Update cache entry
3. Save cache

For unchanged files:
1. Use cached contents
2. Skip disk read

### API Functions

#### Core Functions

- `daselt-cache-load()` - Load cache from file, rebuild metadata
- `daselt-cache-save()` - Save cache data to file
- `daselt-cache-invalidate()` - Delete cache file and reset
- `daselt-cache-invalidate-file(filepath)` - Remove single file from cache

#### Cache Population

- `daselt-cache-populate-from-directory(&optional dir)` - Read all config files and populate cache

#### Cache Query

- `daselt-cache-get-config-files()` - Return valid cached files (metadata matches)
- `daselt-cache--file-metadata(filepath)` - Get current file metadata
- `daselt-cache--metadata-unchanged-p(filepath metadata)` - Check if file unchanged

#### Hook Management

- `daselt-cache--install-hooks()` - Install after-save hooks
- `daselt-cache--uninstall-hooks()` - Remove after-save hooks

### Configuration Options

```elisp
(defcustom daselt-cache-enabled t
  "If non-nil, cache the Daselt configuration between sessions.")

(defcustom daselt-cache-file nil
  "File where the Daselt cache is stored.
If nil, defaults to daselt-cache-v2.el in daselt-emacs-dir.")

(defcustom daselt-cache-verbose nil
  "If non-nil, print messages about cache operations.")

(defcustom daselt-cache-on-save t
  "If non-nil, update cache when config files are saved.")
```

### Migration from v1 to v2

1. **Backup old cache**: `mv cache.el cache-v1-backup.el`
2. **Replace require**: Change `(require 'daselt-cache)` to `(require 'daselt-cache-v2)`
3. **Update function calls**: No changes needed - API is compatible
4. **Initial population**: First run will populate cache from disk

### Advantages

1. **Per-file granularity**: Only invalidates changed files
2. **No expensive hashing**: Uses filesystem metadata instead
3. **Incremental updates**: File save = cache update, no rebuild needed
4. **Robust**: Autosaves don't affect cache (only final saves)
5. **Fast startup**: No hash computation, just metadata checks

### Limitations

1. **Metadata-based**: Relies on filesystem metadata being accurate
2. **No content hashing**: Could theoretically miss certain edge cases
3. **Hook overhead**: Slight overhead on file saves (minimal in practice)

### File Types Supported

- `.del` - Emacs Lisp code files
- `.dbl` - Bindlist files
- `.dbf` - Bindform files
- `.dcl` - Constantlist files
- `.dal` - Advicelist files
- `.daf` - Adviceform files
- `.dhl` - Hooklist files

### Testing

```elisp
;; Test cache load/save
(setq daselt-cache-verbose t)
(daselt-cache-load)
(daselt-cache-populate-from-directory)
(daselt-cache-save)

;; Test cache validity
(let ((files (daselt-cache-get-config-files)))
  (message "Valid cached files: %d" (length files)))

;; Test file update
(with-current-buffer (find-file-noselect "/path/to/config.dbl")
  (insert "something")
  (save-buffer))  ;; Should trigger cache update
```

### Debugging

Enable verbose mode to see cache operations:

```elisp
(setq daselt-cache-verbose t)
```

Messages you'll see:
- `Daselt cache loaded from /path/to/cache.el`
- `Daselt: updating cache for /path/to/file.dbl`
- `Daselt: cache populated from 42 files`
- `Daselt cache saved to /path/to/cache.el`