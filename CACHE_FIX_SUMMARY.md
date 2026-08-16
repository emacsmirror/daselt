# Daselt Cache Fixes - Summary

## Issues Found

### 1. Quick-key generation not triggered on cache hit

**Location:** `daselt-mode.el`, line ~704

**Symptom:**
```
⛔ Warning (emacs): Error in /home/alex/proj/d-ext/d-emacs/mode-configs/avy/avy.dcl:
Symbol's value as variable is void: daselt-mode-quick-key-list
```

**Root Cause:**
When the cache is valid (`cache-valid` is true), the code at line 704 checks:
```elisp
(when (boundp 'daselt-mode-quick-key-list)
  (daselt-mode--generate-quick-key-variables))
```

However, `daselt-mode-quick-key-list` is defined by `daselt-mode-generate-tutorial` (line 329), which is only called in the full initialization path at line 740. When the cache is valid, the full path is skipped, so the variable is never defined, and `daselt-mode--generate-quick-key-variables` is never called.

**Fix:**
Remove the `boundp` check and call the function directly:
```elisp
;; Quick keys
(if cache-valid
    ;; Generate quick-key variables from cached state.
    (daselt-mode--generate-quick-key-variables)
```

**Patch file:** `fix-quick-key-generation.patch`

Apply with:
```bash
cd /home/alex/proj/d-ext/d-emacs
patch -p0 < fix-quick-key-generation.patch
```

Or manually edit line 703-705 of `daselt-mode.el` from:
```elisp
          (if cache-valid
              ;; Restore quick-key variables from cached state.
              (when (boundp 'daselt-mode-quick-key-list)
                (daselt-mode--generate-quick-key-variables))
```
to:
```elisp
          (if cache-valid
              ;; Generate quick-key variables from cached state.
              (daselt-mode--generate-quick-key-variables)
```

### 2. Cache hash mismatch

**Symptom:** Cache is invalidated even when nothing changed.

**Analysis:**
The hash computation in `daselt-cache.el` is stable and correct. Tests show:
- Hash values are consistent across multiple computations
- File ordering is stable (sorted alphabetically)
- Cache save/load cycle produces identical hashes

**Potential causes:**
1. **Multiple cache file locations:** There are two cache files:
   - `/home/alex/proj/d-ext/d-emacs/cache.el` (422KB, owned by alex, updated at 18:56)
   - `/home/openclaw/.openclaw/workspace/cache.el` (525 bytes, owned by openclaw, updated at 18:23)

   Ensure `daselt-cache-file` or `daselt-emacs-dir` is set correctly so the cache is always read/written to the same location.

2. **Files being modified:** If any .el file in the daselt directory or any file in the pkg-configs directory is modified between cache save and load, the hash will differ.

3. **Different Emacs instances:** If you have multiple Emacs instances running, they might have different states that affect the hash computation.

**Debugging steps:**
1. Set `setq daselt-cache-verbose t` in your init file to see cache messages
2. Check which cache file is being used by looking at the messages: "Daselt cache saved to..."
3. Compare the hash values with:
   ```elisp
   (message "Cached hash: %s" (alist-get 'source-hash daselt-cache--data))
   (message "Current hash: %s" (daselt-cache--compute-source-hash))
   ```

## Files Modified

### daselt-cache.el
- Added quotes to cache data format: `(cons 'config '%S)` and `(cons 'config-files '%S)` (already done)
- Made hash computation more defensive with type checks (already done)

### daselt-mode.el
- Remove `(boundp 'daselt-mode-quick-key-list)` check (needs patch)

## Testing

After applying the patch, test with:
1. Delete the cache file: `rm /home/alex/proj/d-ext/d-emacs/cache.el`
2. Start Emacs and enable daselt-mode
3. Check that daselt-mode loads without errors
4. Restart Emacs
5. Check that the cache is used (message: "Daselt cache is valid; skipping full generation.")
6. Check that `daselt-mode-quick-key-list` is defined and no void variable errors occur