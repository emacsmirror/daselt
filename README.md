# D-Emacs
This package is [Daselt](https://gitlab.com/nameiwillforget/daselt)'s [Emacs](https://www.gnu.org/software/emacs/) module. Daselt is a global configuration scheme for a GNU/Linux system, providing, among other things, a custom keyboard layout and a shortcut meta-layout. Daselt's Emacs component consists of several parts:

- `daselt-base` provides a host of functions for the other components that might be useful for building other packages as well.

- `daselt-coords` provides functions to for the coordinatization of layouts.

- `daselt-xkb` can import custom [xkb](https://www.x.org/wiki/XKB/)-layouts into Emacs.

- `daselt-dfk` can generate [Dual Function Keys](https://gitlab.com/interception/linux/plugins/dual-function-keys) configurations from coordinates
  and add them to layouts as a zeroth layer.

- `daselt-bind` allows Emacs to read bindings that use coordinates and store
  and manipulate them in bindlists.

- `daselt-configuration` defines the persistent `daselt-configuration`
  object, the source of truth for Daselt's configuration: the per-package
  configuration entries (bindlists, bindforms, constantlists, advicelists,
  adviceforms, hooklists), the layout data and the compiled code of the
  `.el` files under `mode-configs/`.  It is stored in the repository as
  `daselt-configuration-data.el`, loaded quickly at startup (see
  `daselt-mode`), navigable and editable through the ei-interface choice
  interface (`daselt-configuration-navigate`; ei-interface is not on MELPA
yet, link a local checkout through the Eldev file), and re-imported per
machine when the compiled code was built on a different computer
(`daselt-configuration-import-compiled-code`).  The `.dbl`/`.dcl`/...
files remain as an export target for diffing and sharing
(`daselt-configuration-export`), and single files can be re-imported
into the object (`daselt-configuration-import-file`).  Entry files
are visited in `daselt-configuration-entry-mode`, derived from
`emacs-lisp-mode`; it binds re-importing the visited file
(`C-c C-i`).

- `daselt-mode` provides a mode that implements Daselt's shortcut layout in
  Emacs.  On startup it loads the configuration object; on first start (or
  after deleting it) it runs the full generation and imports the object
  from `mode-configs/`.

The in-Emacs generation of external configurations (StumpWM, Tridactyl,
Nyxt) was removed: the sibling projects d-stump, d-tri and d-nyxt read the
Daselt bindlists themselves.

Daselt's Emacs module can now be installed through MELPA. However, to use Daselt, it is necessary to install some of its other components too.
For more information, please visit the main page of [Daselt](https://gitlab.com/nameiwillforget/daselt).
