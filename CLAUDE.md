# LispEdit

A Common Lisp structure editor inspired by the InterLisp structure editor, ported from LISPF4.

## Project Overview

LispEdit provides an image-based development environment for Common Lisp. The core is a structure editor that operates on s-expressions directly (not text), enabling in-environment editing of functions, macros, variables, and property lists.

The project supports SBCL, CLISP, and CCL.

## Source Files

- `LispEdit.lisp` — The entire codebase (single file, ~460 lines)
- `EDIT.txt` — Editor command reference manual
- `ImageBasedDevelopment.txt` — Description of image-based vs disk-based development
- `LICENSE.txt` — BSD 2-clause license

## Architecture

All code lives in the `LISPEDIT` package which shadows `DEFUN`, `DEFMACRO`, and `LOAD` from `COMMON-LISP`:

- **Custom `DEFUN`/`DEFMACRO`**: Store source s-expressions on symbol property lists (`FNCELL`) so the editor can retrieve and modify them
- **Custom `LOAD`**: Uses the custom `DEFUN`/`DEFMACRO` when loading files
- **`EDITS`**: Core editor loop — a PROG-based state machine using GO for control flow. All editor commands are dispatched here
- **`EDITF`/`EDITV`/`EDITP`**: Entry points for editing functions, variables, and property lists (macros wrapping `EDITS`)
- **`*DEFINITIONS*`**: Record of all top-level definitions (`EDDEF`), filled by `RECORD-DEFINITION` (from `DEFUN`/`DEFMACRO` and the macros in package `LISPEDIT-DEFINERS`) and by `LOAD`. The `LISPEDIT` package itself is not recorded
- **Comments**: In stored source a comment is `(* "text")` (end of line) or `(** "text")` (own line). `LOAD` makes them, `CODE-OF` removes them before evaluation, and `SOURCE-TEXT` prints them as `;`. `*COMMENTS*` is `NIL` for a definition whose data only looks like comments
- **`EDITD`**: Edits any recorded definition (`EDDEF`) as a whole form. `REDEFINE` evaluates and records the result
- **Files**: `LOAD` keeps the exact text of each file as `EDUNIT`s in `*FILES*`. `SAVEFILES` writes it back with only the changed units replaced; text that did not change must stay byte for byte the same
- **`MAKEFILE`**: Writes a package (`DEFPACKAGE`, then its recorded definitions in order) to a loadable text file
- **`SAVE-IMAGE`**: Platform-conditional macro for saving Lisp images (SBCL/CLISP/CCL)

## Key Conventions

- Code uses uppercase symbols throughout (traditional Lisp style)
- Destructive list operations (`RPLACA`, `RPLACD`, `NCONC`, `NSUBST`) are used intentionally for in-place editing
- The editor works on a `COPY-TREE` of the input, only committing changes on `OK`
- Editor commands are read from `*QUERY-IO*`
- `PROG`/`GO` style (not functional) is used for the main editor loop

## Loading

```lisp
(load "LispEdit.lisp")
(lispedit:use-lispedit)
```

The older way, a `shadowing-import` of `DEFUN`, `DEFMACRO` and `LOAD` followed by `use-package`, must keep working. So don't export more names that conflict with `COMMON-LISP` from `LISPEDIT`; put them in `LISPEDIT-DEFINERS`.

## Exported Symbols

`DEFUN`, `DEFMACRO`, `EDITF`, `EDITV`, `EDITP`, `EDITS`, `LOAD`, `MAKEFILE`, `SAVE-IMAGE`, `CEXPR`, `FINDCALLERS`, `EDITCALLERS`, `EDIT4E`, `EDITFINDP`, `ESUBST`, `CHANGENAME`, `EDITE`, `EDITL`, `EDITFNS`, `USE-LISPEDIT`, `DELDEF`, `EDITD`, `FILES?`, `SAVEFILES`, `ADDTOFILE`
