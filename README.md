# LispEdit

LispEdit is a structure editor for Common Lisp, and a set of tools for
image based development built around it.  You edit functions, macros,
variables, structures, classes and methods inside the running Lisp, as
s-expressions rather than as text, and write the changes back to your
source files when you are ready.

The editor is a substantial subset of the standard InterLisp structure
editor, ported from LISPF4.  ImageBasedDevelopment.txt explains the way
of working that it is meant for.

It runs on SBCL, CLISP and CCL, and is a single file with no
dependencies.

## A short session

The file area.lisp contains:

    ;; The area of a rectangle
    (defun area (width height)
      (+ width height))   ; oops

    (defun show-area (w h)
      (format t "Area: ~a~%" (area w h)))

Load it, find the mistake, and fix it in place:

    * (load "LispEdit.lisp")
    * (lispedit:use-lispedit)
    * (load "area.lisp")
    * (show-area 3 4)
    Area: 7

    * (editf area)
    EDIT> PP
    (LAMBDA (WIDTH HEIGHT) (+ WIDTH HEIGHT))
    EDIT> (R + *)
    EDIT> PP
    (LAMBDA (WIDTH HEIGHT) (* WIDTH HEIGHT))
    EDIT> OK

    * (show-area 3 4)
    Area: 12

PP prints the current expression, (R + *) replaces + by *, and OK leaves
the editor and puts the new definition into effect.  Then update the file:

    * (files?)
    /home/me/area.lisp
      CHANGED (DEFUN AREA)
    * (savefiles)

Only the definition of AREA is rewritten.  All other text in the file,
including comments, stays exactly as it was.

## Loading

    (load "LispEdit.lisp")
    (lispedit:use-lispedit)

Common Lisp does not keep the source of what it loads.  So USE-LISPEDIT
replaces LOAD, DEFUN, DEFMACRO, and the other standard definers (DEFVAR,
DEFSTRUCT, DEFCLASS, DEFMETHOD, etc.) in the current package by ones that
do what the standard ones do and also record the source.  Only what was
recorded this way can be edited.  Files loaded with this LOAD need no
changes; they may use the standard definers.

To replace only LOAD, DEFUN and DEFMACRO, use this instead.  The
shadowing-import must come first.

    (shadowing-import '(lispedit:defun lispedit:defmacro lispedit:load))
    (use-package :lispedit)

## What is in it

Names are not quoted in the first four of these.

| | |
|---|---|
| `(EDITF name)` | Edit a function or macro |
| `(EDITV name)` | Edit the value of a variable |
| `(EDITP name)` | Edit a property list |
| `(EDITD name)` | Edit any definition: structure, class, method, type, etc. |
| `(EDITS s)` | Edit an s-expression, and return the result |
| `(FINDCALLERS 'name)` | List the functions and macros in which a name occurs |
| `(EDITCALLERS 'name)` | Edit all of these |
| `(FILES?)` | Show what has changed since the files were loaded |
| `(SAVEFILES)` | Write the changes back to the files |
| `(MAKEFILE "file")` | Write a whole package to a new text file |
| `(SAVE-IMAGE "file")` | Save the Lisp image.  This ends the session in SBCL and CCL |

The editor can undo changes, search with patterns, move and rearrange
expressions, and define new commands.  Comments in loaded files are kept,
and can be edited too.  EDIT.txt is the complete reference manual.

## Limits

- Rewritten definitions are laid out by the Lisp pretty printer, not as
  you had them.
- Changes to exports, imports, etc. of a package are not written to the
  files by SAVEFILES.  MAKEFILE does write them.
- FINDCALLERS does not search methods and classes yet.
- In CCL, backquoted expressions are edited and written in their expanded
  form, because that is how CCL reads them.

## Tests

    sbcl --script test-editor.lisp

The tests also run in the others.  There they end with an error about the
package SB-EXT, after the results, which can be ignored:

    clisp -q -norc test-editor.lisp
    ccl --no-init --batch --load test-editor.lisp

## Source

Source code for this system is available at:  [https://github.com/blakemcbride/LispEdit](https://github.com/blakemcbride/LispEdit)

Blake McBride
blake@mcbridemail.com

