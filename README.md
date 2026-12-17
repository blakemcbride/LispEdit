*LISP Editor*

The included code attempts to create an image based development
environment as described in the file named ImageBasedDevelopment.txt

The included structure editor is where the focus of my effort has been
thus far.  It is a pretty complete substantial sub-set of the standard
InterLisp structure editor for Common Lisp.  I have done some minimal
testing on all of its functions.  As far as I know, it functions error
free.

Since Common Lisp does not keep source s-exp's on loaded source code,
I had to re-define the standard DEFUN & DEFMACRO to save a copy of the
source on the symbol's property list, in addition to doing what DEFUN
& DEFMACRO are supposed to do.  You must use these if you wish to edit
functions and macros.  I have also created a LOAD that will use the
defined DEFUN & DEFMACRO facilities.

To load the editor and make it available in the current package:

    (load "LispEdit.lisp")
    (lispedit:use-lispedit)

This replaces DEFUN, DEFMACRO, LOAD, and the other standard definers
(DEFVAR, DEFSTRUCT, DEFCLASS, DEFMETHOD, etc.) in the current package by
ones that record what they define.  To replace only the first three, use
the following instead.  The shadowing-import must come first.

    (shadowing-import '(lispedit:defun lispedit:defmacro lispedit:load))
    (use-package :lispedit)

The editor provides four function.  One edits functions and macros,
one for variables, one for property lists, and one for s-exp's.
So, for example, a function named MyFun may be edited as follows:

    (EDITF MyFun)

You should not quote the function name.  EDITD does the same for the
definitions of structures, classes, methods, types, etc.  A complete reference manual
for the editor is contained in the file named EDIT.txt

There is also a function named MAKEFILE.  It writes a package, with all
of its recorded definitions in their original order, into an external
text file in a form suitable for reloading with the accompanying LOAD.
Comments in files read with that LOAD are kept, and can be edited.

The editor also keeps track of the files that were loaded.  (FILES?)
shows which definitions have changed, and (SAVEFILES) updates the files,
leaving everything else in them as it is.

FUTURE

Changes to DEFPACKAGE forms are not tracked, and FINDCALLERS does not
search methods and classes yet.

I suppose currently the real value in this package is the structure
editor.  That is pretty complete and useful.  Much of the rest of the
code represents a small effort to create an environment that would render
the structure editor useful.

Source code for this system is available at:  [https://github.com/blakemcbride/LispEdit](https://github.com/blakemcbride/LispEdit)

Blake McBride
blake@mcbridemail.com

