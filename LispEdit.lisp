;; Common Lisp Structure Editor

;; The editor code was taken from the structure editor in LISPF4 and is:
;;     Copyright (c) 1984 Dr. Mats Nordstrom, Hans Eriksson, Kristina Johansson, Dr. Tore Risch,
;;                        Mats Carlsson, and Jaan Koort
;;     All rights reserved.

;; It was subsequently enhanced and converted to Common Lisp by:
;;     Copyright (c) 2015 Blake McBride (blake@mcbridemail.com)

;; It is released under the license that accompanies this file.


(CL:DEFPACKAGE "LISPEDIT"
  (:USE "COMMON-LISP")
  (:SHADOW "DEFMACRO"
	   "DEFUN"
	   "LOAD")
  (:EXPORT "DEFUN"
	   "DEFMACRO"
	   "EDITF"
	   "EDITV"
	   "EDITP"
	   "EDITS"
	   "LOAD"
	   "MAKEFILE"
	   "SAVE-IMAGE"
	   "CEXPR"
	   "FINDCALLERS"
	   "EDITCALLERS"
	   "EDIT4E"
	   "EDITFINDP"
	   "ESUBST"
	   "CHANGENAME"
	   "EDITE"
	   "EDITL"
	   "EDITFNS"
	   "USE-LISPEDIT"
	   "DELDEF"
	   "EDITD"
	   "FILES?"
	   "SAVEFILES"
	   "ADDTOFILE"))

;; DEFVAR, DEFSTRUCT and so on that record what they define.  They are in a
;; package of their own so that (USE-PACKAGE "LISPEDIT") has no more name
;; conflicts than DEFUN, DEFMACRO and LOAD.  See USE-LISPEDIT.
(CL:DEFPACKAGE "LISPEDIT-DEFINERS"
  (:USE))

(IN-PACKAGE "LISPEDIT")

(DEFPARAMETER *PACKAGE-SPECIAL* '(
				  (SHADOW 'DEFMACRO)
				  (SHADOW 'DEFUN)
				  (SHADOW 'LOAD)
				  (SETF (GET 'DEFMACRO 'FNCELL)
				   '(MACRO (&REST ARGS)
				     `(PROGN (COMMON-LISP:DEFMACRO ,@(COND ((FBOUNDP 'CODE-OF)
									    (FUNCALL (SYMBOL-FUNCTION 'CODE-OF) ARGS))
									   (T ARGS)))
					     (SETF (GET ',(CAR ARGS) 'FNCELL) '(MACRO ,@(CDR ARGS)))
					     ;; Not defined yet while this file is loaded
					     (AND (FBOUNDP 'RECORD-DEFINITION)
						  (FUNCALL 'RECORD-DEFINITION '(DEFMACRO ,@ARGS)))
					     ',(CAR ARGS))))
				  (LET ((FUN (GET 'DEFMACRO 'FNCELL)))
				    (EVAL `(COMMON-LISP:DEFMACRO DEFMACRO ,@(CDR FUN))))
				  ))

(MAPC #'EVAL *PACKAGE-SPECIAL*)

;; The source of a function is kept on its property list under FNCELL.
;; That of a function named (SETF name) is kept on the property list of name
;; under SETF-FNCELL, and the edit saved by EDITF under SETF-EDIT-SAVE.
(DEFMACRO DEFUN (&REST ARGS)
  `(PROGN
     ;; Without comments
     (COMMON-LISP:DEFUN ,@(COND ((FBOUNDP 'CODE-OF)
				 (FUNCALL (SYMBOL-FUNCTION 'CODE-OF) ARGS))
				(T ARGS)))
     (SETF ,(COND ((CONSP (CAR ARGS))
		   `(GET ',(CADAR ARGS) 'SETF-FNCELL))
		  (T `(GET ',(CAR ARGS) 'FNCELL)))
	   '(LAMBDA ,@(CDR ARGS)))
     ;; Not defined yet while this file is loaded
     (AND (FBOUNDP 'RECORD-DEFINITION)
	  (FUNCALL 'RECORD-DEFINITION '(DEFUN ,@ARGS)))
     ',(CAR ARGS)))

;; NIL while something is processed whose source has lists that only look like
;; comments.  See COMMENTP.
(DEFVAR *COMMENTS* T)

(DEFUN IS-FUNCTION (SYMBOL)
   (AND (FBOUNDP SYMBOL)
            (NOT (MACRO-FUNCTION SYMBOL))
            (NOT (SPECIAL-OPERATOR-P SYMBOL))))

(DEFUN IS-MACRO (SYMBOL)
   (AND (FBOUNDP SYMBOL)
            (MACRO-FUNCTION SYMBOL)
            (NOT (SPECIAL-OPERATOR-P SYMBOL))))

;; Return the text to write to a file for the form X, or NIL if it can't
;; be read back.  CIRCLE is for data that may be circular.
(DEFUN FORM-TEXT (X CIRCLE)
  (LET ((*PRINT-CIRCLE* CIRCLE)
	(*PRINT-LENGTH* NIL)
	(*PRINT-LEVEL* NIL)
	(*PRINT-LINES* NIL)
	(*PRINT-ARRAY* T)
	(*PRINT-GENSYM* T)
	(*PRINT-BASE* 10)
	(*PRINT-RADIX* NIL))
    (FLET ((TRY (READABLY)
	     (HANDLER-CASE
		 (LET* ((*PRINT-READABLY* READABLY)
			(TEXT (LET ((*PRINT-PRETTY* NIL))
				(PRIN1-TO-STRING X))))
		   (READ-FROM-STRING TEXT)
		   ;; CCL can't pretty print circular lists
		   (COND ((AND CIRCLE (SEARCH "#1=" TEXT))
			  (FORMAT NIL "~%~A~%" TEXT))
			 (T (WITH-OUTPUT-TO-STRING (S)
			      (PPRINT X S)
			      (TERPRI S)))))
	       (ERROR () NIL))))
      ;; *PRINT-READABLY* allows more, but some Lisps then write all
      ;; symbols in a form that is hard to read
      (OR (TRY NIL)
	  (TRY T)))))

;; Return the form that defines the function or macro SYM, or NIL if its
;; source is not known.  KIND is LAMBDA or MACRO, or SETF for the function
;; (SETF SYM).
(DEFUN SOURCE-FORM (SYM KIND)
  (LET ((SOURCE (GET SYM (COND ((EQ KIND 'SETF) 'SETF-FNCELL)
			       (T 'FNCELL)))))
    (AND (CONSP SOURCE)
	 (EQ (CAR SOURCE) (COND ((EQ KIND 'MACRO) 'MACRO)
				(T 'LAMBDA)))
	 (CONS (COND ((EQ KIND 'MACRO) 'DEFMACRO)
		     (T 'DEFUN))
	       (CONS (COND ((EQ KIND 'SETF) (LIST 'SETF SYM))
			   (T SYM))
		     (CDR SOURCE))))))

;; Return the forms that define SYM as M did, for an atom and for a list.
(DEFUN COMMAND-FORMS (SYM)
  (LET ((A (GET SYM 'DEEDITA))		; (QUOTE commands)
	(L (GET SYM 'DEEDITL)))		; (parameters . commands)
    (APPEND (AND A
		 (LIST `(EDDEFINE '(,SYM ,@(CADR A)))))
	    (AND L
		 (LIST `(EDDEFINE '((,SYM) ,@L)))))))

;; Return the tail of L that starts with its N'th element (from 1), or
;; NIL if there is no such element.  L may be an atom.
(DEFUN INTH (L N)
  (COND ((< N 1)
	 NIL)
	(T (DO ((L L (CDR L))
		(N N (1- N)))
	       ((OR (ATOM L)
		    (EQL N 1))
		(AND (CONSP L)
		     L))))))

(DEFMACRO NLISTP (X)
  `(NOT (CONSP ,X)))

(DEFMACRO COM-READ (CMD)
  `(PROG (RET)
     (COND ((NULL ,CMD)
	    (PRINC "EDIT> " *QUERY-IO*)
	    (FINISH-OUTPUT *QUERY-IO*)
	    (SETQ TRAP 'READ)
	    (SETQ RET (READ *QUERY-IO*))
	    (SETQ TRAP T)
	    (RETURN RET))
	   (T (SETQ RET (CAR ,CMD))
	      (SETQ ,CMD (CDR ,CMD))
	      (RETURN RET)))))

;; Report an error: undo what the command did and go on with the next one.
;; If the editor was given a list of commands, the rest are ignored.
(DEFMACRO EDMSG (TEXT)
  `(PROGN
     (SETQ MSG ,TEXT)
     (GO FAIL)))

;; Finish the current command by executing the list of commands COMS.
(DEFMACRO SUBCOMS (COMS &OPTIONAL MODE)
  `(PROGN
     (MULTIPLE-VALUE-SETQ (STATUS NEW MSG)
       (EDRUN ,COMS (CONS CTLS CELLS) ,MODE))
     (GO SUBDONE)))

;; Finish the current command by a big jump to the chain FORM.
(DEFMACRO EDJUMP (FORM)
  `(PROGN
     (SETQ NEW ,FORM)
     (EDLEAVE CHAIN)
     (GO SETCHAIN)))

;; The edit chain is held in two parallel lists, innermost link first.
;; CTLS holds the expressions; CL is always its CAR.  CELLS holds, for
;; each link, the cons cell of the next higher expression where the link
;; was found, so that repeated and NIL elements are never ambiguous:
;;     element:    the cell whose CAR is the expression
;;     tail:       the expression itself
;;     top level:  NIL
;; Neither list is ever modified destructively since MARK saves them.

;; A pair (ctls . cells) is called a chain below.

;; True if the current expression is a tail of the next higher expression.
(DEFMACRO EDTAILP ()
  '(AND (CONSP CL)
	(EQ CL (CAR CELLS))))

;; SAVE puts (what was edited . state) on the property list, under EDIT-SAVE
;; for a function, VALUE-EDIT-SAVE for a variable and PLIST-EDIT-SAVE for a
;; property list.  For the state, see EDITS.

;; These are used before they are defined; some call each other.  Without this
;; some Lisps print a warning for each use.
(DECLAIM (FTYPE FUNCTION
		CODE-OF EDCOPY EDITS EDRUN EDRUN1 EDITL1 EDLEAVE EDLOCATE-NEXT EDNTH EDSAMECHAIN
		LITERALP))

;; How deeply commands are nested.  0 outside of the editor.
(DEFVAR *EDDEPTH* 0)

;; SBCL reads a comma in a backquoted expression as an object that is not a
;; list, so commands could not look inside.  While an expression is edited,
;; ,X is the list (UNQUOTE X), ,@X is (SPLICE X) and ,.X is (NSPLICE X), as they
;; always are in CLISP.  EDIN makes a copy of X with such lists, and EDOUT turns
;; them back into commas.  In other Lisps there is nothing to convert.

;; If X is a comma object, return the list for it, else NIL.
(DEFUN COMMA-TO-LIST (X)
  #+:sbcl (AND (SB-INT:COMMA-P X)
	       (LIST (CASE (SB-INT:COMMA-KIND X)
		       (0 'UNQUOTE)
		       (1 'NSPLICE)
		       (OTHERWISE 'SPLICE))
		     (SB-INT:COMMA-EXPR X)))
  #-:sbcl (PROGN X NIL))

;; If X is such a list, return the comma object for it, else NIL.
(DEFUN LIST-TO-COMMA (X)
  #+:sbcl (AND (CONSP X)
	       (MEMBER (CAR X) '(UNQUOTE NSPLICE SPLICE))
	       (CONSP (CDR X))
	       (NULL (CDDR X))
	       (SB-INT:UNQUOTE (CADR X) (CASE (CAR X)
					  (UNQUOTE 0)
					  (NSPLICE 1)
					  (OTHERWISE 2))))
  #-:sbcl (PROGN X NIL))

;; Copy X, with everything in it, including the ends of lists, replaced by
;; what the function CONVERT returns for it, unless that is NIL.
(DEFUN EDCONVERT (X CONVERT)
  (LET* ((HEAD (LIST NIL))
	 (LAST HEAD)
	 NEW)
    (DO ()
	(NIL)
      (COND ((SETQ NEW (FUNCALL CONVERT X))
	     (RPLACD LAST NEW)
	     (RETURN (CDR HEAD)))
	    ((NLISTP X)
	     (RPLACD LAST X)
	     (RETURN (CDR HEAD))))
      (RPLACD LAST (LIST (EDCONVERT (CAR X) CONVERT)))
      (SETQ LAST (CDR LAST))
      (SETQ X (CDR X)))))

(DEFUN EDIN (X)
  (EDCONVERT X #'(LAMBDA (X)
		   (LET ((L (COMMA-TO-LIST X)))
		     (AND L
			  (LIST (CAR L) (EDIN (CADR L))))))))

;; True if there is a list in X that stands for a comma
(DEFUN EDCOMMAS (X)
  (DO ((X X (CDR X)))
      ((NLISTP X) NIL)
    (AND (OR (LIST-TO-COMMA X)
	     (EDCOMMAS (CAR X)))
	 (RETURN T))))

;; Returns X itself if there is nothing to convert.
(DEFUN EDOUT (X)
  (COND ((EDCOMMAS X)
	 (EDCONVERT X #'(LAMBDA (X)
			  (AND (LIST-TO-COMMA X)
			       (LIST-TO-COMMA (LIST (CAR X) (EDOUT (CADR X))))))))
	(T X)))

;; Same as EDIN and EDOUT, but change the list X itself.  EDIN-PLACE returns true
;; if there were any commas.
(DEFUN EDIN-PLACE (X)
  (LET ((FOUND NIL))
    (DO ()
	((NLISTP X) FOUND)
      (COND ((COMMA-TO-LIST (CAR X))
	     (RPLACA X (COMMA-TO-LIST (CAR X)))
	     (SETQ FOUND T)))
      (COND ((COMMA-TO-LIST (CDR X))
	     (RPLACD X (COMMA-TO-LIST (CDR X)))
	     (SETQ FOUND T)))
      (AND (EDIN-PLACE (CAR X))
	   (SETQ FOUND T))
      (SETQ X (CDR X)))))

(DEFUN EDOUT-PLACE (X)
  (DO ()
      ((NLISTP X))
    (EDOUT-PLACE (CAR X))
    (COND ((LIST-TO-COMMA (CAR X))
	   (RPLACA X (LIST-TO-COMMA (CAR X)))))
    (COND ((LIST-TO-COMMA (CDR X))
	   (EDOUT-PLACE (CDDR X))
	   (RPLACD X (LIST-TO-COMMA (CDR X)))))
    (SETQ X (CDR X))))

;; Call FUNCTION, which changes the list X in place, while commas in X are
;; lists.  An expression that is being edited must be left that way.
(DEFUN WITH-COMMAS-AS-LISTS (X FUNCTION)
  (LET ((BACK (OR (EDIN-PLACE X)
		  (EQL *EDDEPTH* 0))))
    (UNWIND-PROTECT (FUNCALL FUNCTION)
      (AND BACK
	   (EDOUT-PLACE X)))))

;; OK also keeps the state, but only of the last *EDMAXRECENT* things that were
;; edited: (((property . symbol) . state) ...), latest first.  Property is the
;; one that SAVE would use.
(DEFVAR *EDRECENT* NIL)
(DEFVAR *EDMAXRECENT* 30)

;; Keep STATE after OK.  The next edit starts at the top level, / goes to where
;; this one ended, and UNDO and the marks are as they are now.
(DEFUN EDREMEMBER (SYM PROPERTY STATE)
  (LET ((KEY (CONS PROPERTY SYM))
	;; A copy, because the program may change the value of a variable
	(STATE (EDCOPY STATE)))
    (DESTRUCTURING-BIND (S CHAIN MARKS UNFIND PRINTED UNDO) STATE
      (DECLARE (IGNORE PRINTED))
      (SETQ STATE (LIST S
			(CONS (LIST S) (LIST NIL))
			MARKS
			(COND ((CDAR CHAIN) CHAIN)
			      (T UNFIND))
			NIL
			UNDO)))
    (SETQ *EDRECENT* (CONS (CONS KEY STATE)
			   (REMOVE KEY *EDRECENT* :KEY #'CAR :TEST #'EQUAL)))
    (AND (> (LENGTH *EDRECENT*) *EDMAXRECENT*)
	 (SETQ *EDRECENT* (SUBSEQ *EDRECENT* 0 *EDMAXRECENT*)))))

;; Return the state that was kept by OK, if the result of that edit is still the
;; same as NOW, or NIL.
(DEFUN EDRECALL (SYM PROPERTY NOW)
  (LET ((STATE (CDR (ASSOC (CONS PROPERTY SYM) *EDRECENT* :TEST #'EQUAL))))
    (AND (EQUAL (CAR STATE) (EDIN NOW))
	 STATE)))

;; Return the state to continue with, or NIL.  It is the one saved on SYM under
;; PROPERTY, or else the one kept by OK.  It is only used if what is to be
;; edited is still the same.
(DEFUN EDSAVED (SYM PROPERTY NOW MSG &OPTIONAL (SAVED (GET SYM PROPERTY)))
  (COND ((NULL SAVED)
	 (EDRECALL SYM PROPERTY NOW))
	((EQUAL (EDIN (CAR SAVED)) (EDIN NOW))
	 (CDR SAVED))
	(T (PRINC MSG *QUERY-IO*)
	   (PRINC " - SAVED EDIT IGNORED" *QUERY-IO*)
	   (TERPRI *QUERY-IO*)
	   (EDRECALL SYM PROPERTY NOW))))

;; See EDITS
(DEFVAR *EDSTATE-BOX* NIL)

;; Call EDITS, continuing the edit with the state SAVED if there is one.
;; The third value is the state at the end.
(DEFUN EDSESSION (S SAVED COMMANDS)
  (LET ((BOX (LIST SAVED)))
    (MULTIPLE-VALUE-BIND (RESULT EXIT-TYPE)
	(LET ((*EDSTATE-BOX* BOX))
	  (APPLY #'EDITS S COMMANDS))
      (VALUES RESULT EXIT-TYPE (CAR BOX)))))

(DEFMACRO EDITF (FN &REST L)
  `(EDITF1 ',FN (LIST ,@L)))

;; Where the function FN is kept: returns the symbol, and the names of the
;; properties for its source and for the edit that was saved.
(DEFUN FUNCTION-PLACE (FN)
  (COND ((CONSP FN)			; (SETF name)
	 (VALUES (CADR FN) 'SETF-FNCELL 'SETF-EDIT-SAVE))
	(T (VALUES FN 'FNCELL 'EDIT-SAVE))))

(DEFUN EDITF1 (FN COMMANDS)
  (MULTIPLE-VALUE-BIND (SYM FNCELL EDIT-SAVE)
      (FUNCTION-PLACE FN)
    (PROG ((VF (GET SYM FNCELL))
	   (*COMMENTS* (NOT (LITERALP 'FUNCTION FN)))
	   RESULT EXIT-TYPE STATE)
       (COND ((NULL VF)
	      (PRINC "FUNCTION NOT DEFINED" *QUERY-IO*)
	      (TERPRI *QUERY-IO*)
	      (RETURN FN)))
       (MULTIPLE-VALUE-SETQ (RESULT EXIT-TYPE STATE)
	 (EDSESSION VF
		    (EDSAVED SYM EDIT-SAVE VF "FUNCTION WAS REDEFINED")
		    COMMANDS))
       ;; Don't store something that can't be a definition
       (COND ((AND (EQ EXIT-TYPE 'OK)
		   (NOT (EQ (CAR RESULT) (CAR VF))))
	      (PRINC "NOT A DEFINITION - EDIT SAVED, FUNCTION NOT CHANGED" *QUERY-IO*)
	      (TERPRI *QUERY-IO*)
	      (SETQ EXIT-TYPE 'SAVE)))
       (CASE EXIT-TYPE
	 (OK (REMPROP SYM EDIT-SAVE)
	     (EDREMEMBER SYM EDIT-SAVE STATE)
	     (SETF (GET SYM FNCELL) RESULT)
	     (CASE (CAR RESULT)
	       ;; Use DEFUN so that the body is in a block named FN
	       (LAMBDA
		(EVAL (CONS 'DEFUN (CONS FN (CDR RESULT))))
		(COMPILE FN))
	       (MACRO
		(EVAL (CONS 'DEFMACRO (CONS FN (CDR RESULT)))))))
	 (SAVE (SETF (GET SYM EDIT-SAVE) (CONS VF STATE))))
       (RETURN FN))))

;; Edit each of a list of functions with the same commands.
(DEFMACRO EDITFNS (FNS &REST L)
  `(EDITFNS1 ,FNS (LIST ,@L)))

(DEFUN EDITFNS1 (FNS COMMANDS)
  (DOLIST (FN (COND ((LISTP FNS) FNS)
		    (T (LIST FNS))))
    (PRIN1 FN *QUERY-IO*)
    (TERPRI *QUERY-IO*)
    ;; An error in one of them must not keep the others from being edited
    (HANDLER-CASE (EDITF1 FN COMMANDS)
      (ERROR (C)
	(PRINC "ERROR: " *QUERY-IO*)
	(PRINC C *QUERY-IO*)
	(TERPRI *QUERY-IO*)))))

;; The property list of SYM without the edit of it that was saved
(DEFUN EDPLIST (SYM)
  (LET ((PLIST (COPY-LIST (SYMBOL-PLIST SYM))))
    (REMF PLIST 'PLIST-EDIT-SAVE)
    PLIST))

(DEFMACRO EDITP (A &REST L)
  `(PROG ((OLD (EDPLIST ',A))
	  VAL EXIT-TYPE STATE)
      (MULTIPLE-VALUE-SETQ (VAL EXIT-TYPE STATE)
	(EDSESSION OLD
		   (EDSAVED ',A 'PLIST-EDIT-SAVE OLD "PROPERTY LIST HAS CHANGED")
		   (LIST ,@L)))
      (CASE EXIT-TYPE
	(OK (EDREMEMBER ',A 'PLIST-EDIT-SAVE STATE)
	    (SETF (SYMBOL-PLIST ',A) VAL))
	(SAVE (SETF (GET ',A 'PLIST-EDIT-SAVE)
		    (CONS (COPY-TREE OLD) STATE))))
      (RETURN ',A)))

(DEFMACRO EDITV (A &REST L)
  `(PROG (VAL EXIT-TYPE STATE)
      (MULTIPLE-VALUE-SETQ (VAL EXIT-TYPE STATE)
	(EDSESSION ,A
		   (EDSAVED ',A 'VALUE-EDIT-SAVE ,A "VALUE HAS CHANGED")
		   (LIST ,@L)))
      (CASE EXIT-TYPE
	(OK (REMPROP ',A 'VALUE-EDIT-SAVE)
	    (EDREMEMBER ',A 'VALUE-EDIT-SAVE STATE)
	    (OR (EQUAL ,A VAL)
		(RECORD-VALUE ',A VAL))
	    (SETQ ,A VAL))
	(SAVE (SETF (GET ',A 'VALUE-EDIT-SAVE)
		    (CONS (COPY-TREE ,A) STATE))))
      (RETURN ',A)))

;; Like LENGTH and MEMBER but also for lists that end in a dotted pair.
(DEFUN EDLENGTH (L)
  (DO ((L L (CDR L))
       (N 0 (1+ N)))
      ((NLISTP L) N)))

(DEFUN EDMEMB (X L)
  (DO ((L L (CDR L)))
      ((NLISTP L) NIL)
    (AND (EQL X (CAR L))
	 (RETURN L))))

;; True if the atom X occurs anywhere in L
(DEFUN EDOCCURS (X L)
  (COND ((NLISTP L)
	 (EQL X L))
	(T (OR (EDOCCURS X (CAR L))
	       (EDOCCURS X (CDR L))))))

;; Return the cell of PARENT that holds the element X.  CELL is the
;; recorded one.  It is only wrong if PARENT was changed after the edit
;; chain was saved by MARK, in which case we have to search for X.
(DEFUN EDCELL (X CELL PARENT)
  (COND ((AND (CONSP CELL)
	      (EQL X (CAR CELL))
	      (TAILP CELL PARENT))
	 CELL)
	(T (EDMEMB X PARENT))))

;; Patterns used by F and R:
;;     &                 matches anything
;;     --                as an element of a list, matches any number of elements
;;     (*ANY* p1 ...)    matches what any of the patterns matches
;;     a symbol with $   each $ matches any number of characters in the name
;;                       of a symbol or in a string.  $ alone is not special.
;;     a list            matches a list whose elements match
;;     anything else     matches what is EQUAL

(DEFUN EDNAMEP (X NAME)
  (AND (SYMBOLP X)
       (EQUAL (SYMBOL-NAME X) NAME)))

(DEFUN EDWILDP (X)
  (AND (SYMBOLP X)
       (FIND #\$ (SYMBOL-NAME X))
       (NOT (EDNAMEP X "$"))))

;; Match the strings PAT and STR.  Returns NIL or (T . list of the strings
;; that the $'s matched).
(DEFUN EDWILD (PAT STR)
  (LET ((I (POSITION #\$ PAT)))
    (COND ((NULL I)
	   (AND (STRING= PAT STR)
		(LIST T)))
	  ((AND (<= I (LENGTH STR))
		(STRING= PAT STR :END1 I :END2 I))
	   (DO ((J I (1+ J))
		(REST NIL))
	       ((> J (LENGTH STR)) NIL)
	     (AND (SETQ REST (EDWILD (SUBSEQ PAT (1+ I))
				     (SUBSEQ STR J)))
		  (RETURN (CONS T (CONS (SUBSEQ STR I J)
					(CDR REST))))))))))

;; Match the symbol with $ PAT against any expression.  Returns like EDWILD.
(DEFUN EDWILDMATCH (PAT X)
  (AND X
       (OR (SYMBOLP X)
	   (STRINGP X))
       (EDWILD (SYMBOL-NAME PAT) (STRING X))))

;; SHOW is a function to call with everything that a symbol with $ matched
(DEFUN EDMATCH (PAT X &OPTIONAL SHOW)
  (COND ((EDWILDP PAT)
	 (AND (EDWILDMATCH PAT X)
	      (PROGN (AND SHOW (FUNCALL SHOW X))
		     T)))
	((NLISTP PAT)
	 (OR (EQUAL PAT X)
	     (EDNAMEP PAT "&")))
	((EDNAMEP (CAR PAT) "*ANY*")
	 (SOME #'(LAMBDA (P) (EDMATCH P X SHOW))
	       (CDR PAT)))
	((EDNAMEP (CAR PAT) "--")
	 (OR (NULL (CDR PAT))
	     (DO ((X X (CDR X)))
		 ((NLISTP X)
		  (EDMATCH (CDR PAT) X SHOW))
	       (AND (EDMATCH (CDR PAT) X SHOW)
		    (RETURN T)))))
	(T (AND (CONSP X)
		(EDMATCH (CAR PAT) (CAR X) SHOW)
		(EDMATCH (CDR PAT) (CDR X) SHOW)))))

;; Tell the user what was matched
(DEFUN EDSHOW (X)
  (PRINC "=" *QUERY-IO*)
  (PRIN1 X *QUERY-IO*)
  (TERPRI *QUERY-IO*))

;; The find functions return (ctls . cells) for the expression found, or NIL.
(DEFUN EDFIND1ST2 (A S TRC CELLS)
  (PROG (RES)
   LOOP (COND ((NLISTP S)
	       (RETURN))
	      ((EDMATCH A (CAR S))
	       (RETURN (CONS (CONS (CAR S) TRC)
			     (CONS S CELLS))))
	      ((SETQ RES
		     (EDFIND1ST2 A
				 (CAR S)
				 (CONS (CAR S) TRC)
				 (CONS S CELLS)))
	       (RETURN RES))
	      (T (SETQ S (CDR S))
		 (GO LOOP)))))

;; Unless ANYWHERE, first look at the elements of S, then inside of them.
(DEFUN EDFIND1ST (A S TRC CELLS &OPTIONAL ANYWHERE)
  (PROG (TEMP CELL)
     (COND ((NLISTP S))		; nothing inside, just look after it
	   ((AND (NOT ANYWHERE)
		(SETQ TEMP (EDMEMB A (CDR S))))
	    (RETURN (CONS (CONS TEMP TRC)
			  (CONS TEMP CELLS))))
	   ((SETQ TEMP
		  (EDFIND1ST2 A
			      ;; Finding an atom there would not move
			      (COND ((AND (NLISTP (CAR S))
					  (EDMATCH A (CAR S)))
				     (CDR S))
				    (T S))
			      TRC
			      CELLS))
	    (RETURN TEMP)))
     LOOP
     (SETQ S (CAR TRC))
     (SETQ CELL (CAR CELLS))
     (SETQ TRC (CDR TRC))
     (SETQ CELLS (CDR CELLS))
     (COND ((NULL TRC)
	    (RETURN))
	   ;; Nothing follows a tail in the next higher expression
	   ((AND (CONSP S)
		 (EQ S CELL))
	    (GO LOOP))
	   ((SETQ TEMP
		  (EDFIND1ST2 A
			      (CDR (EDCELL S CELL (CAR TRC)))
			      TRC
			      CELLS))
	    (RETURN TEMP))
	   (T (GO LOOP)))))

;; An error found by a function that is called by a command.
(DEFINE-CONDITION EDITOR-ERROR (ERROR)
  ((MSG :INITARG :MSG :READER EDITOR-ERROR-MSG))
  (:REPORT (LAMBDA (C S)
	     (PRINC (EDITOR-ERROR-MSG C) S))))

(DEFUN EDFAIL (MSG)
  (ERROR 'EDITOR-ERROR :MSG MSG))

;; True if the current expression of CHAIN is a tail.
(DEFUN EDTAILCHAIN (CHAIN)
  (AND (CONSP (CAAR CHAIN))
       (EQ (CAAR CHAIN) (CADR CHAIN))))

;; The cell of the current expression of CHAIN, or of its first element if it
;; is a tail.  NIL at the top level.
(DEFUN EDCHAINCELL (CHAIN)
  (COND ((NULL (CDAR CHAIN))
	 NIL)
	((EDTAILCHAIN CHAIN)
	 (CAAR CHAIN))
	(T (EDCELL (CAAR CHAIN) (CADR CHAIN) (CADAR CHAIN)))))

;; Go up from CHAIN to the list around it, not to a tail.
(DEFUN EDLIST-ABOVE (CHAIN)
  (DO ((NEW (CONS (CDAR CHAIN) (CDDR CHAIN))
	    (CONS (CDAR NEW) (CDDR NEW))))
      ((OR (NULL (CDAR NEW))
	   (NOT (EDTAILCHAIN NEW)))
       NEW)))

;; Return the chain for the N'th expression after the current one in the
;; list that contains it.  N may be negative.
(DEFUN EDSTEP (N CHAIN)
  (LET ((CELL (EDCHAINCELL CHAIN))
	(CTLS (CDAR CHAIN))
	(CELLS (CDDR CHAIN)))
    (DO ()
	((NOT (EDTAILCHAIN (CONS CTLS CELLS))))
      (SETQ CTLS (CDR CTLS))
      (SETQ CELLS (CDR CELLS)))
    (SETQ CELL (AND CELL
		    (INTH (CAR CTLS)
			  (+ 1 N (- (EDLENGTH (CAR CTLS))
				    (EDLENGTH CELL))))))
    (COND (CELL
	   (CONS (CONS (CAR CELL) CTLS)
		 (CONS CELL CELLS)))
	  ((< N 0)
	   (EDFAIL "NO PREVIOUS EXPRESSION"))
	  (T (EDFAIL "NO NEXT EXPRESSION")))))

(DEFUN EDITPR (X PP DEPTH TAIL)
  ;; If DEPTH is NIL, print everything
  (LET ((*PRINT-LEVEL* DEPTH)
	(*PRINT-LENGTH* (AND DEPTH *PRINT-LENGTH*))
	(*PRINT-LINES* (AND DEPTH *PRINT-LINES*))
	(*PRINT-PRETTY* PP))
    (COND (TAIL
	   (PRINC "--- " *QUERY-IO*)
	   (DO ((X X (CDR X)))
	       ((NLISTP X)
		(COND (X (PRINC ". " *QUERY-IO*)
			 (PRIN1 X *QUERY-IO*)
			 (PRINC " " *QUERY-IO*))))
	     (COND (PP (PRIN1 (EDOUT (CAR X)) *QUERY-IO*)
		       (PRINC "    " *QUERY-IO*))
		   (T (PRIN1 (EDOUT (CAR X)) *QUERY-IO*)
		      (PRINC " " *QUERY-IO*))))
	   (PRINC ")" *QUERY-IO*)
	   (TERPRI *QUERY-IO*))
	  (T (COND (PP (PRIN1 (EDOUT X) *QUERY-IO*)
		       (TERPRI *QUERY-IO*))
		   (T (PRIN1 (EDOUT X) *QUERY-IO*)
		      (TERPRI *QUERY-IO*)))))))

;; All changes to the expression being edited are made by the following
;; functions.  They save the old contents of the cell on *EDLOG* so that
;; the change can be undone.  Cells always keep their identity, so undoing
;; a change also makes edit chains from before the change valid again.

;; Changes made by the current command, latest first: ((cell car . cdr) ...)
(DEFVAR *EDLOG* NIL)

;; Commands that can be undone, latest first: ((name chain . log) ...),
;; where chain is the edit chain from before the command.  An element that is
;; the atom BLOCK stops UNDO.
(DEFVAR *EDUNDO* NIL)

;; Add a BLOCK to the list UNDO, if there is anything to protect.
(DEFUN EDBLOCK (UNDO)
  (COND ((OR (NULL UNDO)
	     (EQ (CAR UNDO) 'BLOCK))
	 UNDO)
	(T (CONS 'BLOCK UNDO))))

;; The command NAME, given at CHAIN, is finished: remember its changes.
(DEFUN EDFINISH (NAME CHAIN)
  (AND *EDLOG*
       (SETQ *EDUNDO* (CONS (CONS NAME (CONS CHAIN *EDLOG*))
			    *EDUNDO*)))
  (SETQ *EDLOG* NIL))

;; The place that / goes back to: the chain before the last big jump.
(DEFVAR *EDUNFIND* NIL)

;; The chains at the last two different places where something was printed
(DEFVAR *EDPRINTED* NIL)

;; The places saved by MARK in this edit session: ((name . chain) ...)
(DEFVAR *EDMARKS* NIL)

(DEFUN EDSMASH (X A B)
  (SETQ *EDLOG* (CONS (CONS X (CONS (CAR X) (CDR X)))
		      *EDLOG*))
  (RPLACA X A)
  (RPLACD X B))

(DEFUN EDRPLACA (X A)
  (EDSMASH X A (CDR X)))

(DEFUN EDRPLACD (X B)
  (EDSMASH X (CAR X) B))

(DEFUN EDNCONC (X Y)
  (COND ((NLISTP X)
	 Y)
	(T (EDRPLACD (LAST X) Y)
	   X)))

;; Undo the changes in LOG back to the point where it was END
(DEFUN EDRESTORE (LOG END)
  (DO ((LOG LOG (CDR LOG)))
      ((EQ LOG END))
    (RPLACA (CAAR LOG) (CADAR LOG))
    (RPLACD (CAAR LOG) (CDDAR LOG))))

;; Undo the last command.  Returns the edit chain from before it.
(DEFUN EDUNDO1 ()
  (LET ((ENTRY (CAR *EDUNDO*)))
    (SETQ *EDUNDO* (CDR *EDUNDO*))
    (EDRESTORE (CDDR ENTRY) NIL)
    (PRINC (CAR ENTRY) *QUERY-IO*)
    (PRINC " UNDONE" *QUERY-IO*)
    (TERPRI *QUERY-IO*)
    (CADR ENTRY)))

;; Return what is to replace X, which matched the pattern OLD.  If OLD is a
;; symbol with $, the $'s in NEW stand for what those in OLD matched.
;; Otherwise $ stands for X.
(DEFUN EDREPLACEMENT (NEW OLD X)
  (LET ((WILD (EDWILDP OLD))
	(MATCHED (AND (EDWILDP OLD)
		      (CDR (EDWILDMATCH OLD X))))
	RESULT)
    (LABELS ((FILL-IN (Y)
	       (COND ((CONSP Y)
		      (CONS (FILL-IN (CAR Y))
			    (FILL-IN (CDR Y))))
		     ((AND WILD
			   (OR (EDWILDP Y)
			       (EDNAMEP Y "$")))
		      (FILL-NAME (SYMBOL-NAME Y)))
		     ((EDNAMEP Y "$")
		      (COPY-TREE X))
		     (T Y)))
	     (FILL-NAME (NAME)
	       (LET* ((M MATCHED)
		      (NAME (WITH-OUTPUT-TO-STRING (S)
			      (MAP NIL
				   #'(LAMBDA (CH)
				       (COND ((EQL CH #\$)
					      (AND M (WRITE-STRING (CAR M) S))
					      (SETQ M (CDR M)))
					     (T (WRITE-CHAR CH S))))
				   NAME))))
		 (COND ((STRINGP X)
			NAME)
		       ;; Nothing can be added to the package COMMON-LISP
		       ((MEMBER (SYMBOL-PACKAGE X)
				(LIST NIL (FIND-PACKAGE "COMMON-LISP")))
			(VALUES (INTERN NAME)))
		       (T (VALUES (INTERN NAME (SYMBOL-PACKAGE X))))))))
      (SETQ RESULT (FILL-IN NEW))
      (COND (WILD
	     (PRIN1 X *QUERY-IO*)
	     (PRINC "->" *QUERY-IO*)
	     (PRIN1 (EDOUT RESULT) *QUERY-IO*)
	     (TERPRI *QUERY-IO*)))
      RESULT)))

;; Replace what matches OLD by NEW throughout the list S, destructively.  NIL only
;; matches an element, not the end of a list.  Returns true if OLD was found.
(DEFUN EDSUBST (NEW OLD S)
  (DO ((S S (CDR S))
       (FOUND NIL))
      ((NLISTP S) FOUND)
    (COND ((EDMATCH OLD (CAR S))
	   (EDRPLACA S (EDREPLACEMENT NEW OLD (CAR S)))
	   (SETQ FOUND T))
	  ((EDSUBST NEW OLD (CAR S))
	   (SETQ FOUND T)))
    (COND ((AND (CDR S)
		(NLISTP (CDR S))
		(EQUAL OLD (CDR S)))
	   (EDRPLACD S (COPY-TREE NEW))
	   (RETURN T)))))

;; Replace the first expression that matches OLD by NEW.  First look through the
;; current expression of CHAIN, then after it, like F.  NIL if there is none.
(DEFUN EDSUBST1 (NEW OLD CHAIN)
  (LET ((FOUND (OR (EDFIND1ST2 OLD (CAAR CHAIN) (CAR CHAIN) (CDR CHAIN))
		   (EDFIND1ST OLD (CAAR CHAIN) (CAR CHAIN) (CDR CHAIN) T))))
    (COND (FOUND
	   (EDRPLACA (CADR FOUND)
		     (EDREPLACEMENT NEW OLD (CAAR FOUND)))
	   T))))

;; EDSPLICE-OUT removes the cons cell CELL from the list PARENT.
;; Returns T on success, NIL on failure.
(DEFUN EDSPLICE-OUT (CELL PARENT)
  (COND ((NLISTP CELL)
	 NIL)
	((EQ CELL PARENT)
	 (COND ((CONSP (CDR PARENT))
		(EDSMASH PARENT (CADR PARENT) (CDDR PARENT))
		T)
	       (T NIL)))
	(T
	 (DO ((P PARENT (CDR P)))
	     ((NLISTP P) NIL)
	   (COND ((EQ (CDR P) CELL)
		  (EDRPLACD P (CDR CELL))
		  (RETURN T)))))))

;; Editor commands are recognized by name so that they work no matter
;; which package they were read in.  Returns the symbol of this package
;; with the same name as X, or X itself if there is none.
(DEFUN EDCOMNAME (X)
  (OR (AND (SYMBOLP X)
	   (FIND-SYMBOL (SYMBOL-NAME X) "LISPEDIT"))
      X))

;; How deeply commands may be nested.  An endless recursion must end before
;; Lisp runs out of stack.
(DEFPARAMETER *EDMAXDEPTH* 100)

;; True if the user was asked for commands
(DEFVAR *EDINTERACTIVE* NIL)

;; Copy everything that can be reached from X.  Unlike COPY-TREE, what is the
;; same cell in X is the same cell in the copy.
(DEFUN EDCOPY (X)
  (LET ((COPIES (MAKE-HASH-TABLE :TEST #'EQ)))
    (LABELS ((COPY (X)
	       (COND ((NLISTP X)
		      X)
		     ((GETHASH X COPIES))
		     ;; Go along the list in a loop; it may be long
		     (T (LET* ((FIRST (CONS NIL NIL))
			       (LAST FIRST))
			  (SETF (GETHASH X COPIES) FIRST)
			  (DO ()
			      (NIL)
			    (RPLACA LAST (COPY (CAR X)))
			    (SETQ X (CDR X))
			    (COND ((OR (NLISTP X)
				       (GETHASH X COPIES))
				   (RPLACD LAST (COPY X))
				   (RETURN FIRST)))
			    (RPLACD LAST (CONS NIL NIL))
			    (SETQ LAST (CDR LAST))
			    (SETF (GETHASH X COPIES) LAST)))))))
      (COPY X))))

;; The state of an edit session, which SAVE keeps, is a list of the expression,
;; the edit chain, and the values of *EDMARKS*, *EDUNFIND*, *EDPRINTED* and
;; *EDUNDO*.  If the caller has bound *EDSTATE-BOX* to a list of one element,
;; that is the state to continue with, or NIL, and is replaced by the new one.
(DEFUN EDITS (S-ORIG &REST EDCOM)
  (COND ((NLISTP S-ORIG)
	 (PRINC "NOT EDITABLE" *QUERY-IO*)
	 (TERPRI *QUERY-IO*)
	 (VALUES NIL 'CANT-EDIT))
	(T (LET* ((BOX *EDSTATE-BOX*)
		  (*EDSTATE-BOX* NIL)
		  ;; Use a copy so that STOP has no effect on what was saved
		  (STATE (EDCOPY (CAR BOX)))
		  (S (COND (STATE (CAR STATE))
			   (T (EDIN S-ORIG))))
		  (START (COND (STATE (CADR STATE))
			       (T (CONS (LIST S) (LIST NIL)))))
		  (*EDMARKS* (THIRD STATE))
		  (*EDUNFIND* (FOURTH STATE))
		  (*EDPRINTED* (FIFTH STATE))
		  (*EDUNDO* (EDBLOCK (SIXTH STATE)))
		  (*EDLOG* NIL)
		  (*EDDEPTH* 0)
		  (*EDINTERACTIVE* (NULL EDCOM)))
	     (MULTIPLE-VALUE-BIND (STATUS CHAIN MSG)
		 (EDRUN EDCOM START 'TOP)
	       (AND BOX
		    (RPLACA BOX (LIST S CHAIN *EDMARKS* *EDUNFIND* *EDPRINTED*
				      *EDUNDO*)))
	       (CASE STATUS
		 ((NIL OK) (VALUES (EDOUT S) 'OK))
		 (SAVE (VALUES (EDOUT S) 'SAVE))
		 (STOP (VALUES S-ORIG 'STOP))
		 (OTHERWISE
		  (PRINC MSG *QUERY-IO*)
		  (TERPRI *QUERY-IO*)
		  (VALUES S-ORIG 'STOP))))))))

;; Execute the list of commands COMS starting at CHAIN, and return the new
;; chain.  Signals an error if one of them fails.
(DEFUN EDGO (COMS CHAIN &OPTIONAL MODE)
  (MULTIPLE-VALUE-BIND (STATUS NEW MSG)
      (EDRUN COMS CHAIN MODE)
    (COND ((NULL STATUS)
	   NEW)
	  ((EQ STATUS 'ERROR)
	   (EDFAIL MSG))
	  ;; OK, STOP or SAVE
	  (T (EDFAIL "ILLEGAL COMMAND")))))

;; The search for PAT has found CHAIN, or NIL.  Return the new chain.
(DEFUN EDFOUND (PAT CHAIN)
  (COND ((NULL CHAIN)
	 (EDFAIL "NOT FOUND"))
	(T (EDMATCH PAT (CAAR CHAIN) #'EDSHOW)
	   (COND ((ATOM (CAAR CHAIN))
		  (EDGO '(UP) CHAIN 'BUILTIN))
		 (T CHAIN)))))

;; The first element of CHAIN's current expression that matches PAT
(DEFUN EDFIND-ELEMENT (PAT CHAIN)
  (DO ((L (CAAR CHAIN) (CDR L)))
      ((NLISTP L) NIL)
    (AND (EDMATCH PAT (CAR L))
	 (RETURN (CONS (CONS (CAR L) (CAR CHAIN))
		       (CONS L (CDR CHAIN)))))))

;; The N'th place from CHAIN on that matches PAT.  CHAIN itself counts.
(DEFUN EDFIND-NTH (PAT N CHAIN)
  (LET ((CL (CAAR CHAIN)))
    (COND ((OR (EDMATCH PAT CL)
	       (AND (CONSP CL)
		    (ATOM (CAR CL))
		    (EDMATCH PAT (CAR CL))))
	   (SETQ N (1- N))))
    (DO ()
	((< N 1) CHAIN)
      (SETQ CHAIN (EDFOUND PAT (EDFIND1ST PAT (CAAR CHAIN) (CAR CHAIN) (CDR CHAIN) T)))
      (SETQ N (1- N)))))

;; Search the elements of CHAIN's current expression that are before the cell
;; END backwards, the elements inside of each one before itself.
(DEFUN EDFIND-INSIDE-BACK (PAT END CHAIN)
  (LET ((CELLS NIL))
    (DO ((L (CAAR CHAIN) (CDR L)))
	((OR (NLISTP L)
	     (EQ L END)))
      (SETQ CELLS (CONS L CELLS)))
    (DOLIST (CELL CELLS)
      (LET* ((NEW (CONS (CONS (CAR CELL) (CAR CHAIN))
			(CONS CELL (CDR CHAIN))))
	     (INSIDE (EDFIND-INSIDE-BACK PAT NIL NEW)))
	(COND (INSIDE
	       (RETURN INSIDE))
	      ((EDMATCH PAT (CAR CELL))
	       (RETURN NEW)))))))

;; Search backwards from CHAIN, or from the end if it is the top level.
(DEFUN EDFIND-BACK (PAT CHAIN)
  (COND ((NULL (CDAR CHAIN))
	 (EDFIND-INSIDE-BACK PAT NIL CHAIN))
	(T (DO ((ABOVE NIL)
		(NEW NIL))
	       ((NULL (CDAR CHAIN)) NIL)
	     (SETQ ABOVE (CONS (CDAR CHAIN) (CDDR CHAIN)))
	     (AND (SETQ NEW (EDFIND-INSIDE-BACK PAT (EDCHAINCELL CHAIN) ABOVE))
		  (RETURN NEW))
	     (SETQ CHAIN ABOVE)))))

;; Go up to an expression that matches PAT, or whose first element does if PAT
;; is an atom, and then BELOW steps back down.  Tails are not counted.
(DEFUN EDFIND-ABOVE (PAT BELOW CHAIN)
  (DO ((PASSED (COND ((EDTAILCHAIN CHAIN) NIL)
		     (T (LIST CHAIN)))))
      ((NULL (CDAR CHAIN))
       (EDFAIL "NOT FOUND"))
    (SETQ CHAIN (CONS (CDAR CHAIN) (CDDR CHAIN)))
    (COND ((NOT (EDTAILCHAIN CHAIN))
	   (SETQ PASSED (CONS CHAIN PASSED))
	   (AND (EDMATCH PAT (COND ((CONSP PAT) (CAAR CHAIN))
				   (T (CAAAR CHAIN))))
		(RETURN (OR (NTH BELOW PASSED)
			    (EDFAIL "NOT FOUND"))))))))

;; If this is a list, (x THRU y) at the end of a location puts the cell of the
;; last element there.  If it is NIL, it makes the segment one element.
(DEFVAR *EDSEGMENT-BOX* NIL)

;; Make a list of the elements from the current expression of CHAIN up to the
;; one in the cell END, and go there.
(DEFUN EDGROUP (CHAIN END)
  (LET* ((CELL (EDCHAINCELL CHAIN))
	 (REST (CDR END)))
    (EDRPLACD END NIL)
    (EDSMASH CELL (CONS (CAR CELL) (CDR CELL)) REST)
    (CONS (CONS (CAR CELL) (CDAR CHAIN))
	  (CONS CELL (CDDR CHAIN)))))

;; A copy of the list from the cell FIRST up to the cell END
(DEFUN EDSEGMENT (FIRST END)
  (LDIFF FIRST (CDR END)))

;; True if COMMAND is (x THRU), (x THRU y), (x TO) or (x TO y)
(DEFUN EDSEGMENTP (COMMAND)
  (AND (CONSP COMMAND)
       (CONSP (CDR COMMAND))
       (OR (EDNAMEP (CADR COMMAND) "THRU")
	   (EDNAMEP (CADR COMMAND) "TO"))
       (LISTP (CDDR COMMAND))
       (NULL (CDDDR COMMAND))))

;; Find the segment COMMAND.  Returns the chain of its first element and the
;; cell of the last one.
(DEFUN EDFIND-SEGMENT (COMMAND CHAIN)
  (LET* ((FROM (CAR COMMAND))
	 (TO (CADDR COMMAND))
	 (START (EDLOCATE-NEXT (COND ((CONSP FROM) FROM)
				     (T (LIST FROM)))
			       CHAIN))
	 (CELL (EDCHAINCELL START))
	 END)
    (OR CELL
	(EDFAIL "ON TOP LEVEL"))
    ;; Two numbers count from the same place
    (AND (INTEGERP FROM)
	 (INTEGERP TO)
	 (> FROM 0)
	 (> TO 0)
	 (SETQ TO (- (1+ TO) FROM)))
    (SETQ END (EDNTH (COND ((CDDR COMMAND) TO)
			   (T -1))
		     (CONS (LIST CELL) (LIST NIL))))
    ;; TO does not include the last one
    (COND ((AND (CDDR COMMAND)
		(EDNAMEP (CADR COMMAND) "TO"))
	   (AND (EQ END CELL)
		(EDFAIL "LIST EMPTY"))
	   (SETQ END (DO ((L CELL (CDR L)))
			 ((EQ (CDR L) END) L)))))
    (VALUES START END)))

;; A location specification is a list of commands.  In it, anything that is
;; not a command is searched for as if it were preceded by F.

;; Return the chain for the location SPEC.  NIL or (HERE) is the current one.
;; If it ends with (x THRU y) or (x TO y), the chain is for the first element
;; of the segment and the second value is the cell of the last one.
(DEFUN EDLOCATE (SPEC CHAIN)
  (COND ((OR (NULL SPEC)
	     (AND (NULL (CDR SPEC))
		  (EDNAMEP (CAR SPEC) "HERE")))
	 CHAIN)
	(T (LET* ((BOX (LIST NIL))
		  (NEW (LET ((*EDSEGMENT-BOX* BOX))
			 (EDGO SPEC CHAIN 'LOCATE))))
	     (VALUES NEW (CAR BOX))))))

;; Same, but if a command fails after others have moved, go on searching from
;; there.  Stops at a place where the search has already started.
(DEFUN EDLOCATE-NEXT (SPEC CHAIN)
  (DO ((*EDSEGMENT-BOX* NIL)
       (SEEN NIL (CONS CHAIN SEEN)))
      (NIL)
    (MULTIPLE-VALUE-BIND (STATUS NEW MSG)
	(EDRUN SPEC CHAIN 'LOCATE)
      (COND ((NULL STATUS)
	     (RETURN NEW))
	    ((NOT (EQ STATUS 'ERROR))
	     (EDFAIL "ILLEGAL COMMAND"))
	    ((MEMBER NEW (CONS CHAIN SEEN) :TEST #'EDSAMECHAIN)
	     (EDFAIL MSG)))
      (SETQ CHAIN NEW))))

(DEFUN EDSAMECHAIN (C1 C2)
  (AND (EQL (LENGTH (CAR C1)) (LENGTH (CAR C2)))
       (EVERY #'EQL (CAR C1) (CAR C2))
       (EVERY #'EQ (CDR C1) (CDR C2))))

;; Apply the function LOCATE to SPEC and a chain in which the current
;; expression is the top level, so that it can't be left.
(DEFUN EDWITHIN (LOCATE SPEC CHAIN)
  (LET* ((TOP (CAAR CHAIN))
	 ;; chains that start there are of no use outside
	 (*EDUNFIND* *EDUNFIND*)
	 (*EDPRINTED* *EDPRINTED*))
    (MULTIPLE-VALUE-BIND (NEW END)
	(FUNCALL LOCATE
		 SPEC
		 (CONS (LIST TOP) (LIST NIL)))
      ;; / may have gone anywhere
      (OR (EQ TOP (CAR (LAST (CAR NEW))))
	  (EDFAIL "NOT FOUND"))
      (VALUES (CONS (APPEND (BUTLAST (CAR NEW)) (CAR CHAIN))
		    (APPEND (BUTLAST (CDR NEW)) (CDR CHAIN)))
	      END))))

;; Return the cell of the element of CHAIN's current expression that is given
;; by SPEC: a number, from the end if negative, or a location inside of it.
(DEFUN EDNTH (SPEC CHAIN)
  (LET ((CL (CAAR CHAIN)))
    (COND ((INTEGERP SPEC)
	   (OR (INTH CL (COND ((< SPEC 0) (+ (EDLENGTH CL) 1 SPEC))
			      (T SPEC)))
	       (EDFAIL "LIST EMPTY")))
	  ((NULL SPEC)
	   (EDFAIL "ILLEGAL COMMAND"))
	  (T
	   (DO* ((NEW (EDWITHIN #'EDLOCATE-NEXT
				(COND ((CONSP SPEC) SPEC)
				      (T (LIST SPEC)))
				(CONS (LIST CL) (LIST NIL)))
		      (CONS (CDAR NEW) (CDDR NEW)))
		 (CELL NIL))
	       ((NULL (CDAR NEW))
		;; The location is the list itself, starting with the first
		(OR CELL CL))
	     ;; The last one is that of the element.  Only use a tail if
	     ;; nothing in it was found.
	     (COND ((NOT (EDTAILCHAIN NEW))
		    (SETQ CELL (CADR NEW)))
		   ((NULL CELL)
		    (SETQ CELL (CAAR NEW)))))))))

;; The current expression of CHAIN, or its first element if it is a tail.
(DEFUN EDEXPR (CHAIN)
  (COND ((EDTAILCHAIN CHAIN)
	 (CAAAR CHAIN))
	(T (CAAR CHAIN))))

;; Replace the current expression by the one at SPEC inside of it.
(DEFUN EDEXTRACT (SPEC CHAIN)
  (LET* ((CHAIN (COND ((EDTAILCHAIN CHAIN)
		       (EDGO '(1) CHAIN 'BUILTIN))
		      (T CHAIN)))
	 (EXPRS (MULTIPLE-VALUE-BIND (NEW END)
		    (EDWITHIN #'EDLOCATE SPEC CHAIN)
		  (COND (END
			 (EDSEGMENT (EDCHAINCELL NEW) END))
			(T (LIST (EDEXPR NEW)))))))
    ;; A list becomes the current expression; an atom or segment starts a tail
    (EDGO (CONS (CONS '= EXPRS)
		(AND (CONSP (CAR EXPRS))
		     (NULL (CDR EXPRS))
		     (CDAR CHAIN)
		     '(1)))
	  CHAIN
	  'BUILTIN)))

;; Return the list ES with each * replaced by the elements of EXPRS.  If
;; there is none, they are put at the end.
(DEFUN EDEMBED (ES EXPRS)
  (LABELS ((SPLICE (L)
	     (COND ((NLISTP L)
		    L)
		   ((EQ (CAR L) '*)
		    (APPEND EXPRS (SPLICE (CDR L))))
		   (T (CONS (SPLICE (CAR L))
			    (SPLICE (CDR L)))))))
    (COND ((EDOCCURS '* ES)
	   (SPLICE ES))
	  (T (LIST (APPEND ES EXPRS))))))

;; Return the part of CHAIN that is still right after a change elsewhere.
(DEFUN EDVALID (CHAIN)
  (DO ((CTLS (CDR (REVERSE (CAR CHAIN))) (CDR CTLS))
       (CELLS (CDR (REVERSE (CDR CHAIN))) (CDR CELLS))
       (NEW (CONS (LAST (CAR CHAIN)) (LAST (CDR CHAIN))))
       PARENT CELL)
      ((NULL CTLS) NEW)
    (SETQ PARENT (CAAR NEW))
    (SETQ CELL (COND ((NLISTP PARENT)
		      NIL)
		     ;; a tail
		     ((AND (CONSP (CAR CTLS))
			   (EQ (CAR CTLS) (CAR CELLS)))
		      (AND (NOT (EQ (CAR CTLS) PARENT))
			   (TAILP (CAR CTLS) PARENT)
			   (CAR CTLS)))
		     (T (EDCELL (CAR CTLS) (CAR CELLS) PARENT))))
    (OR CELL
	(RETURN NEW))
    (SETQ NEW (CONS (CONS (CAR CTLS) (CAR NEW))
		    (CONS CELL (CDR NEW))))))

;; Return the tail of L that starts with the first of the keywords KEYS.
(DEFUN EDKEYWORD (KEYS L)
  (OR (MEMBER-IF #'(LAMBDA (X) (MEMBER (EDCOMNAME X) KEYS)) L)
      (EDFAIL "ILLEGAL COMMAND")))

;; Execute COMMAND at the location SPEC.  The edit chain does not change
;; unless SPEC is NIL.  If SPEC is a segment, COMMAND is for a list of it, except
;; that B and A work before the first and after the last element, and in MBD *
;; stands for all of the elements.
(DEFUN EDAT (SPEC COMMAND CHAIN)
  (LET ((NEW (MULTIPLE-VALUE-BIND (START END)
		 (EDLOCATE SPEC CHAIN)
	       (EDGO (LIST (COND ((AND END (EQ (CAR COMMAND) 'MBD))
				  (CONS '= (EDEMBED (CDR COMMAND)
						    (EDSEGMENT (EDCHAINCELL START) END))))
				 (T COMMAND)))
		     (COND ((OR (NULL END)
				(EQ (CAR COMMAND) 'B))
			    START)
			   ((EQ (CAR COMMAND) 'A)
			    (CONS (CONS END (CDAR START))
				  (CONS END (CDDR START))))
			   (T (EDGROUP START END)))
		     'BUILTIN))))
    (COND ((NULL SPEC)
	   NEW)
	  (T (EDLEAVE NEW)
	     (EDVALID CHAIN)))))

;; L is (e1 ... BEFORE . location), or AFTER or FOR
(DEFUN EDINSERT (L CHAIN)
  (LET ((KEY (EDKEYWORD '(BEFORE AFTER FOR) L)))
    (EDAT (CDR KEY)
	  (CONS (CASE (EDCOMNAME (CAR KEY))
		  (BEFORE 'B)
		  (AFTER 'A)
		  (OTHERWISE '=))
		(LDIFF L KEY))
	  CHAIN)))

;; True if CHAIN leads into the element in CELL.
(DEFUN EDINSIDEP (CHAIN CELL)
  (SOME #'(LAMBDA (CL C)
	    (AND (EQ C CELL)
		 (NOT (EQ CL C))))	; a tail that only starts there
	(CDAR CHAIN)
	(CDDR CHAIN)))

;; Exchange the expressions at two locations, each an atom or a list.
(DEFUN EDSWAP (SPEC1 SPEC2 CHAIN)
  (FLET ((LOCATE (SPEC)
	   (COND ((NULL SPEC)
		  (EDFAIL "ILLEGAL COMMAND")))
	   (EDLOCATE-NEXT (COND ((CONSP SPEC) SPEC)
				(T (LIST SPEC)))
			  CHAIN)))
    (LET* ((CHAIN1 (LOCATE SPEC1))
	   (CHAIN2 (LOCATE SPEC2))
	   (CELL1 (EDCHAINCELL CHAIN1))
	   (CELL2 (EDCHAINCELL CHAIN2)))
      (OR (AND CELL1 CELL2)
	  (EDFAIL "ON TOP LEVEL"))
      (AND (OR (EDINSIDEP CHAIN1 CELL2)
	       (EDINSIDEP CHAIN2 CELL1))
	   (EDFAIL "ONE OF THE EXPRESSIONS IS INSIDE THE OTHER"))
      (LET ((X (CAR CELL1)))
	(EDRPLACA CELL1 (CAR CELL2))
	(EDRPLACA CELL2 X))
      (EDVALID CHAIN))))

;; L is (location1 TO com . location2).  Location2 is as of before the move.
(DEFUN EDMOVE (L CHAIN)
  (LET* ((KEY (EDKEYWORD '(TO) L))
	 (FROM-SPEC (LDIFF L KEY))
	 (COM (CADR KEY))
	 (NAME (EDCOMNAME COM)))
    (MULTIPLE-VALUE-BIND (FROM END)
	(EDLOCATE FROM-SPEC CHAIN)
      (LET* ((DEST (EDLOCATE (CDDR KEY) CHAIN))
	     (CELL (EDCHAINCELL FROM))
	     EXPRS NEW)
	(OR (CDR KEY)
	    (EDFAIL "ILLEGAL COMMAND"))
	(OR CELL
	    (EDFAIL "ON TOP LEVEL"))
	(SETQ EXPRS (EDSEGMENT CELL (OR END CELL)))
	;; Is DEST inside of what is moved, or the same place and then not just
	;; next to it?
	(DO ((CTLS (CAR DEST) (CDR CTLS))
	     (CELLS (CDR DEST) (CDR CELLS)))
	    ((NULL CTLS))
	  (AND (CAR CELLS)
	       (TAILP (CAR CELLS) CELL)
	       (NOT (TAILP (CAR CELLS) (CDR (OR END CELL))))
	       (COND ((EQ CTLS (CAR DEST))
		      (OR END
			  (NOT (MEMBER NAME '(BEFORE AFTER A B)))))
		     ;; not if it is a tail
		     (T (NOT (EQ (CAR CTLS) (CAR CELLS)))))
	       (EDFAIL "DESTINATION IS INSIDE EXPRESSION BEING MOVED")))
	(SETQ NEW (CASE NAME
		    (BEFORE (EDGO (LIST (CONS 'B EXPRS)) DEST 'BUILTIN))
		    (AFTER (EDGO (LIST (CONS 'A EXPRS)) DEST 'BUILTIN))
		    (OTHERWISE (EDGO (LIST (CONS COM EXPRS)) DEST))))
	;; A leaves the expression before it current
	(AND (NULL FROM-SPEC)
	     (MEMBER NAME '(AFTER A))
	     (SETQ NEW (EDGO '(NX UP) NEW 'BUILTIN)))
	;; It is already gone if the list that contained it was replaced
	(AND (EQL (LENGTH (CAR FROM))
		  (LENGTH (CAR (EDVALID FROM))))
	     (EDGO '(DELETE)
		   (COND (END (EDGROUP FROM END))
			 (T FROM))
		   'BUILTIN))
	;; Stay here, or go along if it is the current expression that was moved
	(EDLEAVE (COND (FROM-SPEC NEW)
		       (T CHAIN)))
	(EDVALID (COND (FROM-SPEC CHAIN)
		       (T NEW)))))))

;; Definitions of commands by the user are kept on the property lists:
;;     DEEDITA   for an atom: a form that returns the list of commands
;;     DEEDITL   for a list: (parameters . commands)

;; Return the commands for the list command with definition DEF and
;; arguments ARGS.  Missing arguments are NIL.
(DEFUN EDEXPAND (DEF ARGS)
  (COND ((NULL (CAR DEF))
	 (CDR DEF))
	((CONSP (CAR DEF))
	 (SUBLIS (MAPLIST #'(LAMBDA (PARAMETERS)
			      (CONS (CAR PARAMETERS)
				    (NTH (- (LENGTH (CAR DEF))
					    (LENGTH PARAMETERS))
					 ARGS)))
			  (CAR DEF))
		 (CDR DEF)))
	(T (SUBST ARGS (CAR DEF) (CDR DEF)))))

;; Define a command.  L is (name . commands) or ((name) parameters . commands).
;; Without commands, the definition is removed.
(DEFUN EDDEFINE (L)
  (LET* ((LISTP (CONSP (CAR L)))
	 (NAME (COND (LISTP (CAAR L))
		     (T (CAR L)))))
    (OR (AND NAME
	     (SYMBOLP NAME))
	(EDFAIL "ILLEGAL COMMAND"))
    (COND (LISTP
	   (COND ((CDDR L)
		  (SETF (GET NAME 'DEEDITL) (CDR L)))
		 (T (REMPROP NAME 'DEEDITL))))
	  ((CDR L)
	   (SETF (GET NAME 'DEEDITA) (LIST 'QUOTE (CDR L))))
	  (T (REMPROP NAME 'DEEDITA)))))

;; The edit chain during an evaluation by one of the commands
(DEFVAR *EDCHAIN* NIL)

(DEFUN EDEVAL (X CHAIN)
  (LET ((*EDCHAIN* CHAIN))
    (EVAL (EDOUT X))))

;; For use in expressions that are evaluated by commands: the value is what
;; the current expression would be after the commands COMS.  (## in Interlisp)
(DEFMACRO CEXPR (&REST COMS)
  `(CEXPR1 ',COMS))

(DEFUN CEXPR1 (COMS)
  (OR *EDCHAIN*
      (EDFAIL "CEXPR IS ONLY FOR USE IN EDIT COMMANDS"))
  (CAAR (EDGO COMS *EDCHAIN*)))

;; Like EDRUN, but if a command fails, undo all that COMS have changed.
(DEFUN EDTRY (COMS CHAIN MODE)
  (LET ((LOG *EDLOG*))
    (MULTIPLE-VALUE-BIND (STATUS NEW MSG)
	(EDRUN COMS CHAIN MODE)
      (COND ((EQ STATUS 'ERROR)
	     (EDRESTORE *EDLOG* LOG)
	     (SETQ *EDLOG* LOG)))
      (VALUES STATUS NEW MSG))))

;; How often LP may repeat its commands.  NIL is no limit.
(DEFVAR *EDMAXLOOP* 1000)

;; A command jumps away from CHAIN.  ! can always go back to the top level.
(DEFUN EDLEAVE (CHAIN)
  (AND (CDAR CHAIN)
       (SETQ *EDUNFIND* CHAIN)))

(DEFUN EDPRINTED (CHAIN)
  (COND ((OR (NULL *EDPRINTED*)
	     (NOT (EDSAMECHAIN CHAIN (CAR *EDPRINTED*))))
	 (SETQ *EDPRINTED* (LIST CHAIN (CAR *EDPRINTED*))))))

;; Return the chain OLD, as far as it is still right.  CHAIN is the current one.
(DEFUN EDRETURN (OLD CHAIN)
  (OR (AND OLD
	   (EQ (CAR (LAST (CAR OLD)))
	       (CAR (LAST (CAR CHAIN)))))
      (EDFAIL "NO PLACE TO GO BACK TO"))
  (EDVALID OLD))

;; All changes in *EDUNDO* and *EDLOG* as one log
(DEFUN EDCHANGES ()
  (LET ((LOG *EDLOG*))
    (DOLIST (ENTRY *EDUNDO* LOG)
      (AND (CONSP ENTRY)		; not BLOCK
	   (SETQ LOG (APPEND LOG (CDDR ENTRY)))))))

;; Let the user give commands, starting at CHAIN, in the middle of another
;; command.  Returns the chain at the end.  UNDO there only undoes what was
;; changed there; afterwards all of it belongs to the other command.
(DEFUN EDTTY (CHAIN)
  (LET ((LOG NIL)
	(STATUS NIL))
    (LET ((*EDLOG* NIL)
	  (*EDUNDO* NIL)
	  (*EDINTERACTIVE* T)
	  (*EDSEGMENT-BOX* NIL))
      (PRINC "TTY:" *QUERY-IO*)
      (TERPRI *QUERY-IO*)
      (DO ()
	  ((MEMBER STATUS '(OK STOP)))
	(MULTIPLE-VALUE-SETQ (STATUS CHAIN)
	  (EDRUN NIL CHAIN 'TTY))
	(COND ((EQ STATUS 'SAVE)
	       (PRINC "SAVE IS NOT POSSIBLE IN TTY - USE OK OR STOP" *QUERY-IO*)
	       (TERPRI *QUERY-IO*))))
      (SETQ LOG (EDCHANGES)))
    (SETQ *EDLOG* (APPEND LOG *EDLOG*))
    (AND (EQ STATUS 'STOP)
	 (EDFAIL "STOPPED"))
    CHAIN))

;; Execute the list of commands EDCOM starting at CHAIN.  MODE is
;;     TOP      called by EDITS.  If EDCOM is NIL, read commands from the user.
;;     TTY      called by EDTTY: read commands from the user
;;     NIL      commands that are part of another command
;;     BUILTIN  same, but ignore commands defined by the user
;;     LOCATE   a location: search for anything that is not a command
;; Returns a status, the new chain, and an error message.  The status is
;;     NIL      all commands were executed
;;     ERROR    a command failed.  The chain is the one from before it.
;;     OK, STOP, SAVE   that command was executed
(DEFUN EDRUN (EDCOM CHAIN MODE)
  (LET ((HANDLER NIL)
	(*EDDEPTH* (1+ *EDDEPTH*)))
    (COND ((> *EDDEPTH* *EDMAXDEPTH*)
	   (VALUES 'ERROR CHAIN "COMMANDS NESTED TOO DEEPLY"))
	  (T (HANDLER-BIND ((ERROR #'(LAMBDA (C)
				       (AND HANDLER
					    (FUNCALL HANDLER C)))))
	       (EDRUN1 EDCOM
		       CHAIN
		       MODE
		       #'(LAMBDA (FN)
			   (SETQ HANDLER FN))))))))

;; The editor itself.  SET-HANDLER is called with a function that is to be
;; called with any error that is signalled.  If TRAP allows it, that
;; function reports the error and goes on with the next command:
;;     T      trap all errors
;;     READ   reading from the user: only trap errors in what was typed.
;;            Others, like end of file, would just occur again.
;;     NIL    trap nothing
(DEFUN EDRUN1 (EDCOM CHAIN MODE SET-HANDLER)
  (PROG (CL CTLS CELLS TEMP X A B L
	     (BATCH (COND ((EQ MODE 'TTY) NIL)
			  ((EQ MODE 'TOP) (CONSP EDCOM))
			  (T T)))
	     ;; for commands that are arguments of a command
	     (SUBMODE (AND (EQ MODE 'BUILTIN)
			   'BUILTIN))
	     TRAP ERR MSG STATUS NAME COMMAND OLD-LOG
	     (NEW CHAIN))
     (FUNCALL SET-HANDLER
	      #'(LAMBDA (C)
		  (COND ((OR (EQ TRAP T)
			     (AND (EQ TRAP 'READ)
				  (TYPEP C '(OR PARSE-ERROR PACKAGE-ERROR))
				  (NOT (TYPEP C 'END-OF-FILE))))
			 (SETQ ERR C)
			 (GO LISPERR)))))
     (GO SETCHAIN)
     SUBDONE
     (COND ((EQ STATUS 'ERROR)
	    (GO FAIL))
	   (STATUS
	    (AND (MEMBER MODE '(TOP TTY))
		 (EDFINISH NAME CHAIN))
	    (RETURN (VALUES STATUS NEW))))
     ;; NEW is the new edit chain
     SETCHAIN
     (SETQ CTLS (CAR NEW))
     (SETQ CELLS (CDR NEW))
     (SETQ CL (CAR CTLS))
     NEXT
     (SETQ TRAP T)
     ;; CHAIN is still the one from before the last command
     (AND (MEMBER MODE '(TOP TTY))
	  (EDFINISH NAME CHAIN))
     (SETQ CHAIN (CONS CTLS CELLS))
     (SETQ OLD-LOG *EDLOG*)
     ;; All of the supplied commands were executed
     (AND BATCH
	  (NULL EDCOM)
	  (RETURN (VALUES NIL CHAIN)))
     (SETQ L (COM-READ EDCOM))
     (SETQ COMMAND L)
     (SETQ NAME (COND ((CONSP L) (CAR L))
		      (T L)))
     (COND ((ATOM L)
	    (GO ATOML)))
     (SETQ X (CAR L))
     ;; The arguments may become part of S, so never use the originals:
     ;; they may be used again, or occur more than once (see MBD)
     (SETQ L (EDIN (CDR L)))
     ;; In a location this is a segment even if X is also a command, except for
     ;; those with the keyword TO.  Elsewhere, (n TO x) is a replacement.
     (COND ((AND (EQ MODE 'LOCATE)
		 (EDSEGMENTP COMMAND)
		 (NOT (MEMBER (EDCOMNAME X) '(MOVE CHANGE)))
		 (NOT (AND (SYMBOLP X)
			   (GET X 'DEEDITL))))
	    (GO SEGMENT))
	   ((INTEGERP X)
	    (GO NUMCARX))
	   ((NOT (SYMBOLP X))
	    (GO UNKNOWN))
	   ((AND (GET X 'DEEDITL)
		 (NOT (EQ MODE 'BUILTIN)))
	    (SUBCOMS (EDEXPAND (GET X 'DEEDITL) L)))
	   (T (CASE (EDCOMNAME X)
		(R (COND ((NOT (EDSUBST (CADR L)
					(CAR L) CL))
			  (EDMSG "NOT FOUND"))))
		(R1 (COND ((NOT (EDSUBST1 (CADR L) (CAR L) CHAIN))
			   (EDMSG "NOT FOUND"))))
		(N (COND ((NLISTP CL)
			  (GO EMPTY)))
		   (EDNCONC CL L))
		(US (COND ((AND (SYMBOLP (CAR L))
				(SETQ TEMP
				      (COPY-TREE (GET (CAR L) 'EDITVALUE))))
			   (SUBCOMS (SUBST TEMP (CAR L) (CDR L))))
			  (T (GO ILLG))))
		(MARK (COND ((AND (CAR L)
				  (SYMBOLP (CAR L)))
			     (SETQ *EDMARKS* (CONS (CONS (CAR L) CHAIN)
						   *EDMARKS*)))
			    (T (GO ILLG))))
		((LC LCL)
		 (COND ((NULL L)
			(GO ILLG)))
		 (EDJUMP (COND ((EQ (EDCOMNAME X) 'LC)
				(EDLOCATE-NEXT L CHAIN))
			       (T (EDWITHIN #'EDLOCATE-NEXT L CHAIN)))))
		(/ (COND ((SETQ TEMP (ASSOC (CAR L) *EDMARKS*))
			  (EDJUMP (CDR TEMP)))
			 (T (GO ILLG))))
		;; The top level can only be replaced by one list
		(= (COND ((AND (NULL (CDR CTLS))
			       L)
			  (COND ((OR (CDR L)
				     (NLISTP (CAR L)))
				 (GO TOP)))
			  (EDSMASH CL (CAAR L) (CDAR L))
			  (GO NEXT)))
		   (SUBCOMS (LIST 'UP (COND (L (CONS 1 L))
					    (T 'LISPF4-DEL)))
			    'BUILTIN))
		(MBD (SUBCOMS (CONS (CONS '= (EDEMBED L (LIST (EDEXPR CHAIN))))
				    (AND (CDR CTLS)
					 '(1)))
			      'BUILTIN))
		(XTR (SETQ NEW (EDEXTRACT L CHAIN))
		     (GO SETCHAIN))
		(B (SUBCOMS (LIST 'UP (CONS -1 L)) 'BUILTIN))
		(A (SUBCOMS (LIST 'UP (CONS 'LISPF4-A L)) 'BUILTIN))
		;; Internal to A: insert after the first element
		(LISPF4-A (COND ((NLISTP CL)
				 (GO EMPTY)))
			  (EDRPLACD CL (NCONC L (CDR CL))))
		((NX BK)
		 (COND ((OR (NOT (INTEGERP (CAR L)))
			    (ZEROP (CAR L)))
			(GO ILLG)))
		 (SETQ NEW (EDSTEP (COND ((EQ (EDCOMNAME X) 'NX) (CAR L))
					 (T (- (CAR L))))
				   CHAIN))
		 (GO SETCHAIN))
		(INSERT (SETQ NEW (EDINSERT L CHAIN))
			(GO SETCHAIN))
		((REPLACE CHANGE)
		 (SETQ TEMP (EDKEYWORD (COND ((EQ (EDCOMNAME X) 'REPLACE) '(WITH BY))
					     (T '(TO)))
				       L))
		 (SETQ NEW (EDAT (LDIFF L TEMP)
				 (CONS '= (CDR TEMP))
				 CHAIN))
		 (GO SETCHAIN))
		(EXTRACT (SETQ TEMP (EDKEYWORD '(FROM) L))
			 (SETQ NEW (EDAT (CDR TEMP)
					 (CONS 'XTR (LDIFF L TEMP))
					 CHAIN))
			 (GO SETCHAIN))
		((EMBED SURROUND)
		 (SETQ TEMP (EDKEYWORD '(IN WITH) L))
		 (SETQ NEW (EDAT (LDIFF L TEMP)
				 (CONS 'MBD (CDR TEMP))
				 CHAIN))
		 (GO SETCHAIN))
		(MOVE (SETQ NEW (EDMOVE L CHAIN))
		      (GO SETCHAIN))
		(DELETE (SETQ NEW (EDAT L '(=) CHAIN))
			(GO SETCHAIN))
		(ESET (COND (L (COND
				 ((SYMBOLP (CAR L))
				  (EDDEFINE L))))))
		(F (COND ((NULL L)
			  (GO ILLG)))
		   (SETQ A (CAR L))
		   (SETQ B (CADR L))
		   (EDJUMP
		    (COND ((NULL B)
			   (EDFOUND A (EDFIND-ELEMENT A CHAIN)))
			  ((EQ B T)
			   (EDFIND-NTH A 1 CHAIN))
			  ((AND (INTEGERP B)
				(> B 0))
			   (EDFIND-NTH A B CHAIN))
			  ((EDNAMEP B "N")
			   (EDFOUND A (EDFIND1ST A CL CTLS CELLS T)))
			  (T (GO ILLG)))))
		(_ (COND ((NULL L)
			  (GO ILLG)))
		   (EDJUMP (EDFIND-ABOVE (CAR L) 0 CHAIN)))
		(BELOW (SETQ A (COND ((CDR L) (EDEVAL (CADR L) CHAIN))
				     (T 1)))
		       (COND ((OR (NULL L)
				  (NOT (INTEGERP A))
				  (< A 0))
			      (GO ILLG)))
		       (EDJUMP (EDFIND-ABOVE (CAR L) A CHAIN)))
		(NTH (SETQ TEMP (EDNTH (COND ((CDR L) L)
					     (T (CAR L)))
				       CHAIN))
		     (COND ((NOT (EQ TEMP CL))
			    (SETQ NEW (CONS (CONS TEMP CTLS)
					    (CONS TEMP CELLS)))
			    (GO SETCHAIN))))
		(SW (SETQ A (EDNTH (CAR L) CHAIN))
		    (SETQ B (EDNTH (CADR L) CHAIN))
		    (SETQ TEMP (CAR A))
		    (EDRPLACA A (CAR B))
		    (EDRPLACA B TEMP))
		(SWAP (SETQ NEW (EDSWAP (CAR L) (CADR L) CHAIN))
		      (GO SETCHAIN))
		(P (SETQ TEMP (CADR L))
		   (COND ((NOT (OR (NULL TEMP)
				   (AND (INTEGERP TEMP)
					(> TEMP 0))))
			  (GO ILLG)))
		   (COND ((EQL (CAR L) 0)
			  (EDITPR CL NIL (OR TEMP 2) (EDTAILP)))
			 (T (EDITPR (CAR (EDNTH (CAR L) CHAIN))
				    NIL
				    (OR TEMP 2)
				    NIL)))
		   (EDPRINTED CHAIN))
		(M (EDDEFINE L))
		(E (SETQ TEMP (EDEVAL (CAR L) CHAIN))
		   (COND ((NULL (CADR L))
			  (PRIN1 (EDOUT TEMP) *QUERY-IO*)
			  (TERPRI *QUERY-IO*))))
		(S (COND ((OR (NULL (CAR L))
			      (NOT (SYMBOLP (CAR L))))
			  (GO ILLG)))
		   (SETQ TEMP (CAAR (COND ((CDR L) (EDLOCATE-NEXT (CDR L) CHAIN))
					  (T CHAIN))))
		   (SET (CAR L) (EDOUT TEMP))
		   (SETF (GET (CAR L) 'EDITVALUE) TEMP))
		(I (SUBCOMS (LIST (CONS (COND ((ATOM (CAR L)) (CAR L))
					      (T (EDEVAL (CAR L) CHAIN)))
					(MAPCAR #'(LAMBDA (X) (EDEVAL X CHAIN))
						(CDR L))))
			    SUBMODE))
		(COMSQ (SUBCOMS L SUBMODE))
		;; Each is evaluated after the one before it was executed
		(COMS (SETQ STATUS NIL)
		      (SETQ NEW CHAIN)
		      (DOLIST (X L)
			(MULTIPLE-VALUE-SETQ (STATUS NEW MSG)
			  (EDRUN (LIST (EDEVAL X NEW)) NEW SUBMODE))
			(AND STATUS
			     (GO SUBDONE)))
		      (GO SUBDONE))
		;; An error in the condition is the same as false
		(IF (COND ((NULL L)
			   (GO ILLG))
			  ((IGNORE-ERRORS (EDEVAL (CAR L) CHAIN))
			   (SUBCOMS (CADR L) SUBMODE))
			  ((CDDR L)
			   (SUBCOMS (CADDR L) SUBMODE))
			  (T (EDMSG "CONDITION IS FALSE"))))
		(ORR (COND ((NULL L)
			    (GO ILLG)))
		     (DOLIST (COMS L)
		       (MULTIPLE-VALUE-SETQ (STATUS NEW MSG)
			 (EDTRY (COND ((LISTP COMS) COMS)
				      (T (LIST COMS)))
				CHAIN
				SUBMODE))
		       (OR (EQ STATUS 'ERROR)
			   (GO SUBDONE)))
		     (GO FAIL))
		((LP LPQ)
		 (COND ((NULL L)
			(GO ILLG)))
		 (SETQ TEMP 0)
		 (SETQ A CHAIN)		; after the last complete execution
		 (DO ()
		     ((AND *EDMAXLOOP*
			   (>= TEMP *EDMAXLOOP*))
		      (PRINC "MAXLOOP EXCEEDED" *QUERY-IO*)
		      (TERPRI *QUERY-IO*))
		   (MULTIPLE-VALUE-SETQ (STATUS NEW MSG)
		     (EDTRY L A SUBMODE))
		   (COND ((EQ STATUS 'ERROR)
			  (RETURN))
			 (STATUS
			  (GO SUBDONE)))
		   (SETQ A NEW)
		   (SETQ TEMP (1+ TEMP)))
		 (COND ((EQ (EDCOMNAME X) 'LP)
			(PRINC TEMP *QUERY-IO*)
			(PRINC " OCCURRENCES" *QUERY-IO*)
			(TERPRI *QUERY-IO*)))
		 (SETQ NEW A)
		 (GO SETCHAIN))
		(ORIGINAL (SUBCOMS L 'BUILTIN))
		(OTHERWISE (GO CONT)))))
     (GO NEXT)
     CONT
     (COND ((NOT (MEMBER (EDCOMNAME X) '(LO LI RO RI BO BI)))
	    (GO UNKNOWN)))
     (SETQ TEMP (EDNTH (CAR L) CHAIN))
     ;; These operate on the parentheses of the n'th element
     (AND (MEMBER (EDCOMNAME X) '(LO RO RI BO))
	  (NLISTP (CAR TEMP))
	  (GO ILLG))
     (CASE (EDCOMNAME X)
       (LO (EDSMASH TEMP (CAAR TEMP)
		    (CDAR TEMP)))
       (LI (EDSMASH TEMP
		    (CONS (CAR TEMP)
			  (CDR TEMP))
		    NIL))
       (RO (EDNCONC (CAR TEMP)
		    (CDR TEMP))
	   (EDRPLACD TEMP NIL))
       (RI (SETQ A (EDNTH (CADR L)
			  (CONS (LIST (CAR TEMP)) (LIST NIL))))
	   (OR (CDR A)
	       (GO EMPTY))
	   (EDRPLACD TEMP (EDNCONC (CDR A)
				   (CDR TEMP)))
	   (EDRPLACD A NIL))
       (BO (EDSMASH TEMP
		    (CAAR TEMP)
		    (EDNCONC (CDAR TEMP)
			     (CDR TEMP))))
       (BI (SETQ A (COND ((NULL (CDR L)) TEMP)
			 (T (EDNTH (CADR L) CHAIN))))
	   ;; Must not end before it starts
	   (OR (TAILP A TEMP)
	       (GO ILLG))
	   (SETQ B (CDR A))
	   (EDRPLACD A NIL)
	   (EDSMASH TEMP (CONS (CAR TEMP)
			       (CDR TEMP)) B))
       (OTHERWISE (GO ILLG)))
     (GO NEXT)
     NUMCARX
     (COND ((ZEROP X)
	    (GO ILLG))
	   ((NLISTP CL)
	    (GO EMPTY))
	   ((< X 0)
	    (COND ((EQL X -1)
		   (SETQ L
			 (NCONC L
				(CONS (CAR CL)
				      (CDR CL))))
		   (EDSMASH CL (CAR L)
			    (CDR L)))
		  ;; A is the cell before the n'th element
		  ((NLISTP (CDR (SETQ A (INTH CL (- (1+ X))))))
		   (GO EMPTY))
		  (T (EDRPLACD A (NCONC L (CDR A))))))
	   ((EQL X 1)
	    (COND (L (EDSMASH CL
			      (CAR L)
			      (NCONC (CDR L)
				     (CDR CL))))
		  ((NLISTP (CDR CL))
		   ;; Last element -- go up and delete cexpr from parent
		   (COND ((NULL (CDR CTLS))
			  (GO EMPTY))
			 (T (LET ((PARENT (CADR CTLS)))
			      (COND ((EDSPLICE-OUT
				      (COND ((EDTAILP) CL)
					    (T (EDCELL CL (CAR CELLS) PARENT)))
				      PARENT)
				     (SETQ CL PARENT)
				     (SETQ CTLS (CDR CTLS))
				     (SETQ CELLS (CDR CELLS)))
				    (T (GO EMPTY)))))))
		  (T (EDSMASH CL (CADR CL)
			      (CDDR CL)))))
	   ((NLISTP (CDR (SETQ A (INTH CL (1- X)))))
	    (GO EMPTY))
	   (T (EDRPLACD A (NCONC L (CDDR A)))))
     (GO NEXT)
     ATOML
     (SETQ X L)
     (COND ((INTEGERP X)
	    (COND ((ZEROP X)
		   (OR (CDR CTLS)
		       (GO TOP))
		   (SETQ CTLS (CDR CTLS))
		   (SETQ CELLS (CDR CELLS))
		   (SETQ CL (CAR CTLS)))
		  ((NLISTP CL)
		   (GO EMPTY))
		  (T (AND (< X 0)
			  (SETQ X
				(+ (EDLENGTH CL) 1 X)))
		     (SETQ X (INTH CL X))
		     (OR (CONSP X)
			 (GO EMPTY))
		     (SETQ CL (CAR X))
		     (SETQ CELLS (CONS X CELLS))
		     (SETQ CTLS (CONS CL CTLS)))))
	   ((NULL X))			; NIL does nothing
	   ;; E is only a command if it is given by itself
	   ((AND (EQ MODE 'LOCATE)
		 (EQ (EDCOMNAME X) 'E))
	    (GO UNKNOWN))
	   ((AND (SYMBOLP X)
		 (GET X 'DEEDITA)
		 (NOT (EQ MODE 'BUILTIN)))
	    (SUBCOMS (EVAL (GET X 'DEEDITA))))
	   ;; These need an argument, which must not be read from the user
	   ((AND BATCH
		 (NULL EDCOM)
		 (MEMBER (EDCOMNAME X) '(E F S BF)))
	    (EDMSG "MISSING ARGUMENT"))
	   (T (CASE (EDCOMNAME X)
		((P PP ? ??)
		 (EDITPR CL
			 (MEMBER (EDCOMNAME X) '(PP ??))
			 (CASE (EDCOMNAME X)
			   (P 2)
			   (PP NIL)
			   (OTHERWISE 100))
			 (EDTAILP))
		 (EDPRINTED CHAIN))
		(/ (EDJUMP (EDRETURN *EDUNFIND* CHAIN)))
		;; If nothing has moved since the last time something was
		;; printed, go to the place before that
		(/P (SETQ TEMP *EDPRINTED*)
		    (AND TEMP
			 (EDSAMECHAIN CHAIN (CAR TEMP))
			 (SETQ TEMP (REVERSE TEMP)))
		    (SETQ NEW (EDRETURN (CAR TEMP) CHAIN))
		    (SETQ *EDPRINTED* TEMP)
		    (EDJUMP NEW))
		((OK STOP SAVE)
		 (RETURN (VALUES (EDCOMNAME X) CHAIN)))
		;; Not while another command is making changes
		(UNDO (COND (*EDLOG* (GO ILLG))
			    ((NULL *EDUNDO*)
			     (EDMSG "NOTHING SAVED"))
			    ((EQ (CAR *EDUNDO*) 'BLOCK)
			     (EDMSG "BLOCKED")))
		      (SETQ NEW (EDUNDO1))
		      (GO SETCHAIN))
		(!UNDO (COND (*EDLOG* (GO ILLG))
			     ((NULL *EDUNDO*)
			      (EDMSG "NOTHING SAVED"))
			     ((EQ (CAR *EDUNDO*) 'BLOCK)
			      (EDMSG "BLOCKED")))
		       (DO ()
			   ((OR (NULL *EDUNDO*)
				(EQ (CAR *EDUNDO*) 'BLOCK)))
			 (SETQ NEW (EDUNDO1)))
		       (GO SETCHAIN))
		(TTY (SETQ NEW (EDTTY CHAIN))
		     (GO SETCHAIN))
		(TEST (COND (*EDLOG* (GO ILLG)))
		      (SETQ *EDUNDO* (CONS 'BLOCK *EDUNDO*)))
		(UNBLOCK (COND (*EDLOG* (GO ILLG))
			       ((NOT (EQ (CAR *EDUNDO*) 'BLOCK))
				(EDMSG "NOT BLOCKED")))
			 (SETQ *EDUNDO* (CDR *EDUNDO*)))
		(UP (COND ((NULL (CDR CTLS))
			   (GO TOP))
			  ;; No effect if cexpr is already a tail
			  ((EDTAILP))
			  ((NULL (SETQ TEMP
				       (EDCELL CL (CAR CELLS) (CADR CTLS))))
			   (EDMSG "LOCATION UNCERTAIN"))
			  (T (SETQ CL TEMP)
			     (SETQ CTLS (CDR CTLS))
			     (SETQ CELLS (CDR CELLS))
			     (COND ((NOT (EQ CL (CAR CTLS)))
				    (SETQ CTLS (CONS CL CTLS))
				    (SETQ CELLS (CONS CL CELLS)))))))
		(E (SETQ X (EDEVAL (COM-READ EDCOM) CHAIN))
		   (COND ((AND (NULL EDCOM)
			       *EDINTERACTIVE*)
			  (PRIN1 (EDOUT X) *QUERY-IO*)
			  (TERPRI *QUERY-IO*))))
		(F (SETQ A (EDIN (COM-READ EDCOM)))
		   (SETQ TEMP
			 (EDFIND1ST
			  A
			  CL CTLS CELLS))
		   (EDJUMP (EDFOUND A TEMP)))
		(!0 (COND ((NULL (CDR CTLS))
			   (GO TOP)))
		    (SETQ NEW (EDLIST-ABOVE CHAIN))
		    (GO SETCHAIN))
		;; Go up until there is a next expression
		(!NX (SETQ NEW CHAIN)
		     (DO ()
			 (NIL)
		       (COND ((NULL (CDAR NEW))
			      (EDMSG "NO NEXT EXPRESSION")))
		       (SETQ NEW (EDLIST-ABOVE NEW))
		       (SETQ TEMP (EDCHAINCELL NEW))
		       (COND ((NULL TEMP)
			      (EDMSG "NO NEXT EXPRESSION"))
			     ((CONSP (CDR TEMP))
			      (RETURN))))
		     (EDJUMP (EDSTEP 1 NEW)))
		(BF (SETQ A (EDIN (COM-READ EDCOM)))
		    (EDJUMP (EDFOUND A (EDFIND-BACK A CHAIN))))
		(! (EDJUMP (CONS (LAST CTLS) (LAST CELLS))))
		(DELETE (SUBCOMS '(UP LISPF4-DEL) 'BUILTIN))
		;; Internal to DELETE: delete the first element
		(LISPF4-DEL
		 (COND ((CONSP (CDR CL))
			(EDSMASH CL (CADR CL) (CDDR CL)))
		       ((OR (CDR CL)
			    (NULL (CDR CTLS)))
			(GO EMPTY))
		       ;; The last element of a longer list: cut it off and go
		       ;; to the element before it
		       ((EDTAILP)
			(SETQ TEMP (DO ((P (CADR CTLS) (CDR P)))
				       ((EQ (CDR P) CL) P)))
			(EDRPLACD TEMP NIL)
			(SETQ CTLS (CDR CTLS))
			(SETQ CELLS (CDR CELLS))
			(COND ((NOT (EQ TEMP (CAR CTLS)))
			       (SETQ CTLS (CONS TEMP CTLS))
			       (SETQ CELLS (CONS TEMP CELLS))))
			(SETQ CL (CAR CTLS)))
		       ;; The only element: the list becomes NIL
		       (T (SUBCOMS '(UP (1 NIL)) 'BUILTIN))))
		(NX (SETQ NEW (EDSTEP 1 CHAIN))
		    (GO SETCHAIN))
		(BK (SETQ NEW (EDSTEP -1 CHAIN))
		    (GO SETCHAIN))
		(S (SETQ A (COM-READ EDCOM))
		   (COND ((SYMBOLP A)
			  (SETF (GET A 'EDITVALUE) CL))
			 (T (GO ILLG))))
		(OTHERWISE (GO UNKNOWN)))))
     (GO NEXT)
     ;; COMMAND does not exist
     UNKNOWN
     (COND ((EDSEGMENTP COMMAND)
	    (GO SEGMENT))
	   ((EQ MODE 'LOCATE)
	    (SUBCOMS (LIST 'F COMMAND) 'BUILTIN)))
     (GO ILLG)
     SEGMENT
     (MULTIPLE-VALUE-SETQ (NEW TEMP)
       (EDFIND-SEGMENT COMMAND CHAIN))
     (COND ((AND *EDSEGMENT-BOX*
		 (EQ MODE 'LOCATE)
		 (NULL EDCOM))
	    (RPLACA *EDSEGMENT-BOX* TEMP))
	   (T (SETQ NEW (EDGROUP NEW TEMP))))
     (GO SETCHAIN)
     LISPERR
     ;; Ignore the rest of a line that could not be read
     (AND (EQ TRAP 'READ)
	  (LISTEN *QUERY-IO*)
	  (READ-LINE *QUERY-IO* NIL))
     (SETQ TRAP NIL)
     (EDMSG (COND ((TYPEP ERR 'EDITOR-ERROR)
		   (EDITOR-ERROR-MSG ERR))
		  (T (FORMAT NIL "ERROR: ~A" ERR))))
     ILLG (EDMSG "ILLEGAL COMMAND")
     TOP  (EDMSG "ON TOP LEVEL")
     EMPTY
     (EDMSG "LIST EMPTY")
     FAIL
     ;; The command must not have any effect
     (SETQ TRAP NIL)
     (EDRESTORE *EDLOG* OLD-LOG)
     (SETQ *EDLOG* OLD-LOG)
     (AND BATCH
	  (RETURN (VALUES 'ERROR CHAIN MSG)))
     (PRINC MSG *QUERY-IO*)
     (TERPRI *QUERY-IO*)
     (SETQ NEW CHAIN)
     (GO SETCHAIN)))

;; Edit the list EXPR in place: it is the same list afterwards, though not the
;; lists inside of it.  COMS is a list of commands, or NIL to ask the user.
;; If it was changed, (IFCHANGEDFN ATM EXPR TYPE T) is called; ATM and TYPE have
;; no other use.  The second value is as in EDITS.
(DEFUN EDITE (EXPR &OPTIONAL COMS ATM TYPE IFCHANGEDFN)
  (OR (CONSP EXPR)
      (EDFAIL "NOT EDITABLE"))
  (MULTIPLE-VALUE-BIND (RESULT EXIT-TYPE)
      (APPLY #'EDITS EXPR COMS)
    (COND ((AND (EQ EXIT-TYPE 'OK)
		(NOT (EQUAL (EDIN RESULT) (EDIN EXPR))))
	   (RPLACA EXPR (CAR RESULT))
	   (RPLACD EXPR (CDR RESULT))
	   (AND IFCHANGEDFN
		(FUNCALL IFCHANGEDFN ATM EXPR TYPE T))))
    (VALUES EXPR EXIT-TYPE)))

;; Edit in place, starting in the middle of an expression.  L is a list of the
;; current expression, the one that contains it, and so on up to the top
;; level.  Returns that list for the place where the edit ended.  COMS is as in
;; EDITE, and MESS is printed first.  If a command in COMS fails, or after STOP,
;; nothing is changed and an error is signalled.
(DEFUN EDITL (L &OPTIONAL COMS MESS)
  (LET ((TOP (CAR (LAST L)))
	NEW)
    (OR (CONSP TOP)
	(EDFAIL "NOT EDITABLE"))
    (WITH-COMMAS-AS-LISTS TOP #'(LAMBDA ()
				  (SETQ NEW (EDITL1 L COMS MESS))))
    ;; A comma has no place in the list: stop above it
    (DO ((L NEW (CDR L)))
	((NULL L) NEW)
      (AND (EQL *EDDEPTH* 0)
	   (LIST-TO-COMMA (CAR L))
	   (SETQ NEW (CDR L))))))

(DEFUN EDITL1 (L COMS MESS)
  (LET ((CELLS (MAPLIST #'(LAMBDA (L)
			    (COND ((NULL (CDR L))
				   NIL)
				  ((AND (CONSP (CAR L))
					(NOT (EQ (CAR L) (CADR L)))
					(TAILP (CAR L) (CADR L)))
				   (CAR L))
				  ((EDMEMB (CAR L) (CADR L)))
				  (T (EDFAIL "LOCATION UNCERTAIN"))))
			L))
	(LOG NIL))
    (COND (MESS
	   (PRINC MESS *QUERY-IO*)
	   (TERPRI *QUERY-IO*)))
    (MULTIPLE-VALUE-BIND (STATUS CHAIN MSG)
	(LET ((*EDLOG* NIL)
	      (*EDUNDO* NIL)
	      (*EDMARKS* NIL)
	      (*EDUNFIND* NIL)
	      (*EDPRINTED* NIL)
	      (*EDSEGMENT-BOX* NIL)
	      (*EDINTERACTIVE* (NULL COMS)))
	  (MULTIPLE-VALUE-PROG1 (EDRUN COMS (CONS L CELLS) 'TOP)
	    (SETQ LOG (EDCHANGES))))
      (COND ((MEMBER STATUS '(NIL OK))
	     ;; If this was called by a command, they are its changes
	     (AND (> *EDDEPTH* 0)
		  (SETQ *EDLOG* (APPEND LOG *EDLOG*)))
	     (CAR CHAIN))
	    (T (EDRESTORE LOG NIL)
	       (EDFAIL (OR MSG "STOPPED")))))))

;; True if X matches the pattern PAT
(DEFUN EDIT4E (PAT X)
  (AND (EDMATCH (EDIN PAT) (EDIN X))
       T))

;; True if the command F PAT would succeed at the top level of X
(DEFUN EDITFINDP (X PAT)
  (LET ((X (EDIN X)))
    (AND (EDFIND1ST (EDIN PAT) X (LIST X) (LIST NIL))
	 T)))

;; Like the command (R OLD NEW) with the current expression EXPR, which is
;; changed and returned.  Signals an error if there is no OLD, and also prints a
;; message if ERRORFLG is true.  If CHARFLG is true and OLD is a name or string
;; without $, replaces it wherever it is part of a name or string.
(DEFUN ESUBST (NEW OLD EXPR &OPTIONAL ERRORFLG CHARFLG)
  (FLET ((ANYWHERE (X)
	   (MAKE-SYMBOL (CONCATENATE 'STRING "$" (STRING X) "$")))
	 (NAMEP (X)
	   (OR (STRINGP X)
	       (AND X
		    (SYMBOLP X)
		    (NOT (FIND #\$ (SYMBOL-NAME X)))))))
    (COND ((AND CHARFLG (NAMEP OLD) (NAMEP NEW))
	   (SETQ OLD (ANYWHERE OLD))
	   (SETQ NEW (ANYWHERE NEW))))
    (COND ((WITH-COMMAS-AS-LISTS
	    EXPR
	    #'(LAMBDA ()
		(COND ((> *EDDEPTH* 0)	; called by a command, so can be undone
		       (EDSUBST (EDIN NEW) (EDIN OLD) EXPR))
		      (T (LET ((*EDLOG* NIL))
			   (EDSUBST (EDIN NEW) (EDIN OLD) EXPR))))))
	   EXPR)
	  (T (COND (ERRORFLG
		    (PRINC OLD *QUERY-IO*)
		    (PRINC " ?" *QUERY-IO*)
		    (TERPRI *QUERY-IO*)))
	     (EDFAIL "NOT FOUND")))))

;; The source of the function or macro FN, or NIL if it is not known.  This is
;; for searching: commas are lists.
(DEFUN FUNCTION-SOURCE (FN)
  (MULTIPLE-VALUE-BIND (SYM FNCELL)
      (FUNCTION-PLACE FN)
    (EDIN (CODE-OF (GET SYM FNCELL)))))

;; True if an element of X at any depth, or an atom after a dot, matches PAT
(DEFUN EDCONTAINS (PAT X)
  (DO ((X X (CDR X)))
      ((NLISTP X)
       (AND X
	    (EQUAL PAT X)))
    (AND (OR (EDMATCH PAT (CAR X))
	     (EDCONTAINS PAT (CAR X)))
	 (RETURN T))))

;; Replace FROM by TO in the definition of the function FN.  Returns FN, or NIL
;; if there is no FROM in it.
(DEFUN CHANGENAME (FN FROM TO)
  (COND ((EDCONTAINS (EDIN FROM) (CDR (FUNCTION-SOURCE FN)))
	 (EDITF1 FN (LIST (LIST 'R FROM TO))))))

;; A pattern for any of ATOMS
(DEFUN ANY-OF (ATOMS)
  (CONS '*ANY* (COND ((LISTP ATOMS) ATOMS)
		     (T (LIST ATOMS)))))

;; Return the functions and macros of the package PKG in whose source one of
;; ATOMS occurs.  ATOMS is an atom or a list of them; they may contain $.
(DEFUN FINDCALLERS (ATOMS &OPTIONAL (PKG *PACKAGE*))
  (LET ((PAT (ANY-OF ATOMS))
	(HOME (FIND-PACKAGE PKG))
	(FNS NIL))
    (DO-ALL-SYMBOLS (SYM)
      (COND ((EQ HOME (SYMBOL-PACKAGE SYM))
	     (DOLIST (FN (LIST SYM (LIST 'SETF SYM)))
	       (AND (EDCONTAINS PAT (CDR (FUNCTION-SOURCE FN)))
		    (PUSHNEW FN FNS :TEST #'EQUAL))))))
    (SORT FNS #'STRING< :KEY #'PRIN1-TO-STRING)))

;; Edit all of the functions that FINDCALLERS finds with the list of commands
;; COMS.  If it is NIL, show each place and let the user give commands there.
(DEFUN EDITCALLERS (ATOMS &OPTIONAL (PKG *PACKAGE*) COMS)
  (EDITFNS1 (FINDCALLERS ATOMS PKG)
	    (OR COMS
		`((LPQ (F ,(ANY-OF ATOMS) N) P TTY)))))

;;; Comments.  In the source that is kept, a comment is a list: (* "text") for
;;; one at the end of a line, after what it is about, and (** "text") for one on
;;; lines of its own.  LOAD makes these, and they are removed from what is
;;; evaluated.

(DEFUN COMMENTP (X)
  (AND (CONSP X)
       (MEMBER (CAR X) '(* **))
       (CONSP (CDR X))
       (STRINGP (CADR X))
       (NULL (CDDR X))))

;; Call FUNCTION with each list in X, once, and with each comma.  It may be
;; circular.
(DEFUN MAP-CELLS (FUNCTION X)
  (LET ((SEEN (MAKE-HASH-TABLE :TEST 'EQ)))
    (LABELS ((WALK (X)
	       (LOOP
		 (SETQ X (OR (COMMA-TO-LIST X) X))
		 (AND (OR (NLISTP X)
			  (GETHASH X SEEN))
		      (RETURN))
		 (SETF (GETHASH X SEEN) T)
		 (FUNCALL FUNCTION X)
		 (WALK (CAR X))
		 (SETQ X (CDR X)))))
      (WALK X))))

(DEFUN HAS-COMMENTS (X)
  (MAP-CELLS #'(LAMBDA (X)
		 (AND (COMMENTP (CAR X))
		      (RETURN-FROM HAS-COMMENTS T)))
	     X)
  NIL)

;; True if X contains itself
(DEFUN CIRCULARP (X)
  (LET ((STATE (MAKE-HASH-TABLE :TEST 'EQ)))
    (LABELS ((WALK (X)
	       (LET ((CELLS NIL))
		 (LOOP
		   (SETQ X (OR (COMMA-TO-LIST X) X))
		   (COND ((OR (NLISTP X)
			      (EQ (GETHASH X STATE) 'DONE))
			  (RETURN))
			 ((GETHASH X STATE)
			  (RETURN-FROM CIRCULARP T)))
		   (SETF (GETHASH X STATE) 'ACTIVE)
		   (PUSH X CELLS)
		   (WALK (CAR X))
		   (SETQ X (CDR X)))
		 (DOLIST (C CELLS)
		   (SETF (GETHASH C STATE) 'DONE)))))
      (WALK X)
      NIL)))

;; Copy X with each comment replaced by the elements of the list that FUNCTION
;; returns for it.  Returns X itself if there are none.
(DEFUN REPLACE-COMMENTS (FUNCTION X)
  (LET ((COPIES (MAKE-HASH-TABLE :TEST 'EQ)))
    (LABELS ((COPY (X)
	       (LET ((COMMA (COMMA-TO-LIST X)))
		 (COND (COMMA
			(LIST-TO-COMMA (LIST (CAR COMMA) (COPY (CADR COMMA)))))
		       ((NLISTP X) X)
		       ((GETHASH X COPIES))
		       (T (COPY-LIST-CELLS X)))))
	     (COPY-LIST-CELLS (X)
	       (LET* ((HEAD (LIST NIL))
		      (LAST HEAD)
		      ;; What is quoted can't be a comment
		      (QUOTED (AND (EQ (CAR X) 'QUOTE)
				   (CONSP (CDR X))
				   (NULL (CDDR X)))))
		 (FLET ((ADD (E)
			  (RPLACD LAST (LIST E))
			  (SETQ LAST (CDR LAST))))
		   (LOOP
		     (COND ((NLISTP X)
			    (RPLACD LAST (COPY X))
			    (RETURN))
			   ((GETHASH X COPIES)
			    (RPLACD LAST (GETHASH X COPIES))
			    (RETURN))
			   ((AND (COMMENTP (CAR X))
				 (NOT QUOTED))
			    (MAPC #'ADD (FUNCALL FUNCTION (CAR X))))
			   (T (ADD NIL)
			      (SETF (GETHASH X COPIES) LAST)
			      (RPLACA LAST (COPY (CAR X)))))
		     (SETQ X (CDR X))))
		 (CDR HEAD))))
      (COND ((HAS-COMMENTS X) (COPY X))
	    (T X)))))

;; What to evaluate for the source X
(DEFUN CODE-OF (X)
  (COND (*COMMENTS* (REPLACE-COMMENTS #'(LAMBDA (C) (PROGN C NIL)) X))
	(T X)))

;; True if A and B, which were read from the same text, are the same
(DEFUN SAME-CODE (A B)
  (LET ((SEEN (MAKE-HASH-TABLE :TEST 'EQ)))
    (LABELS ((SAME (A B)
	       (LOOP
		 (SETQ A (OR (COMMA-TO-LIST A) A))
		 (SETQ B (OR (COMMA-TO-LIST B) B))
		 (COND ((OR (NLISTP A) (NLISTP B))
			(RETURN (SAME-ATOM A B)))
		       ((EQ B (GETHASH A SEEN))
			(RETURN T)))
		 (SETF (GETHASH A SEEN) B)
		 (OR (SAME (CAR A) (CAR B))
		     (RETURN NIL))
		 (SETQ A (CDR A))
		 (SETQ B (CDR B))))
	     (SAME-ATOM (A B)
	       (COND ((EQUAL A B) T)
		     ((OR (CONSP A) (CONSP B)) NIL)
		     ((AND (SYMBOLP A) (SYMBOLP B))
		      (AND (NULL (SYMBOL-PACKAGE A))
			   (NULL (SYMBOL-PACKAGE B))
			   (STRING= A B)))
		     ((OR (STRINGP A) (NUMBERP A) (CHARACTERP A)) NIL)
		     ((AND (SIMPLE-VECTOR-P A) (SIMPLE-VECTOR-P B))
		      (AND (EQL (LENGTH A) (LENGTH B))
			   (EVERY #'SAME A B)))
		     (T (AND (EQUAL (TYPE-OF A) (TYPE-OF B))
			     (EQUALP A B))))))
      (SAME A B))))

;;; Reading them

(DEFUN BLANKP (C)
  (MEMBER C '(#\Space #\Tab #\Return #\Page)))

(DEFUN WHITEP (C)
  (OR (BLANKP C)
      (EQL C #\Newline)))

(DEFUN LINE-END (TEXT I)
  (OR (POSITION #\Newline TEXT :START I)
      (LENGTH TEXT)))

;; The column of the position I
(DEFUN COLUMN-AT (TEXT I)
  (LET ((COL 0))
    (DO ((J (LET ((N (POSITION #\Newline TEXT :END I :FROM-END T)))
	      (COND (N (1+ N))
		    (T 0)))
	    (1+ J)))
	((>= J I) COL)
      (SETQ COL (COND ((EQL (CHAR TEXT J) #\Tab) (* 8 (1+ (FLOOR COL 8))))
		      (T (1+ COL)))))))

;; True if there is nothing before the position I on its line
(DEFUN LINE-START-P (TEXT I)
  (LET ((P (POSITION-IF-NOT #'BLANKP TEXT :END I :FROM-END T)))
    (AND P
	 (EQL (CHAR TEXT P) #\Newline))))

;; The position after the #| comment that starts at I, or NIL if it has no end
(DEFUN BLOCK-END (TEXT I)
  (LET ((DEPTH 0))
    (LOOP
      (LET ((PAIR (AND (< (1+ I) (LENGTH TEXT))
		       (SUBSEQ TEXT I (+ I 2)))))
	(COND ((NULL PAIR) (RETURN NIL))
	      ((STRING= PAIR "#|")
	       (INCF DEPTH)
	       (INCF I 2))
	      ((STRING= PAIR "|#")
	       (DECF DEPTH)
	       (INCF I 2)
	       (AND (EQL DEPTH 0)
		    (RETURN I)))
	      (T (INCF I)))))))

;; FORMAT would put some text on a line of its own in CLISP
(DEFUN JOIN-TEXT (&REST PARTS)
  (APPLY #'CONCATENATE 'STRING PARTS))

(DEFUN JOIN-LINES (LINES)
  (FORMAT NIL (FORMATTER "~{~A~^~%~}") LINES))

(DEFUN SPLIT-LINES (TEXT)
  (LET ((LINES NIL)
	(I 0))
    (LOOP
      (LET ((E (LINE-END TEXT I)))
	(PUSH (STRING-RIGHT-TRIM '(#\Space #\Tab #\Return) (SUBSEQ TEXT I E)) LINES)
	(AND (EQL E (LENGTH TEXT))
	     (RETURN (NREVERSE LINES)))
	(SETQ I (1+ E))))))

;; Return the list for the comment in TEXT at I, and its end.  Lines that start
;; with ; in the same column are one comment.
(DEFUN PARSE-COMMENT (TEXT I)
  (LET ((KIND (COND ((LINE-START-P TEXT I) '**)
		    (T '*))))
    (COND ((EQL (CHAR TEXT I) #\;)
	   (LET ((COL (COLUMN-AT TEXT I))
		 (LINES NIL))
	     (LOOP
	       (LET* ((E (LINE-END TEXT I))
		      (N (OR (POSITION-IF-NOT #'(LAMBDA (C) (EQL C #\;)) TEXT
					    :START I :END E) E))
		      (N (COND ((AND (< N E) (EQL (CHAR TEXT N) #\Space)) (1+ N))
			       (T N)))
		      (NEXT (POSITION-IF-NOT #'BLANKP TEXT
					     :START (MIN (1+ E) (LENGTH TEXT)))))
		 (PUSH (STRING-RIGHT-TRIM '(#\Space #\Tab #\Return) (SUBSEQ TEXT N E))
		       LINES)
		 (OR (AND NEXT
			  (EQL (CHAR TEXT NEXT) #\;)
			  (EQL COL (COLUMN-AT TEXT NEXT)))
		     (RETURN (VALUES (LIST KIND (JOIN-LINES (NREVERSE LINES))) E)))
		 (SETQ I NEXT)))))
	  (T (LET ((E (OR (BLOCK-END TEXT I)
			  (ERROR "End of file in a comment"))))
	       (VALUES (LIST KIND
			     (JOIN-LINES
			      (SPLIT-LINES
			       (STRING-TRIM '(#\Space #\Tab #\Return #\Newline)
					    (SUBSEQ TEXT (+ I 2) (- E 2))))))
		       E))))))

;; True if ; and #| have their usual meaning
(DEFUN USUAL-COMMENTS-P ()
  (LET ((STANDARD (COPY-READTABLE NIL)))
    (AND (EQ (GET-MACRO-CHARACTER #\;)
	     (GET-MACRO-CHARACTER #\; STANDARD))
	 (EQ (GET-DISPATCH-MACRO-CHARACTER #\# #\|)
	     (GET-DISPATCH-MACRO-CHARACTER #\# #\| STANDARD)))))

;; Read the form in TEXT.  If KEEP is true its comments are in it as lists.
;; The second value is a list of the comments that are not.
(DEFUN READ-WITH-COMMENTS (TEXT KEEP)
  (LET ((*READTABLE* (COPY-READTABLE))
	(REST NIL)
	(TEMPLATE NIL))
    (LABELS ((COMMENT (S I)
	       (MULTIPLE-VALUE-BIND (COMMENT E)
		   (PARSE-COMMENT TEXT I)
		 (DOTIMES (N (- E (FILE-POSITION S)))
		   (READ-CHAR S))
		 (COND (*READ-SUPPRESS* (VALUES))
		       ((AND KEEP (NOT TEMPLATE)) COMMENT)
		       (T (PUSH COMMENT REST)
			  (VALUES)))))
	     ;; CCL reads a backquoted expression as calls of LIST* and so on, so
	     ;; there can't be a comment in it
	     (WRAP (CHAR VALUE)
	       (LET ((OLD (GET-MACRO-CHARACTER CHAR)))
		 (SET-MACRO-CHARACTER
		  CHAR #'(LAMBDA (S C)
			   (LET ((BEFORE TEMPLATE))
			     (SETQ TEMPLATE VALUE)
			     (UNWIND-PROTECT (FUNCALL OLD S C)
			       (SETQ TEMPLATE BEFORE))))))))
      (DECLARE (IGNORABLE #'WRAP))
      (SET-MACRO-CHARACTER #\; #'(LAMBDA (S C)
				   (DECLARE (IGNORE C))
				   (COMMENT S (- (FILE-POSITION S) 1))))
      (SET-DISPATCH-MACRO-CHARACTER
       #\# #\| #'(LAMBDA (S C N)
		   (DECLARE (IGNORE C N))
		   (COMMENT S (- (FILE-POSITION S) 2))))
      ;; The form has been read before.  Don't evaluate anything again.
      (SET-DISPATCH-MACRO-CHARACTER
       #\# #\. #'(LAMBDA (S C N)
		   (DECLARE (IGNORE C N))
		   (READ S T NIL T)
		   '|#.|))
      #+:ccl (WRAP #\` T)
      #+:ccl (WRAP #\, NIL)
      (LET ((X (WITH-INPUT-FROM-STRING (S TEXT)
		 (IGNORE-ERRORS (READ S)))))
	(VALUES X (NREVERSE REST))))))

;; TEXT is that of the form X.  Return the form with its comments in it.  The
;; second value is a list of those that can't be in it, because they are
;; where no list element can be, or X has something that looks like a comment.
(DEFUN ADD-COMMENTS (X TEXT)
  (COND ((NOT (OR (FIND #\; TEXT)
		  (SEARCH "#|" TEXT)))
	 X)
	((NLISTP X)
	 X)
	(T (OR (HAS-COMMENTS X)
	       (MULTIPLE-VALUE-BIND (NEW REST)
		   (READ-WITH-COMMENTS TEXT T)
		 (AND (CONSP NEW)
		      (NOT (COMMENTP (CAR NEW)))
		      ;; The name must be the second element
		      (NOT (AND (CONSP (CDR NEW))
				(COMMENTP (CADR NEW))
				(NOT (MEMBER (CAR NEW) '(PROGN EVAL-WHEN)))))
		      (SAME-CODE X (CODE-OF NEW))
		      (RETURN-FROM ADD-COMMENTS
			(VALUES (COND ((HAS-COMMENTS NEW) NEW)
				      (T X))
				REST)))))
	   (VALUES X (NTH-VALUE 1 (READ-WITH-COMMENTS TEXT NIL))))))

;;; Writing them

(DEFUN WRITE-COMMENT (COMMENT COL S)
  (LET ((FIRST T))
    (DOLIST (LINE (SPLIT-LINES (CADR COMMENT)))
      (OR FIRST
	  (FORMAT S "~%~V,0T" COL))
      (SETQ FIRST NIL)
      (WRITE-STRING (COND ((EQ (CAR COMMENT) '**) ";;")
			  (T ";"))
		    S)
      (OR (STRING= LINE "")
	  (FORMAT S " ~A" LINE)))))

;; COMMENTS as text before a definition
(DEFUN COMMENT-LINES (COMMENTS)
  (WITH-OUTPUT-TO-STRING (S)
    (DOLIST (C COMMENTS)
      (WRITE-COMMENT (LIST '** (CADR C)) 0 S)
      (TERPRI S))))

;; TEXT is a printed form with strings in place of its comments.  MARKS is a list
;; of (string . comment), in order.  Return the text with the comments.
(DEFUN INSERT-COMMENTS (TEXT MARKS)
  (LET ((OUT "")
	(I 0)
	(AFTER-COMMENT NIL))
    (DOLIST (M MARKS)
      (LET* ((MARK (FORMAT NIL "~S" (CAR M)))
	     (P (OR (SEARCH MARK TEXT :START2 I)
		    (ERROR "Comment not found")))
	     (COMMENT (CDR M))
	     (BEFORE (SUBSEQ TEXT I P))
	     (ONLY-WHITE (EVERY #'WHITEP BEFORE))
	     COL AT NEXT)
	(SETQ OUT (CONCATENATE 'STRING OUT BEFORE))
	(SETQ COL (COLUMN-AT OUT (LENGTH OUT)))
	(COND ((AND (EQ (CAR COMMENT) '*)
		    (NOT (AND AFTER-COMMENT ONLY-WHITE)))
	       (SETQ OUT (CONCATENATE 'STRING (STRING-RIGHT-TRIM '(#\Space #\Newline) OUT)
				      "  "))
	       (SETQ AT (COLUMN-AT OUT (LENGTH OUT))))
	      (T (OR (LINE-START-P OUT (LENGTH OUT))
		     (SETQ OUT (CONCATENATE 'STRING
					    (STRING-RIGHT-TRIM '(#\Space) OUT)
					    (STRING #\Newline)
					    (MAKE-STRING COL :INITIAL-ELEMENT #\Space))))
		 (SETQ COMMENT (LIST '** (CADR COMMENT)))
		 (SETQ AT COL)))
	(SETQ OUT (CONCATENATE 'STRING OUT
			       (WITH-OUTPUT-TO-STRING (S)
				 (WRITE-COMMENT COMMENT AT S))))
	(SETQ I (+ P (LENGTH MARK)))
	;; What follows must be on another line
	(SETQ NEXT (OR (POSITION-IF-NOT #'BLANKP TEXT :START I)
		       (LENGTH TEXT)))
	(OR (AND (< NEXT (LENGTH TEXT))
		 (EQL (CHAR TEXT NEXT) #\Newline))
	    (SETQ OUT (CONCATENATE 'STRING OUT (STRING #\Newline)
				   (MAKE-STRING COL :INITIAL-ELEMENT #\Space))))
	(SETQ I NEXT)
	(SETQ AFTER-COMMENT T)))
    (CONCATENATE 'STRING OUT (SUBSEQ TEXT I))))

;; A table for the pretty printer in which our DEFUN and so on are printed like
;; the standard ones
(DEFVAR *SOURCE-DISPATCH* NIL)

(DEFUN SOURCE-DISPATCH ()
  (OR *SOURCE-DISPATCH*
      (LET ((TABLE (COPY-PPRINT-DISPATCH))
	    (SYMS (LIST 'DEFUN 'DEFMACRO)))
	(DO-EXTERNAL-SYMBOLS (SYM "LISPEDIT-DEFINERS")
	  (PUSH SYM SYMS))
	(DOLIST (SYM SYMS)
	  (MULTIPLE-VALUE-BIND (FUNCTION FOUND)
	      (PPRINT-DISPATCH
	       (LIST (FIND-SYMBOL (SYMBOL-NAME SYM) "COMMON-LISP") 'X NIL NIL)
	       TABLE)
	    (AND FOUND
		 (SET-PPRINT-DISPATCH `(CONS (EQL ,SYM)) FUNCTION 0 TABLE))))
	(SETQ *SOURCE-DISPATCH* TABLE))))

;; TEXT is that of the form X.  Some Lisps print an empty parameter list as NIL.
(DEFUN FIX-PARAMETERS (X TEXT)
  (LET ((START (AND TEXT
		    (CONSP X)
		    (CONSP (CDR X))
		    (CONSP (CDDR X))
		    (NULL (CADDR X))
		    (SYMBOLP (CAR X))
		    (MEMBER (CAR X) '(DEFUN DEFMACRO DEFGENERIC DEFTYPE DEFCLASS
				      DEFINE-CONDITION)
			    :TEST #'STRING=)
		    (LET ((*PRINT-PRETTY* NIL))
		      (FORMAT NIL "(~S ~S " (CAR X) (CADR X))))))
    (LET* ((P (AND START (SEARCH START TEXT)))
	   (N (AND P (+ P (LENGTH START)))))
      (COND ((AND N
		  (<= (+ N 3) (LENGTH TEXT))
		  (STRING-EQUAL "NIL" TEXT :START2 N :END2 (+ N 3)))
	     (JOIN-TEXT (SUBSEQ TEXT 0 N) "()" (SUBSEQ TEXT (+ N 3))))
	    (T TEXT)))))

(DEFUN SOURCE-TEXT1 (X CIRCLE COMMENTS)
  (LET ((CIRCLE (OR CIRCLE (CIRCULARP X)))
	(MARKS NIL))
    (COND ((NOT (AND COMMENTS (HAS-COMMENTS X)))
	   (FORM-TEXT X CIRCLE))
	  (T (LET* ((*COMMENTS* T)
		    (CODE (CODE-OF X))
		    ;; They are wide so that the pretty printer starts new lines
		    (MARKED (REPLACE-COMMENTS
			     #'(LAMBDA (C)
				 (LET ((M (FORMAT NIL "@@ comment ~D ~80,,,'@A"
						  (LENGTH MARKS) "")))
				   (PUSH (CONS M C) MARKS)
				   (LIST M)))
			     X))
		    (TEXT (FORM-TEXT MARKED CIRCLE))
		    (RESULT (AND TEXT
				 (IGNORE-ERRORS
				  (INSERT-COMMENTS TEXT (REVERSE MARKS))))))
	       (COND ((AND RESULT
			   (SAME-CODE CODE
				      (IGNORE-ERRORS (READ-FROM-STRING RESULT))))
		      RESULT)
		     ;; Better in another place than lost
		     (T (LET ((TEXT (FORM-TEXT CODE CIRCLE)))
			  (AND TEXT
			       (JOIN-TEXT (STRING #\Newline)
					  (COMMENT-LINES (MAPCAR #'CDR (REVERSE MARKS)))
					  (STRING-LEFT-TRIM '(#\Newline) TEXT)))))))))))

;; Like FORM-TEXT, but for source.  If COMMENTS is NIL, X has only lists that
;; look like comments.
(DEFUN SOURCE-TEXT (X CIRCLE COMMENTS)
  (LET ((*PRINT-PPRINT-DISPATCH* (SOURCE-DISPATCH)))
    (FIX-PARAMETERS X (SOURCE-TEXT1 X CIRCLE COMMENTS))))

;;; The record of definitions, from which MAKEFILE writes the text form of a
;;; package.

;; What defines something, and the kind of it.  Two definitions of the same
;; kind and name replace each other.  DEFUN and DEFMACRO are only for LOAD,
;; because LISPEDIT has its own.
(DEFPARAMETER *DEFINERS*
  '((DEFUN . FUNCTION)
    (DEFMACRO . FUNCTION)
    (DEFGENERIC . FUNCTION)
    (DEFMETHOD . METHOD)
    (DEFVAR . VARIABLE)
    (DEFPARAMETER . VARIABLE)
    (DEFCONSTANT . VARIABLE)
    (DEFINE-SYMBOL-MACRO . VARIABLE)
    (DEFSTRUCT . TYPE)
    (DEFCLASS . TYPE)
    (DEFINE-CONDITION . TYPE)
    (DEFTYPE . TYPE)
    (DEFSETF . SETF)
    (DEFINE-SETF-EXPANDER . SETF)
    (DEFINE-MODIFY-MACRO . FUNCTION)
    (DEFINE-COMPILER-MACRO . COMPILER-MACRO)
    (DEFINE-METHOD-COMBINATION . METHOD-COMBINATION)
    (DECLAIM . DECLAIM)))

;; FIRST is the number of the first definition, and LAST that of the latest
;; one that changed it.
(COMMON-LISP:DEFSTRUCT EDDEF
  KIND NAME PACKAGE
  FORM			; with comments
  CODE			; without
  LITERAL		; true if FORM only has lists that look like comments
  FIRST LAST
  SAVED			; the edit saved by EDITD
  ;; The file that it belongs to; NIL if it is new; :NONE if it was removed from
  ;; its file; :MADE if it was made by some other form in a file
  FILE
  LEAD AFTER)		; text of comments before and after it, or NIL

(DEFVAR *DEFINITIONS* (MAKE-HASH-TABLE :TEST 'EQUAL))
(DEFVAR *DEFINITION-COUNT* 0)

;; The kind of what the form X defines, or NIL.  The name of the definer
;; counts, not its package.
(DEFUN DEFINER-KIND (X)
  (AND (CONSP X)
       (SYMBOLP (CAR X))
       (CDR (ASSOC (CAR X) *DEFINERS* :TEST #'STRING=))))

(DEFUN DEFINED-NAME (FORM)
  (COND ((EQ (DEFINER-KIND FORM) 'DECLAIM) NIL)
	((AND (STRING= (CAR FORM) 'DEFSTRUCT)
	      (CONSP (CADR FORM)))
	 (CAADR FORM))
	(T (CADR FORM))))

;; The qualifiers and specializers of the DEFMETHOD form FORM
(DEFUN METHOD-KEY (FORM)
  (DO ((L (CDDR FORM) (CDR L))
       (QUALIFIERS NIL (CONS (CAR L) QUALIFIERS)))
      ((LISTP (CAR L))
       (LIST (REVERSE QUALIFIERS)
	     (MAPCAR #'(LAMBDA (P)
			 (COND ((CONSP P) (CADR P))
			       (T T)))
		     (LDIFF (CAR L)
			    (MEMBER-IF #'(LAMBDA (P)
					   (MEMBER P LAMBDA-LIST-KEYWORDS))
				       (CAR L))))))))

(DEFUN DEFINITION-KEY (FORM)
  (LET ((KIND (DEFINER-KIND FORM)))
    (CASE KIND
      (DECLAIM (LIST KIND (CDR FORM)))
      (METHOD (LIST* KIND (CADR FORM) (METHOD-KEY FORM)))
      (T (LIST KIND (DEFINED-NAME FORM))))))

;; The package with which a definition is saved.  That is the home of its name,
;; but a method often belongs to a function from elsewhere.
(DEFUN DEFINITION-PACKAGE (KIND NAME)
  (LET ((HOME (AND (NOT (MEMBER KIND '(METHOD DECLAIM)))
		   (SYMBOL-PACKAGE (COND ((CONSP NAME) (CADR NAME))
					 (T NAME))))))
    (COND ((OR (NULL HOME)
	       (EQ HOME (FIND-PACKAGE "COMMON-LISP")))
	   *PACKAGE*)
	  (T HOME))))

;; The comments, as text, that were read before the form that is being loaded.
;; The next definition gets them.  NIL if nothing is being loaded.
;; *LAST-DEFINITION* is the one that was recorded last.
(DEFVAR *LEAD* NIL)
(DEFVAR *LAST-DEFINITION* NIL)
;; While a form is loaded: the definitions recorded by it, latest first, and the
;; value for EDUNIT-DEFS.
(DEFVAR *LOADING* NIL)
(DEFVAR *RECORDED* NIL)
(DEFVAR *UNIT-DEFS* NIL)

;; Record the form FORM, which has been evaluated.  A new definition of
;; something keeps its place.  The editor itself is not recorded.
(DEFUN RECORD-DEFINITION (FORM)
  (LET* ((CODE (CODE-OF FORM))
	 (KIND (DEFINER-KIND CODE))
	 (NAME (DEFINED-NAME CODE))
	 (KEY (DEFINITION-KEY CODE))
	 (D (GETHASH KEY *DEFINITIONS*))
	 (PKG (DEFINITION-PACKAGE KIND NAME)))
    (COND ((NOT (EQ PKG (FIND-PACKAGE "LISPEDIT")))
	   (COND ((NULL D)
		  (INCF *DEFINITION-COUNT*)
		  (SETQ D (MAKE-EDDEF :KIND KIND :NAME NAME :PACKAGE PKG
				      :FIRST *DEFINITION-COUNT*
				      :LAST *DEFINITION-COUNT*))
		  (SETF (GETHASH KEY *DEFINITIONS*) D))
		 ((NOT (AND (STRING= (CAR CODE) (CAR (EDDEF-CODE D)))
			    (SAME-CODE (CDR CODE) (CDR (EDDEF-CODE D)))))
		  (SETF (EDDEF-LAST D) (INCF *DEFINITION-COUNT*))
		  ;; Now it is different from what is made by the file
		  (AND (NOT *LOADING*)
		       (EQ (EDDEF-FILE D) ':MADE)
		       (SETF (EDDEF-FILE D) NIL))))
	   (SETF (EDDEF-FORM D) FORM
		 (EDDEF-CODE D) CODE
		 (EDDEF-LITERAL D) (NOT *COMMENTS*))
	   ;; Keep the comments if it was not loaded
	   (COND (*LEAD*
		  (SETF (EDDEF-LEAD D) *LEAD*
			(EDDEF-AFTER D) NIL)
		  (SETQ *LEAD* "")))
	   (PUSH D *RECORDED*)
	   (SETQ *LAST-DEFINITION* D)))
    ;; The source of a function that is now something else
    (AND (EQ KIND 'FUNCTION)
	 (SYMBOLP NAME)
	 (NOT (MEMBER (CAR CODE) '(DEFUN DEFMACRO) :TEST #'STRING=))
	 (REMPROP NAME 'FNCELL))
    NAME))

;; True if SYM is a symbol of COMMON-LISP.  It may have another home package,
;; such as CLOS in CLISP.
(DEFUN STANDARDP (SYM)
  (EQ SYM (FIND-SYMBOL (SYMBOL-NAME SYM) "COMMON-LISP")))

;; Record what the form X defined, if it used a standard definer.  Ours have
;; already done it.
(DEFUN RECORD-STANDARD (X)
  (COND ((AND (DEFINER-KIND X)
	      (STANDARDP (CAR X)))
	 (LET ((NAME (CADR X)))
	   (CASE (CAR X)
	     (COMMON-LISP:DEFUN
	      (COND ((CONSP NAME)
		     (SETF (GET (CADR NAME) 'SETF-FNCELL) (CONS 'LAMBDA (CDDR X))))
		    (T (SETF (GET NAME 'FNCELL) (CONS 'LAMBDA (CDDR X))))))
	     (COMMON-LISP:DEFMACRO
	      (SETF (GET NAME 'FNCELL) (CONS 'MACRO (CDDR X))))))
	 (RECORD-DEFINITION X)))
  NIL)

;; True if the source of NAME only has lists that look like comments
(DEFUN LITERALP (KIND NAME)
  (LET ((D (GETHASH (LIST KIND NAME) *DEFINITIONS*)))
    (AND D
	 (EDDEF-LITERAL D))))

;; The variable SYM was given the value VAL with EDITV, so that is now its
;; definition.
(DEFUN RECORD-VALUE (SYM VAL)
  (LET* ((OLD (GETHASH (LIST 'VARIABLE SYM) *DEFINITIONS*))
	 (FORM (AND OLD (EDDEF-CODE OLD)))
	 (*COMMENTS* (NOT (HAS-COMMENTS VAL))))
    (AND OLD
	 (RECORD-DEFINITION
	  (LIST* (CAR FORM) SYM (LIST 'QUOTE (EDCOPY VAL)) (CDDDR FORM))))))

;;; Files.  For each file that was loaded or written, its whole text is kept in
;;; units, one for each form in it.  So SAVEFILES can write a file again with
;;; only those definitions replaced that have changed.

(COMMON-LISP:DEFSTRUCT EDFILE
  PATH FORMAT			; FORMAT is the :EXTERNAL-FORMAT
  UNITS
  FOOT)				; the text after the last one

(COMMON-LISP:DEFSTRUCT EDUNIT
  (GAP "")			; the text before the form
  (TEXT "")			; that of the form
  (AFTER "")			; a comment behind it
  FORM				; with comments
  REST				; comments in TEXT that are not in FORM
  IN OUT			; the packages before and after it
  ;; ((definition . source) ...).  Source is the part of FORM that made the
  ;; definition, as it was then.
  DEFS)

(DEFVAR *FILES* (MAKE-HASH-TABLE :TEST 'EQUAL))

(DEFUN FILE-PATH (FNAME)
  (NAMESTRING (TRUENAME FNAME)))

;; FILE, which was just loaded or written, replaces what was known about it.  If
;; it was LOADED, a definition belongs only to the last unit that made it.
;; Others, also those in other files, are left as they are from then on.
(DEFUN REGISTER-FILE (FILE LOADED)
  (LET* ((PATH (EDFILE-PATH FILE))
	 (OLD (GETHASH PATH *FILES*))
	 (OWNERS (MAKE-HASH-TABLE :TEST 'EQ)))
    (DOLIST (U (EDFILE-UNITS FILE))
      (DOLIST (P (EDUNIT-DEFS U))
	(SETF (GETHASH (CAR P) OWNERS) U)
	(SETF (EDDEF-FILE (CAR P)) PATH)))
    (FLET ((DISOWN (U)
	     (SETF (EDUNIT-DEFS U)
		   (REMOVE-IF #'(LAMBDA (P)
				  (LET ((OWNER (GETHASH (CAR P) OWNERS)))
				    (AND OWNER
					 (NOT (EQ OWNER U)))))
			      (EDUNIT-DEFS U)))))
      ;; What is not in the file any more was removed from it on purpose
      (AND OLD
	   (DOLIST (U (EDFILE-UNITS OLD))
	     (DOLIST (P (EDUNIT-DEFS U))
	       (AND (NOT (GETHASH (CAR P) OWNERS))
		    (EQUAL PATH (EDDEF-FILE (CAR P)))
		    (SETF (EDDEF-FILE (CAR P)) ':NONE)))))
      (SETF (GETHASH PATH *FILES*) FILE)
      (AND LOADED
	   (MAPHASH #'(LAMBDA (K F)
			(DECLARE (IGNORE K))
			(MAPC #'DISOWN (EDFILE-UNITS F)))
		    *FILES*)))
    FILE))

;; Evaluate the form X read from a file, and record what it defines.  SOURCE is
;; the same with comments.
(DEFUN LOAD-FORM (X SOURCE)
  (COND ((AND (CONSP X)
	      (OR (EQ (CAR X) 'PROGN)
		  (AND (EQ (CAR X) 'EVAL-WHEN)
		       (CONSP (CDR X))
		       (LISTP (CADR X)))))
	 (LET ((FORMS (COND ((EQ (CAR X) 'PROGN) (CDR X))
			    ((INTERSECTION '(:EXECUTE EVAL) (CADR X)) (CDDR X))))
	       (VALUE NIL)
	       (N (COND ((EQ (CAR X) 'PROGN) 1)
			(T 2))))
	   ;; FORMS are the elements of SOURCE that are not comments
	   (AND FORMS
		(DOLIST (S SOURCE)
		  (COND ((AND *COMMENTS* (COMMENTP S))
			 (SETQ *LEAD* (CONCATENATE 'STRING *LEAD*
						   (COMMENT-LINES (LIST S)))))
			((> N 0) (DECF N))
			(T (SETQ VALUE (LOAD-FORM (POP FORMS) S))))))
	   VALUE))
	(T (LET* ((OURS (AND (DEFINER-KIND X)
			     (MEMBER (SYMBOL-PACKAGE (CAR X))
				     (LIST (FIND-PACKAGE "LISPEDIT")
					   (FIND-PACKAGE "LISPEDIT-DEFINERS")))))
		  (*RECORDED* NIL)
		  ;; Ours remove the comments themselves
		  (VALUE (EVAL (COND (OURS SOURCE)
				     (T X)))))
	     (OR OURS
		 (RECORD-STANDARD SOURCE))
	     (AND *RECORDED*
		  (DEFINER-KIND X)
		  (PUSH (CONS (POP *RECORDED*) SOURCE) *UNIT-DEFS*))
	     (DOLIST (D *RECORDED*)
	       (SETF (EDDEF-FILE D) ':MADE))
	     (DOLIST (P *UNIT-DEFS*)
	       (SETF (EDDEF-FILE (CAR P)) *LOADING*))
	     VALUE))))

;; Return the comments in TEXT from I on, as text, and the position of what
;; follows them.
(DEFUN LEADING-COMMENTS (TEXT I)
  (LET ((START NIL)
	(END (LENGTH TEXT)))
    (LOOP
      (SETQ I (OR (POSITION-IF-NOT #'WHITEP TEXT :START I) END))
      (LET ((E (COND ((EQL I END) NIL)
		     ((EQL (CHAR TEXT I) #\;) (LINE-END TEXT I))
		     ((AND (< (1+ I) END)
			   (STRING= "#|" TEXT :START2 I :END2 (+ I 2)))
		      (BLOCK-END TEXT I)))))
	(OR E (RETURN))
	(OR START (SETQ START I))
	(SETQ I E)))
    (VALUES (COND (START
		   (LET* ((E (1+ (POSITION-IF-NOT #'WHITEP TEXT :END I :FROM-END T))))
		     ;; Keep an empty line after them
		     (JOIN-TEXT (SUBSEQ TEXT START E)
				(STRING #\Newline)
				(COND ((> (COUNT #\Newline TEXT :START E :END I) 1)
				       (STRING #\Newline))))))
		  (T ""))
	    I)))

;; True if the feature expression X holds
(DEFUN FEATURE-P (X)
  (COND ((NLISTP X) (MEMBER X *FEATURES*))
	((STRING= (CAR X) "NOT") (NOT (FEATURE-P (CADR X))))
	((STRING= (CAR X) "AND") (EVERY #'FEATURE-P (CDR X)))
	(T (SOME #'FEATURE-P (CDR X)))))

;; If there is a form at I in TEXT that #+ or #- makes the reader skip, return
;; the position after it, else NIL
(DEFUN SKIPPED-FORM-END (TEXT I)
  (AND (< (+ I 2) (LENGTH TEXT))
       (EQL (CHAR TEXT I) #\#)
       (FIND (CHAR TEXT (1+ I)) "+-")
       (IGNORE-ERRORS
	(MULTIPLE-VALUE-BIND (FEATURE P)
	    (LET ((*PACKAGE* (FIND-PACKAGE "KEYWORD")))
	      (READ-FROM-STRING TEXT T NIL :START (+ I 2) :PRESERVE-WHITESPACE T))
	  (AND (EQ (NOT (FEATURE-P FEATURE))
		   (EQL (CHAR TEXT (1+ I)) #\+))
	       (LET ((*READ-SUPPRESS* T))
		 (NTH-VALUE 1 (READ-FROM-STRING TEXT T NIL :START P
						:PRESERVE-WHITESPACE T))))))))

(DEFUN READ-ALL (S)
  (WITH-OUTPUT-TO-STRING (OUT)
    (LET ((BUFFER (MAKE-STRING 4096)))
      (LOOP
	(LET ((N (READ-SEQUENCE BUFFER S)))
	  (AND (EQL N 0)
	       (RETURN))
	  (WRITE-STRING BUFFER OUT :END N))))))

;; Like COMMON-LISP:LOAD, but only for source files.  Definitions are recorded
;; with their comments, even if the file uses the standard DEFUN, DEFVAR and
;; so on.
(DEFUN LOAD (FNAME &KEY VERBOSE PRINT (IF-DOES-NOT-EXIST :ERROR)
		   (EXTERNAL-FORMAT :DEFAULT))
  (WITH-OPEN-FILE (S FNAME :DIRECTION :INPUT
		     :IF-DOES-NOT-EXIST (AND IF-DOES-NOT-EXIST :ERROR)
		     :EXTERNAL-FORMAT EXTERNAL-FORMAT)
    (PROG (TEXT EXP VALUE START USUAL MOVED UNITS IN
	   (POS 0)
	   (END 0)			; of the last unit
	   (*LOADING* (AND S (FILE-PATH FNAME)))
	   (*RECORDED* NIL)
	   (*UNIT-DEFS* NIL)
	   ;; IN-PACKAGE in the file must not have any effect afterwards
	   (*PACKAGE* *PACKAGE*)
	   (*READTABLE* *READTABLE*)
	   (*COMMENTS* T)
	   (*LEAD* "")
	   (*LAST-DEFINITION* NIL))
     (OR S
	 (RETURN NIL))
     (AND VERBOSE
	  (FORMAT T "~&;; Loading ~A~%" FNAME))
     (SETQ TEXT (READ-ALL S))
     LOOP
     (SETQ START POS)
     (SETQ USUAL (USUAL-COMMENTS-P))
     (COND (USUAL
	    (LOOP
	      (MULTIPLE-VALUE-BIND (LEAD NEXT)
		  (LEADING-COMMENTS TEXT START)
		(SETQ *LEAD* (CONCATENATE 'STRING *LEAD* LEAD))
		(SETQ START NEXT)
		(SETQ NEXT (SKIPPED-FORM-END TEXT START))
		(OR NEXT (RETURN))
		(SETQ START NEXT)))))
     ;; S itself can't occur in the file
     (MULTIPLE-VALUE-SETQ (EXP POS)
       (READ-FROM-STRING TEXT NIL S :START START :PRESERVE-WHITESPACE T))
     (COND ((EQ EXP S)
	    ;; Comments at the end of the file
	    (AND *LAST-DEFINITION*
		 (STRING/= *LEAD* "")
		 (SETF (EDDEF-AFTER *LAST-DEFINITION*)
		       (JOIN-TEXT (OR (EDDEF-AFTER *LAST-DEFINITION*)
				      (STRING #\Newline))
				  *LEAD*)))
	    (AND MOVED
		 (WARN "LOAD had to put these comments before the definition that they are in:~
~{~%  ~A~}"
		       (MAPCAR #'CADR (REVERSE MOVED))))
	    (REGISTER-FILE (MAKE-EDFILE :PATH *LOADING* :FORMAT EXTERNAL-FORMAT
					:UNITS (NREVERSE UNITS)
					:FOOT (SUBSEQ TEXT END))
			   T)
	    (RETURN T)))
     (SETQ IN *PACKAGE*)
     (SETQ *UNIT-DEFS* NIL)
     (MULTIPLE-VALUE-BIND (SOURCE REST)
	 (COND (USUAL (ADD-COMMENTS EXP (SUBSEQ TEXT START POS)))
	       (T EXP))
       (SETQ *LEAD* (CONCATENATE 'STRING *LEAD* (COMMENT-LINES REST)))
       (SETQ MOVED (REVAPPEND REST MOVED))
       (LET ((LAST *LAST-DEFINITION*)
	     ;; Lists in the code itself may look like comments
	     (*COMMENTS* (NOT (HAS-COMMENTS EXP)))
	     (FORM-END POS))
	 (SETQ VALUE (LOAD-FORM EXP SOURCE))
	 ;; A comment after it on the same line
	 (LET ((P (POSITION-IF-NOT #'BLANKP TEXT :START POS)))
	   (COND ((AND USUAL P
		       (NOT (EQ LAST *LAST-DEFINITION*))
		       (EQL (CHAR TEXT P) #\;))
		  (SETF (EDDEF-AFTER *LAST-DEFINITION*)
			(JOIN-TEXT "  " (SUBSEQ TEXT P (LINE-END TEXT P))
				   (STRING #\Newline)))
		  (SETQ POS (LINE-END TEXT P)))))
	 (PUSH (MAKE-EDUNIT :GAP (SUBSEQ TEXT END START)
			    :TEXT (SUBSEQ TEXT START FORM-END)
			    :AFTER (SUBSEQ TEXT FORM-END POS)
			    :FORM SOURCE :REST REST
			    :IN IN :OUT *PACKAGE*
			    :DEFS (REVERSE *UNIT-DEFS*))
	       UNITS)
	 (SETQ END POS)))
     (AND PRINT
	  (FORMAT T "~&~S~%" VALUE))
     (GO LOOP))))

;; The macros in LISPEDIT-DEFINERS
(DOLIST (D *DEFINERS*)
  (LET ((STANDARD (CAR D)))
    (OR (MEMBER STANDARD '(DEFUN DEFMACRO))
	(LET ((OURS (INTERN (SYMBOL-NAME STANDARD) "LISPEDIT-DEFINERS")))
	  (EXPORT OURS "LISPEDIT-DEFINERS")
	  (SETF (MACRO-FUNCTION OURS)
		(LET ((STANDARD STANDARD))
		  #'(LAMBDA (FORM ENV)
		      (DECLARE (IGNORE ENV))
		      (LET ((X (CONS STANDARD (CDR FORM))))
			`(PROGN ,(CODE-OF X)
				(RECORD-DEFINITION ',X))))))))))

;; Make the editor available in the package PKG, with all of the definers that
;; record what they define in place of the standard ones.
(DEFUN USE-LISPEDIT (&OPTIONAL (PKG *PACKAGE*))
  (LET ((SYMS (LIST 'DEFUN 'DEFMACRO 'LOAD)))
    (DO-EXTERNAL-SYMBOLS (SYM "LISPEDIT-DEFINERS")
      (PUSH SYM SYMS))
    (SHADOWING-IMPORT SYMS PKG)
    (USE-PACKAGE "LISPEDIT" PKG)))

;; The symbol to write for the definer STANDARD in the package PKG: what the
;; name means there, if that is one of ours or the standard one.
(DEFUN DEFINER-IN (STANDARD PKG)
  (LET ((SYM (FIND-SYMBOL (SYMBOL-NAME STANDARD) PKG)))
    (COND ((AND SYM
		(OR (STANDARDP SYM)
		    (MEMBER (SYMBOL-PACKAGE SYM)
			    (MAPCAR #'FIND-PACKAGE
				    '("LISPEDIT" "LISPEDIT-DEFINERS")))))
	   SYM)
	  (T STANDARD))))

;; The form to write for the definition D, or NIL if it does not exist any more
(DEFUN DEFINITION-FORM (D)
  (LET* ((NAME (EDDEF-NAME D))
	 (FORM (EDDEF-FORM D))
	 (SYM (COND ((CONSP NAME) (CADR NAME))
		    (T NAME))))
    (CASE (EDDEF-KIND D)
      (FUNCTION
       (COND ((NOT (FBOUNDP NAME))
	      (SETQ FORM NIL))
	     ((MEMBER (CAR FORM) '(DEFUN DEFMACRO) :TEST #'STRING=)
	      ;; The property list has the latest source
	      (SETQ FORM (OR (SOURCE-FORM SYM (COND ((CONSP NAME) 'SETF)
						    ((IS-MACRO SYM) 'MACRO)
						    (T 'LAMBDA)))
			     FORM)))))
      (METHOD
       (OR (AND (FBOUNDP NAME)
		(TYPEP (FDEFINITION NAME) 'GENERIC-FUNCTION))
	   (SETQ FORM NIL))))
    (AND FORM
	 (CONS (DEFINER-IN (CAR FORM) (EDDEF-PACKAGE D))
	       (CDR FORM)))))

;; All symbols in X
(DEFUN SYMBOLS-IN (X)
  (LET ((SYMS (MAKE-HASH-TABLE :TEST 'EQ))
	(RESULT NIL))
    (MAP-CELLS #'(LAMBDA (X)
		   (DOLIST (A (LIST (CAR X) (CDR X)))
		     (COND ((AND A
				 (SYMBOLP A)
				 (NOT (GETHASH A SYMS)))
			    (SETF (GETHASH A SYMS) T)
			    (PUSH A RESULT)))))
	       X)
    (NREVERSE RESULT)))

(DEFUN PLAIN-DEFINITION-P (D)
  (AND (MEMBER (EDDEF-KIND D) '(FUNCTION METHOD))
       (NOT (STRING= (CAR (EDDEF-FORM D)) 'DEFMACRO))))

;; The definitions of the package PKG in the order in which to write them.
;; That is the order in which they were first made.  But if one was changed
;; after others that come later were made, it may need these to be loaded, so
;; those that occur in it are put before it.  Functions are needed only by
;; what runs during loading, so not by other functions.
(DEFUN ORDERED-DEFINITIONS (PKG)
  (LET ((DONE (MAKE-HASH-TABLE :TEST 'EQ))
	(ALL NIL)
	(RESULT NIL))
    (MAPHASH #'(LAMBDA (KEY D)
		 (DECLARE (IGNORE KEY))
		 (AND (EQ PKG (EDDEF-PACKAGE D))
		      (PUSH D ALL)))
	     *DEFINITIONS*)
    (LABELS ((VISIT (D RUNS)
	       (COND ((NOT (GETHASH D DONE))
		      (SETF (GETHASH D DONE) T)
		      (LET ((RUNS (OR RUNS (NOT (PLAIN-DEFINITION-P D)))))
			(DOLIST (SYM (SYMBOLS-IN (CDR (DEFINITION-FORM D))))
			  (DOLIST (KIND '(TYPE VARIABLE FUNCTION))
			    (LET ((N (GETHASH (LIST KIND SYM) *DEFINITIONS*)))
			      (AND N
				   (EQ PKG (EDDEF-PACKAGE N))
				   (< (EDDEF-FIRST D) (EDDEF-FIRST N) (EDDEF-LAST D))
				   (OR RUNS (NOT (PLAIN-DEFINITION-P N)))
				   (VISIT N RUNS))))))
		      (PUSH D RESULT)))))
      (DOLIST (D (SORT ALL #'< :KEY #'EDDEF-FIRST))
	(VISIT D NIL)))
    (NREVERSE RESULT)))

;; Call FUNCTION with the names of the functions made by the DEFSTRUCT D
(DEFUN STRUCT-FUNCTIONS (D FUNCTION)
  (LET* ((NAME (EDDEF-NAME D))
	 (SPEC (CADR (EDDEF-CODE D)))
	 (OPTIONS (MAPCAR #'(LAMBDA (O)
			      (COND ((CONSP O) O)
				    (T (LIST O))))
			  (AND (CONSP SPEC) (CDR SPEC))))
	 (CONC (ASSOC :CONC-NAME OPTIONS))
	 (PREFIX (COND (CONC (STRING (OR (CADR CONC) "")))
		       (T (FORMAT NIL "~A-" NAME)))))
    (LABELS ((ADD (&REST PARTS)
	       (LET ((SYM (FIND-SYMBOL (APPLY #'CONCATENATE 'STRING
					      (MAPCAR #'STRING PARTS))
				       (EDDEF-PACKAGE D))))
		 (COND (SYM (FUNCALL FUNCTION SYM)
			    (FUNCALL FUNCTION (LIST 'SETF SYM))))))
	     (SLOTS (D)
	       (LET* ((FORM (EDDEF-CODE D))
		      (INCLUDE (AND (CONSP (CADR FORM))
				    (FIND-IF #'(LAMBDA (O)
						 (AND (CONSP O)
						      (EQ (CAR O) :INCLUDE)))
					     (CDADR FORM))))
		      (PARENT (AND INCLUDE
				   (GETHASH (LIST 'TYPE (CADR INCLUDE))
					    *DEFINITIONS*))))
		 (AND PARENT (SLOTS PARENT))
		 (DOLIST (SLOT (CDDR FORM))
		   (OR (STRINGP SLOT)
		       (ADD PREFIX (COND ((CONSP SLOT) (CAR SLOT))
					 (T SLOT))))))))
      (ADD "MAKE-" NAME)
      (ADD "COPY-" NAME)
      (ADD NAME "-P")
      (DOLIST (O OPTIONS)
	(AND (MEMBER (CAR O) '(:CONSTRUCTOR :COPIER :PREDICATE))
	     (CADR O)
	     (ADD (CADR O))))
      (SLOTS D))))

;; The names of the functions that the definition D makes besides its own
(DEFUN IMPLIED-FUNCTIONS (D)
  (LET ((FORM (EDDEF-CODE D))
	(NAME (EDDEF-NAME D))
	(FNS NIL))
    (COND ((EQ (EDDEF-KIND D) 'METHOD)
	   (PUSH NAME FNS))
	  ((MEMBER (CAR FORM) '(DEFCLASS DEFINE-CONDITION) :TEST #'STRING=)
	   (DOLIST (SLOT (CADDDR FORM))
	     (AND (CONSP SLOT)
		  (DO ((L (CDR SLOT) (CDDR L)))
		      ((NULL L))
		    (CASE (CAR L)
		      ((:READER :WRITER) (PUSH (CADR L) FNS))
		      (:ACCESSOR (PUSH (CADR L) FNS)
				 (PUSH (LIST 'SETF (CADR L)) FNS)))))))
	  ((STRING= (CAR FORM) 'DEFSTRUCT)
	   (STRUCT-FUNCTIONS D #'(LAMBDA (FN) (PUSH FN FNS)))))
    FNS))

;; The recorded definitions that SPEC means, in order.  It is a name, or a list
;; that starts like the definition: (DEFSTRUCT name), (DEFMETHOD name), or
;; (DEFMETHOD name qualifier ... (class ...)) for a single method.
(DEFUN FIND-DEFINITIONS (SPEC)
  (LET* ((KIND (DEFINER-KIND SPEC))
	 (KEY (COND ((EQ KIND 'DECLAIM) (DEFINITION-KEY SPEC))
		    ((AND (EQ KIND 'METHOD) (CDDR SPEC))
		     (LIST KIND (CADR SPEC)
			   (BUTLAST (CDDR SPEC))
			   (CAR (LAST SPEC))))))
	 (NAME (COND (KIND (CADR SPEC))
		     (T SPEC)))
	 (FOUND NIL))
    (MAPHASH #'(LAMBDA (K D)
		 (AND (COND (KEY (EQUAL K KEY))
			    (T (AND (EQUAL NAME (EDDEF-NAME D))
				    (NOT (EQ (EDDEF-KIND D) 'DECLAIM))
				    (OR (NULL KIND)
					(EQ KIND (EDDEF-KIND D))))))
		      (PUSH D FOUND)))
	     *DEFINITIONS*)
    (SORT FOUND #'< :KEY #'EDDEF-FIRST)))

;; A list for FIND-DEFINITIONS that means only D
(DEFUN DEFINITION-SPEC (D)
  (LET ((CODE (EDDEF-CODE D)))
    (CASE (EDDEF-KIND D)
      (DECLAIM CODE)
      (METHOD (LET ((KEY (METHOD-KEY CODE)))
		(APPEND (LIST (CAR CODE) (CADR CODE)) (CAR KEY) (CDR KEY))))
      (T (LIST (CAR CODE) (EDDEF-NAME D))))))

;; Make the method D undefined
(DEFUN UNDEFINE-METHOD (D)
  (LET ((KEY (METHOD-KEY (EDDEF-CODE D)))
	(NAME (EDDEF-NAME D)))
    (AND (FBOUNDP NAME)
	 (TYPEP (FDEFINITION NAME) 'GENERIC-FUNCTION)
	 (LET ((M (IGNORE-ERRORS
		   (FIND-METHOD (FDEFINITION NAME) (CAR KEY)
				(MAPCAR #'(LAMBDA (S)
					    (COND ((CONSP S)
						   (LIST 'EQL (EVAL (CADR S))))
						  (T (FIND-CLASS S))))
					(CADR KEY))
				NIL))))
	   (AND M
		(REMOVE-METHOD (FDEFINITION NAME) M))))))

;; Forget the definitions that SPEC means, so that MAKEFILE does not write
;; them.  Functions, methods and variables are also made undefined.  Returns
;; SPEC, or NIL if there are none.
(DEFUN DELDEF (SPEC)
  (LET ((FOUND (FIND-DEFINITIONS SPEC)))
    (DOLIST (D FOUND)
      (LET ((NAME (EDDEF-NAME D)))
	(REMHASH (DEFINITION-KEY (EDDEF-CODE D)) *DEFINITIONS*)
	(CASE (EDDEF-KIND D)
	  (METHOD (UNDEFINE-METHOD D))
	  (FUNCTION
	   (MULTIPLE-VALUE-BIND (SYM FNCELL)
	       (FUNCTION-PLACE NAME)
	     (REMPROP SYM FNCELL))
	   (FMAKUNBOUND NAME))
	  (VARIABLE
	   (OR (CONSTANTP NAME)
	       (MAKUNBOUND NAME))))))
    (AND FOUND SPEC)))

(DEFUN EDSAY (&REST PARTS)
  (DOLIST (P PARTS)
    (PRINC P *QUERY-IO*))
  (TERPRI *QUERY-IO*))

;; Ask a question that is answered by Y or N.  Y-OR-N-P ignores input that is
;; already there in some Lisps.
(DEFUN EDASK (QUESTION)
  (LOOP
    (FORMAT *QUERY-IO* "~&~A (Y or N) " QUESTION)
    (FINISH-OUTPUT *QUERY-IO*)
    (LET ((ANSWER (STRING-TRIM " " (READ-LINE *QUERY-IO*))))
      (COND ((STRING= ANSWER ""))
	    ((CHAR-EQUAL (CHAR ANSWER 0) #\Y) (RETURN T))
	    ((CHAR-EQUAL (CHAR ANSWER 0) #\N) (RETURN NIL))))))

;; Let the user choose one of the definitions DS.  Returns NIL if none is chosen.
(DEFUN CHOOSE-DEFINITION (DS)
  (COND ((NULL (CDR DS)) (CAR DS))
	(T (LET ((N 0))
	     (DOLIST (D DS)
	       (FORMAT *QUERY-IO* "~D  ~S~%" (INCF N) (DEFINITION-SPEC D)))
	     (PRINC "WHICH ONE? " *QUERY-IO*)
	     (FINISH-OUTPUT *QUERY-IO*)
	     (LET ((ANSWER (READ *QUERY-IO*)))
	       (AND (INTEGERP ANSWER)
		    (<= 1 ANSWER N)
		    (NTH (1- ANSWER) DS)))))))

;; Evaluate the definition FORM.  If that signals an error that can be
;; continued, such as for a changed structure in SBCL, ask.  Returns true, or NIL
;; if there was an error.
(DEFUN EVAL-DEFINITION (FORM)
  (LET ((OUTER (COMPUTE-RESTARTS)))
    (BLOCK NIL
      (HANDLER-BIND
	  ((ERROR #'(LAMBDA (C)
		      (LET ((R (FIND-RESTART 'CONTINUE C)))
			(EDSAY "ERROR: " C)
			(COND ((AND R
				    (NOT (MEMBER R OUTER))
				    (EDASK "DEFINE IT ANYWAY?"))
			       (INVOKE-RESTART R))
			      (T (RETURN NIL)))))))
	(EVAL FORM)
	T))))

;; The definitions that use the structure D: structures that include it, and
;; functions and methods in which it, or a function made by it, occurs.
(DEFUN STRUCT-USERS (D)
  (LET ((NAMES (CONS (EDDEF-NAME D) (IMPLIED-FUNCTIONS D)))
	(USERS NIL)
	(ALL NIL))
    (MAPHASH #'(LAMBDA (KEY U)
		 (DECLARE (IGNORE KEY))
		 (PUSH U ALL))
	     *DEFINITIONS*)
    (DOLIST (U (SORT ALL #'< :KEY #'EDDEF-FIRST))
      (LET ((CODE (EDDEF-CODE U)))
	(COND ((EQ U D))
	      ((STRING= (CAR CODE) 'DEFSTRUCT)
	       (COND ((AND (CONSP (CADR CODE))
			   (MEMBER-IF #'(LAMBDA (O)
					  (AND (CONSP O)
					       (EQ (CAR O) :INCLUDE)
					       (MEMBER (CADR O) NAMES)))
				      (CDADR CODE)))
		      (PUSH U USERS)
		      (SETQ NAMES (APPEND (LIST (EDDEF-NAME U))
					  (IMPLIED-FUNCTIONS U)
					  NAMES)))))
	      ((AND (MEMBER (EDDEF-KIND U) '(FUNCTION METHOD))
		    (INTERSECTION NAMES (SYMBOLS-IN (CDR CODE))))
	       (PUSH U USERS)))))
    (NREVERSE USERS)))

;; Evaluate the definition D again, because compiled code may depend on
;; something that has changed.
(DEFUN DEFINE-AGAIN (D)
  (LET* ((*PACKAGE* (EDDEF-PACKAGE D))
	 (*COMMENTS* (NOT (EDDEF-LITERAL D)))
	 (FORM (CODE-OF (DEFINITION-FORM D))))
    (COND (FORM
	   (EDSAY "DEFINED AGAIN: " (PRIN1-TO-STRING (DEFINITION-SPEC D)))
	   (EVAL-DEFINITION
	    (CONS (FIND-SYMBOL (SYMBOL-NAME (CAR FORM)) "COMMON-LISP")
		  (CDR FORM)))))))

;; Make the form NEW, which is the result of editing the definition D, the
;; definition.  Returns NIL if that is not possible.
(DEFUN REDEFINE (D NEW)
  (LET* ((*PACKAGE* (EDDEF-PACKAGE D))
	 (OLD (EDDEF-CODE D))
	 (KIND (DEFINER-KIND NEW))
	 (FORM (AND KIND
		    (CONS (FIND-SYMBOL (SYMBOL-NAME (CAR NEW)) "COMMON-LISP")
			  (CDR NEW))))
	 (CODE (CODE-OF FORM))
	 (NAME (AND KIND
		    (CONSP (CDR CODE))
		    (DEFINED-NAME CODE))))
    (COND ((NOT (OR (EQ KIND 'DECLAIM)
		    (AND NAME (SYMBOLP NAME))
		    (AND (CONSP NAME)
			 (EQ (CAR NAME) 'SETF)
			 (CONSP (CDR NAME))
			 (SYMBOLP (CADR NAME)))))
	   (EDSAY "NOT A DEFINITION")
	   NIL)
	  ((NOT (EVAL-DEFINITION
		 ;; DEFVAR would not change the value
		 (COND ((AND (EQ (CAR CODE) 'DEFVAR)
			     (CDDR CODE)
			     (NOT (SAME-CODE (CADDR CODE) (CADDR OLD))))
			(CONS 'DEFPARAMETER (CDR CODE)))
		       (T CODE))))
	   NIL)
	  (T (OR (EQUAL (DEFINITION-KEY CODE) (DEFINITION-KEY OLD))
		 (EDSAY "THIS IS A NEW DEFINITION - THE OLD ONE IS KEPT"))
	     (LET ((USERS (AND (EQ (CAR CODE) 'DEFSTRUCT)
			       (NOT (SAME-CODE (CDR CODE) (CDR OLD)))
			       (STRUCT-USERS D))))
	       (RECORD-STANDARD FORM)
	       ;; A new one goes into the same file
	       (LET ((N (GETHASH (DEFINITION-KEY CODE) *DEFINITIONS*)))
		 (AND N
		      (NULL (EDDEF-FILE N))
		      (SETF (EDDEF-FILE N) (EDDEF-FILE D))))
	       (MAPC #'DEFINE-AGAIN USERS))
	     T))))

(DEFUN EDITDEF (D COMMANDS)
  (LET ((KEY (DEFINITION-KEY (EDDEF-CODE D)))
	(FORM (EDDEF-FORM D))
	(*COMMENTS* (NOT (EDDEF-LITERAL D))))
    ;; The comments before it can't be edited
    (AND (NULL COMMANDS)
	 (EDDEF-LEAD D)
	 (PRINC (EDDEF-LEAD D) *QUERY-IO*))
    (MULTIPLE-VALUE-BIND (RESULT EXIT-TYPE STATE)
	(EDSESSION FORM
		   (EDSAVED KEY 'DEFINITION-EDIT-SAVE FORM "DEFINITION HAS CHANGED"
			    (EDDEF-SAVED D))
		   COMMANDS)
      (COND ((AND (EQ EXIT-TYPE 'OK)
		  (NOT (REDEFINE D RESULT)))
	     (EDSAY "EDIT SAVED, DEFINITION NOT CHANGED")
	     (SETQ EXIT-TYPE 'SAVE)))
      (CASE EXIT-TYPE
	(OK (SETF (EDDEF-SAVED D) NIL)
	    (EDREMEMBER KEY 'DEFINITION-EDIT-SAVE STATE))
	(SAVE (SETF (EDDEF-SAVED D) (CONS FORM STATE)))))))

;; Edit the definition of something that was recorded.  See FIND-DEFINITIONS
;; for SPEC.
(DEFMACRO EDITD (SPEC &REST L)
  `(EDITD1 ',SPEC (LIST ,@L)))

(DEFUN EDITD1 (SPEC COMMANDS)
  (LET* ((DS (FIND-DEFINITIONS SPEC))
	 (D (CHOOSE-DEFINITION DS)))
    (COND ((NULL DS)
	   (EDSAY "NO RECORDED DEFINITION"))
	  ((NULL D)
	   (EDSAY "NOT EDITED"))
	  ((MEMBER (CAR (EDDEF-CODE D)) '(DEFUN DEFMACRO) :TEST #'STRING=)
	   (EDITF1 (EDDEF-NAME D) COMMANDS))
	  (T (EDITDEF D COMMANDS)))
    SPEC))

;; The names of the symbols in SYMS, in order
(DEFUN SORTED-NAMES (SYMS)
  (SORT (MAPCAR #'SYMBOL-NAME SYMS) #'STRING<))

;; The local nicknames of the package PKG, if this Lisp has them
(DEFUN LOCAL-NICKNAMES (PKG)
  (DOLIST (P '("SB-EXT" "CCL" "EXT"))
    (LET ((FN (AND (FIND-PACKAGE P)
		   (FIND-SYMBOL "PACKAGE-LOCAL-NICKNAMES" P))))
      (AND FN
	   (FBOUNDP FN)
	   (RETURN (MAPCAR #'(LAMBDA (X)
			       (LIST (STRING (CAR X))
				     (PACKAGE-NAME (CDR X))))
			   (FUNCALL FN PKG)))))))

;; Return a DEFPACKAGE form for PKG as it is now
(DEFUN PACKAGE-FORM (PKG)
  (LET ((SHADOWING (PACKAGE-SHADOWING-SYMBOLS PKG))
	(SHADOW NIL)
	(IMPORTS NIL)			; ((option package) . symbols) ...
	(EXPORTS NIL))
    (FLET ((IMPORT-FROM (OPTION SYM)
	     (LET* ((KEY (LIST OPTION (PACKAGE-NAME (SYMBOL-PACKAGE SYM))))
		    (GROUP (ASSOC KEY IMPORTS :TEST #'EQUAL)))
	       (COND (GROUP (PUSHNEW SYM (CDR GROUP)))
		     (T (PUSH (LIST KEY SYM) IMPORTS))))))
      (DO-SYMBOLS (SYM PKG)
	(MULTIPLE-VALUE-BIND (FOUND STATUS)
	    (FIND-SYMBOL (SYMBOL-NAME SYM) PKG)
	  (DECLARE (IGNORE FOUND))
	  (AND (EQ STATUS :EXTERNAL)
	       (PUSHNEW SYM EXPORTS))
	  (COND ((MEMBER SYM SHADOWING)
		 (COND ((MEMBER (SYMBOL-PACKAGE SYM) (LIST PKG NIL))
			(PUSHNEW SYM SHADOW))
		       (T (IMPORT-FROM :SHADOWING-IMPORT-FROM SYM))))
		((AND (NOT (EQ STATUS :INHERITED))
		      (SYMBOL-PACKAGE SYM)
		      (NOT (EQ PKG (SYMBOL-PACKAGE SYM))))
		 (IMPORT-FROM :IMPORT-FROM SYM))))))
    `(DEFPACKAGE ,(PACKAGE-NAME PKG)
       ,@(AND (PACKAGE-NICKNAMES PKG)
	      (LIST (CONS :NICKNAMES (PACKAGE-NICKNAMES PKG))))
       ,@(AND (DOCUMENTATION PKG T)
	      (LIST (LIST :DOCUMENTATION (DOCUMENTATION PKG T))))
       (:USE ,@(MAPCAR #'PACKAGE-NAME (PACKAGE-USE-LIST PKG)))
       ,@(AND (LOCAL-NICKNAMES PKG)
	      (LIST (CONS :LOCAL-NICKNAMES (LOCAL-NICKNAMES PKG))))
       ,@(AND SHADOW
	      (LIST (CONS :SHADOW (SORTED-NAMES SHADOW))))
       ,@(MAPCAR #'(LAMBDA (GROUP)
		     (APPEND (CAR GROUP) (SORTED-NAMES (CDR GROUP))))
		 IMPORTS)
       ,@(AND EXPORTS
	      (LIST (CONS :EXPORT (SORTED-NAMES EXPORTS)))))))

;; The text that makes PKG and goes into it.  It must be readable in any
;; package.
(DEFUN PACKAGE-TEXT (PKG)
  (LET ((*PACKAGE* (FIND-PACKAGE "KEYWORD")))
    (CONCATENATE 'STRING
		 (COND ((EQ PKG (FIND-PACKAGE "COMMON-LISP-USER")) "")
		       (T (FORM-TEXT (PACKAGE-FORM PKG) NIL)))
		 (FORM-TEXT (LIST 'IN-PACKAGE (PACKAGE-NAME PKG)) NIL))))

(DEFUN FILE-TEXT (FILE)
  (WITH-OUTPUT-TO-STRING (S)
    (DOLIST (U (EDFILE-UNITS FILE))
      (WRITE-STRING (EDUNIT-GAP U) S)
      (WRITE-STRING (EDUNIT-TEXT U) S)
      (WRITE-STRING (EDUNIT-AFTER U) S))
    (WRITE-STRING (EDFILE-FOOT FILE) S)))

(DEFUN ALL-DEFINITIONS ()
  (LET ((ALL NIL))
    (MAPHASH #'(LAMBDA (KEY D)
		 (DECLARE (IGNORE KEY))
		 (PUSH D ALL))
	     *DEFINITIONS*)
    (SORT ALL #'< :KEY #'EDDEF-FIRST)))

;; All known files, sorted
(DEFUN ALL-FILES ()
  (LET ((FILES NIL))
    (MAPHASH #'(LAMBDA (K F)
		 (DECLARE (IGNORE K))
		 (PUSH F FILES))
	     *FILES*)
    (SORT FILES #'STRING< :KEY #'EDFILE-PATH)))

;; The unit for the definition D with the source FORM, whose text is TEXT
(DEFUN DEFINITION-UNIT (D FORM TEXT)
  (MAKE-EDUNIT :GAP (JOIN-TEXT (STRING #\Newline) (EDDEF-LEAD D))
	       :TEXT (STRING-TRIM '(#\Newline #\Space) TEXT)
	       :AFTER (OR (EDDEF-AFTER D) (STRING #\Newline))
	       :FORM FORM
	       :IN *PACKAGE* :OUT *PACKAGE*
	       :DEFS (LIST (CONS D FORM))))

;; What was not recorded in the package PKG, found by looking at all symbols.
;; Returns lists of variables, macros, functions, names of SETF functions, and
;; edit commands.
(DEFUN UNRECORDED (PKG)
  (LET ((IMPLIED NIL)
	VARS MACROS FNS SETF-FNS COMMANDS)
    (DOLIST (D (ALL-DEFINITIONS))
      (AND (EQ PKG (EDDEF-PACKAGE D))
	   (SETQ IMPLIED (NCONC (IMPLIED-FUNCTIONS D) IMPLIED))))
    (FLET ((RECORDEDP (KIND NAME)
	     (GETHASH (LIST KIND NAME) *DEFINITIONS*)))
      (DO-ALL-SYMBOLS (SYM)
	;; Edit commands may also have the name of something in COMMON-LISP
	(WHEN (AND (OR (GET SYM 'DEEDITA)
		       (GET SYM 'DEEDITL))
		   (MEMBER (SYMBOL-PACKAGE SYM)
			   (LIST PKG (FIND-PACKAGE "COMMON-LISP"))))
	  (PUSHNEW SYM COMMANDS))
	(WHEN (EQ PKG (SYMBOL-PACKAGE SYM))
	  (AND (BOUNDP SYM)
	       (NOT (EQ SYM '*PACKAGE-SPECIAL*))
	       (NOT (RECORDEDP 'VARIABLE SYM))
	       (PUSHNEW SYM VARS))
	  (COND ((OR (RECORDEDP 'FUNCTION SYM)
		     ;; CLISP keeps the function (SETF X) on the symbol |(SETF X)|
		     #+CLISP (EQL 0 (SEARCH "(SETF " (SYMBOL-NAME SYM)))
		     (AND (MEMBER SYM IMPLIED)
			  (NOT (GET SYM 'FNCELL)))))
		((IS-MACRO SYM)
		 (PUSHNEW SYM MACROS))
		((IS-FUNCTION SYM)
		 (PUSHNEW SYM FNS)))
	  (LET ((NAME (LIST 'SETF SYM)))
	    (AND (FBOUNDP NAME)
		 (NOT (RECORDEDP 'FUNCTION NAME))
		 (OR (GET SYM 'SETF-FNCELL)
		     (NOT (MEMBER NAME IMPLIED :TEST #'EQUAL)))
		 (PUSHNEW SYM SETF-FNS))))))
    (VALUES VARS MACROS FNS SETF-FNS COMMANDS)))

;; All of the text is produced before the file is opened, so that an error
;; can't damage an existing file.
(DEFUN MAKEFILE (FNAME &OPTIONAL (PKG *PACKAGE*))
  (LET* ((PKG (FIND-PACKAGE PKG))
	 (SELF (EQ PKG (FIND-PACKAGE "LISPEDIT")))
	 ;; The package setup is only for this package.  It would break others.
	 (SPECIAL-FORMS (AND SELF *PACKAGE-SPECIAL*))
	 (DEFINITIONS (ORDERED-DEFINITIONS PKG))
	 ;; The file starts with IN-PACKAGE
	 (*PACKAGE* (COND (SELF *PACKAGE*)
			  (T PKG)))
	 ;; TEXT is a list of strings and units
	 VARS MACROS FNS SETF-FNS COMMANDS TEXT NOT-SAVED LATER)
    (MULTIPLE-VALUE-SETQ (VARS MACROS FNS SETF-FNS COMMANDS)
      (UNRECORDED PKG))
    (FLET ((ADD (SYM FORM CIRCLE &OPTIONAL SOURCE)
	     (LET ((FT (AND FORM
			    (COND (SOURCE (SOURCE-TEXT FORM CIRCLE T))
				  (T (FORM-TEXT FORM CIRCLE))))))
	       (COND ((NULL FT) (PUSH SYM NOT-SAVED))
		     ;; The value needs a structure type to be defined
		     ((AND CIRCLE DEFINITIONS (SEARCH "#S(" FT))
		      (PUSH FT LATER))
		     (T (PUSH FT TEXT))))))
      (OR SELF
	  (PUSH (PACKAGE-TEXT PKG) TEXT))
      (MAPC #'(LAMBDA (X) (ADD '*PACKAGE-SPECIAL* X NIL))
	    SPECIAL-FORMS)
      (DOLIST (SYM VARS)
	(ADD SYM
	     (COND ((CONSTANTP SYM)
		    `(OR (BOUNDP ',SYM)
			 (DEFCONSTANT ,SYM ',(SYMBOL-VALUE SYM))))
		   (T `(DEFPARAMETER ,SYM ',(SYMBOL-VALUE SYM))))
	     T))
      (DOLIST (SYM MACROS)
	(ADD SYM (SOURCE-FORM SYM 'MACRO) NIL T))
      (DOLIST (D DEFINITIONS)
	(LET* ((FORM (DEFINITION-FORM D))
	       ;; A value from EDITV may have parts in common
	       (FT (AND FORM
			(SOURCE-TEXT FORM (EQ (EDDEF-KIND D) 'VARIABLE)
				     (NOT (EDDEF-LITERAL D))))))
	  (COND (FT (PUSH (DEFINITION-UNIT D FORM FT) TEXT))
		(FORM (PUSH (OR (EDDEF-NAME D) (CAR FORM)) NOT-SAVED)))))
      (DOLIST (SYM FNS)
	(ADD SYM (SOURCE-FORM SYM 'LAMBDA) NIL T))
      (DOLIST (SYM SETF-FNS)
	(ADD (LIST 'SETF SYM) (SOURCE-FORM SYM 'SETF) NIL T))
      (SETQ TEXT (APPEND LATER TEXT))
      (DOLIST (SYM COMMANDS)
	(DOLIST (FORM (COMMAND-FORMS SYM))
	  (ADD (LIST 'M SYM) FORM NIL)))
      (AND SPECIAL-FORMS
	   (ADD '*PACKAGE-SPECIAL*
		`(DEFPARAMETER *PACKAGE-SPECIAL* ',*PACKAGE-SPECIAL*)
		NIL)))
    (LET ((UNITS (MAPCAR #'(LAMBDA (X)
			     (COND ((STRINGP X)
				    (MAKE-EDUNIT :TEXT X :FORM T :IN PKG :OUT PKG))
				   (T X)))
			 (REVERSE TEXT))))
      (WITH-OPEN-FILE (S FNAME :DIRECTION :OUTPUT :IF-EXISTS :SUPERSEDE :IF-DOES-NOT-EXIST :CREATE)
	(WRITE-STRING (FILE-TEXT (MAKE-EDFILE :UNITS UNITS :FOOT "")) S))
      ;; Now the definitions belong to this file, unless it is only a copy of what
      ;; is in others
      (LET ((PATH (FILE-PATH FNAME)))
	(COND ((OR SELF
		   (SOME #'(LAMBDA (D)
			     (AND (STRINGP (EDDEF-FILE D))
				  (NOT (EQUAL PATH (EDDEF-FILE D)))))
			 DEFINITIONS)))
	      (T (REGISTER-FILE (MAKE-EDFILE :PATH PATH :FORMAT :DEFAULT
					     :UNITS UNITS :FOOT "")
				NIL)))))
    (AND NOT-SAVED
	 (WARN "MAKEFILE did not save these, because their source is not known or ~
their value can't be written to a file:~{ ~S~}"
	       (REVERSE NOT-SAVED)))
    FNAME))

;; The source that is now to be in the file PATH for P, an element of
;; EDUNIT-DEFS, or NIL if it was deleted or moved to another file
(DEFUN PAIR-SOURCE (P PATH)
  (LET ((D (CAR P)))
    (AND (EQ D (GETHASH (DEFINITION-KEY (EDDEF-CODE D)) *DEFINITIONS*))
	 (EQUAL PATH (EDDEF-FILE D))
	 (DEFINITION-FORM D))))

(DEFUN PAIR-CHANGED (P PATH)
  (LET ((NOW (PAIR-SOURCE P PATH)))
    (NOT (AND NOW
	      (STRING= (CAR NOW) (CADR P))
	      (SAME-CODE (CDR NOW) (CDDR P))))))

(DEFUN UNIT-CHANGED (U PATH)
  (SOME #'(LAMBDA (P) (PAIR-CHANGED P PATH)) (EDUNIT-DEFS U)))

;; The file where D goes: the one that was set or, for a new definition, the
;; only file with definitions of the same package.  Otherwise NIL.
(DEFUN TARGET-FILE (D)
  (COND ((EDDEF-FILE D)
	 (AND (STRINGP (EDDEF-FILE D))
	      (GETHASH (EDDEF-FILE D) *FILES*)))
	(T (LET ((FOUND NIL))
	     (DOLIST (F (ALL-FILES))
	       (AND (SOME #'(LAMBDA (U)
			      (SOME #'(LAMBDA (P)
					(EQ (EDDEF-PACKAGE D)
					    (EDDEF-PACKAGE (CAR P))))
				    (EDUNIT-DEFS U)))
			  (EDFILE-UNITS F))
		    (PUSH F FOUND)))
	     (AND FOUND
		  (NULL (CDR FOUND))
		  (CAR FOUND))))))

;; The definitions that go into FILE but are not in it yet
(DEFUN NEW-DEFINITIONS (FILE)
  (REMOVE-IF-NOT
   #'(LAMBDA (D)
       (AND (EQ FILE (TARGET-FILE D))
	    (DEFINITION-FORM D)
	    (NOTANY #'(LAMBDA (U) (ASSOC D (EDUNIT-DEFS U)))
		    (EDFILE-UNITS FILE))))
   (ALL-DEFINITIONS)))

;; Put the definitions that SPEC means into the file FNAME, which need not
;; exist yet.  SAVEFILES will write it.  Returns SPEC, or NIL if there are none.
(DEFUN ADDTOFILE (SPEC FNAME)
  (LET ((FOUND (FIND-DEFINITIONS SPEC))
	(PATH (COND ((PROBE-FILE FNAME) (FILE-PATH FNAME))
		    (T (NAMESTRING (MERGE-PATHNAMES FNAME))))))
    (COND ((NULL FOUND) NIL)
	  ((AND (PROBE-FILE FNAME)
		(NOT (GETHASH PATH *FILES*)))
	   (ERROR "~A exists, but was not loaded with the LOAD of LispEdit" PATH))
	  (T (OR (GETHASH PATH *FILES*)
		 (SETF (GETHASH PATH *FILES*)
		       (MAKE-EDFILE :PATH PATH :FORMAT :DEFAULT :FOOT (STRING #\Newline))))
	     (DOLIST (D FOUND)
	       (SETF (EDDEF-FILE D) PATH))
	     SPEC))))

;; Print what has changed since the files were loaded or written.  Returns a
;; list of the files that SAVEFILES would write.
(DEFUN FILES? ()
  (LET ((FILES NIL)
	(PACKAGES NIL)
	(NONE NIL)
	(UNRECORDED NIL))
    (FLET ((SHOW (WHAT SPECS)
	     (DOLIST (S SPECS)
	       (FORMAT T "~&  ~A ~S~%" WHAT S))))
      (DOLIST (F (ALL-FILES))
	(LET ((PATH (EDFILE-PATH F))
	      (NEW (NEW-DEFINITIONS F))
	      (CHANGED NIL)
	      (REMOVED NIL))
	  (DOLIST (U (EDFILE-UNITS F))
	    (DOLIST (P (EDUNIT-DEFS U))
	      (PUSHNEW (EDDEF-PACKAGE (CAR P)) PACKAGES)
	      (COND ((NULL (PAIR-SOURCE P PATH))
		     (PUSH (DEFINITION-SPEC (CAR P)) REMOVED))
		    ((PAIR-CHANGED P PATH)
		     (PUSH (DEFINITION-SPEC (CAR P)) CHANGED)))))
	  (COND ((OR NEW CHANGED REMOVED)
		 (PUSH PATH FILES)
		 (FORMAT T "~&~A~%" PATH)
		 (SHOW "CHANGED" (REVERSE CHANGED))
		 (SHOW "NEW    " (MAPCAR #'DEFINITION-SPEC NEW))
		 (SHOW "REMOVED" (REVERSE REMOVED))))))
      (DOLIST (D (ALL-DEFINITIONS))
	(AND (NULL (TARGET-FILE D))
	     (NOT (EQ (EDDEF-FILE D) ':MADE))
	     (DEFINITION-FORM D)
	     (PUSH (DEFINITION-SPEC D) NONE)))
      (COND (NONE
	     (FORMAT T "~&In no file (see ADDTOFILE), or in one that was not loaded completely:~%")
	     (SHOW "       " (REVERSE NONE))))
      (DOLIST (PKG PACKAGES)
	(MULTIPLE-VALUE-BIND (VARS MACROS FNS SETF-FNS)
	    (UNRECORDED PKG)
	  (SETQ UNRECORDED (APPEND UNRECORDED VARS MACROS FNS
				   (MAPCAR #'(LAMBDA (S) (LIST 'SETF S)) SETF-FNS)))))
      (COND (UNRECORDED
	     (FORMAT T "~&Not recorded, so not written by SAVEFILES:~%")
	     (SHOW "       " UNRECORDED)))
      (OR FILES NONE UNRECORDED
	  (FORMAT T "~&Nothing has changed.~%"))
      (NREVERSE FILES))))

;; The units of FILE, with new ones for new definitions, in the order in which
;; to write them.  As in ORDERED-DEFINITIONS, what a changed or new one needs is
;; put before it.
(DEFUN ORDERED-UNITS (FILE)
  (LET* ((PATH (EDFILE-PATH FILE))
	 (UNITS (APPEND (EDFILE-UNITS FILE)
			(MAPCAR #'(LAMBDA (D)
				   (SETF (EDDEF-FILE D) PATH)
				   (MAKE-EDUNIT :IN (EDDEF-PACKAGE D)
						:OUT (EDDEF-PACKAGE D)
						:DEFS (LIST (LIST D))))
				(NEW-DEFINITIONS FILE))))
	 (OWNERS (MAKE-HASH-TABLE :TEST 'EQ))
	 (DONE (MAKE-HASH-TABLE :TEST 'EQ))
	 (RESULT NIL))
    (DOLIST (U UNITS)
      (DOLIST (P (EDUNIT-DEFS U))
	 (SETF (GETHASH (CAR P) OWNERS) U)))
    (LABELS ((VISIT (U PULLED RUNS)
	       (COND ((NOT (GETHASH U DONE))
		      (SETF (GETHASH U DONE) T)
		      (AND (OR PULLED
			       (NULL (EDUNIT-FORM U))
			       (UNIT-CHANGED U PATH))
			   (DOLIST (P (EDUNIT-DEFS U))
			     (NEEDS (CAR P) RUNS)))
		      (PUSH U RESULT))))
	     (NEEDS (D RUNS)
	       (LET ((RUNS (OR RUNS (NOT (PLAIN-DEFINITION-P D)))))
		 (DOLIST (SYM (SYMBOLS-IN (CDR (DEFINITION-FORM D))))
		   (DOLIST (KIND '(TYPE VARIABLE FUNCTION))
		     (LET* ((N (GETHASH (LIST KIND SYM) *DEFINITIONS*))
			    (U (AND N (GETHASH N OWNERS))))
		       (AND U
			    (OR RUNS (NOT (PLAIN-DEFINITION-P N)))
			    (VISIT U T RUNS))))))))
      (DOLIST (U UNITS)
	(VISIT U NIL NIL)))
    (NREVERSE RESULT)))

;; The form of the unit U with the definitions in it as they are now
(DEFUN REBUILD-FORM (U PATH)
  (LABELS ((NEW (X)
	     (LET ((P (RASSOC X (EDUNIT-DEFS U) :TEST #'EQ)))
	       (COND (P (LET ((NOW (PAIR-SOURCE P PATH)))
			  (COND ((NULL NOW) NIL)
				((PAIR-CHANGED P PATH) (LIST NOW))
				(T (LIST X)))))
		     ((AND (CONSP X)
			   (MEMBER (CAR X) '(PROGN EVAL-WHEN)))
		      (LIST (CONS (CAR X) (MAPCAN #'NEW (CDR X)))))
		     (T (LIST X))))))
    (CAR (NEW (EDUNIT-FORM U)))))

;; True if the text of a form has only lower case letters in its first name
(DEFUN LOWER-CASE-TEXT-P (TEXT)
  (LET* ((START (POSITION-IF #'ALPHA-CHAR-P TEXT))
	 (END (AND START
		   (POSITION-IF #'WHITEP TEXT :START START))))
    (AND START
	 (NOTANY #'UPPER-CASE-P (SUBSEQ TEXT START END)))))

;; The part of FORM that defines the same as X
(DEFUN FIND-SOURCE (X FORM)
  (COND ((NLISTP FORM) NIL)
	((AND (DEFINER-KIND FORM)
	      (STRING= (CAR X) (CAR FORM))
	      (SAME-CODE (CDR X) (CDR FORM)))
	 FORM)
	((MEMBER (CAR FORM) '(PROGN EVAL-WHEN))
	 (SOME #'(LAMBDA (F) (FIND-SOURCE X F)) (CDR FORM)))))

;; Return the unit to write for U, which was changed or is new, or NIL if nothing
;; is left of it
(DEFUN NEW-UNIT (U PATH)
  (LET* ((*PACKAGE* (EDUNIT-IN U))
	 (D (CAAR (EDUNIT-DEFS U)))
	 (NEW (NULL (EDUNIT-FORM U)))
	 (FORM (COND (NEW (DEFINITION-FORM D))
		     (T (REBUILD-FORM U PATH))))
	 (ONLY (DEFINER-KIND FORM))
	 (TEXT (AND FORM
		    (SOURCE-TEXT FORM (EQ ONLY 'VARIABLE)
				 (NOT (AND ONLY (EDDEF-LITERAL D)))))))
    (COND ((NULL FORM) NIL)
	  ((NULL TEXT)
	   (ERROR "~S can't be written to a file" (DEFINITION-SPEC D)))
	  (T (MAKE-EDUNIT :GAP (JOIN-TEXT (COND (NEW (EDDEF-LEAD D))
						(T (EDUNIT-GAP U)))
					  (COMMENT-LINES (EDUNIT-REST U)))
			  :TEXT (STRING-TRIM '(#\Newline #\Space) TEXT)
			  :AFTER (EDUNIT-AFTER U)
			  :FORM FORM
			  :IN (EDUNIT-IN U)
			  :OUT (EDUNIT-OUT U)
			  :DEFS (MAPCAN
				 #'(LAMBDA (P)
				     (LET ((NOW (PAIR-SOURCE P PATH)))
				       (COND ((NULL NOW) NIL)
					     (ONLY (LIST (CONS (CAR P) FORM)))
					     ((PAIR-CHANGED P PATH)
					      ;; It is in FORM
					      (LIST (CONS (CAR P)
							  (FIND-SOURCE NOW FORM))))
					     (T (LIST P)))))
				 (EDUNIT-DEFS U)))))))

;; True if TEXT has something that is lost when the form in it is written anew
(DEFUN CONDITIONAL-TEXT-P (TEXT)
  (OR (SEARCH "#+" TEXT)
      (SEARCH "#-" TEXT)
      (SEARCH "#." TEXT)))

;; The part of the text GAP before a deleted definition that stays: everything
;; but the comment right before it.  If there are also skipped forms, all of it
;; stays.
(DEFUN GAP-WITHOUT-COMMENT (GAP)
  (LET ((P (SEARCH (FORMAT NIL "~%~%") GAP :FROM-END T)))
    (COND ((AND P (FIND-IF-NOT #'WHITEP GAP :END P)
		(NOT (CONDITIONAL-TEXT-P (SUBSEQ GAP P))))
	   (SUBSEQ GAP 0 P))
	  ((CONDITIONAL-TEXT-P GAP) GAP)
	  (T ""))))

;; Return FILE as it should be now
(DEFUN UPDATED-FILE (FILE)
  (LET* ((PATH (EDFILE-PATH FILE))
	 (OLD (EDFILE-UNITS FILE))
	 (PKG (COND (OLD (EDUNIT-IN (CAR OLD)))
		    (T NIL)))
	 (SAMPLE (FIND-IF #'EDUNIT-DEFS OLD))
	 (*PRINT-CASE* (COND ((NULL SAMPLE) *PRINT-CASE*)
			     ((LOWER-CASE-TEXT-P (EDUNIT-TEXT SAMPLE)) ':DOWNCASE)
			     (T ':UPCASE)))
	 (PENDING "")			; text left from deleted units
	 (RESULT NIL))
    (LABELS ((PUT (U)
	       (SETF (EDUNIT-GAP U) (JOIN-TEXT PENDING (EDUNIT-GAP U)))
	       (SETQ PENDING "")
	       (PUSH U RESULT)
	       (SETQ PKG (EDUNIT-OUT U)))
	     ;; What to write for an empty line after what is there
	     (SPACE ()
	       (LET ((U (CAR RESULT)))
		 (COND ((NULL U) "")
		       (T (LET ((TEXT (JOIN-TEXT (EDUNIT-TEXT U) (EDUNIT-AFTER U))))
			    (COND ((EQL (CHAR TEXT (1- (LENGTH TEXT))) #\Newline)
				   (STRING #\Newline))
				  (T (FORMAT NIL "~%~%"))))))))
	     (ENTER (P)
	       (COND ((NOT (EQ P PKG))
		      (PUT (MAKE-EDUNIT
			    :GAP (SPACE)
			    :TEXT (FORMAT NIL "(~A ~S)"
					  (COND ((EQ *PRINT-CASE* ':DOWNCASE) "in-package")
						(T "IN-PACKAGE"))
					  (PACKAGE-NAME P))
			    :FORM (LIST 'IN-PACKAGE (PACKAGE-NAME P))
			    :IN (OR PKG P)
			    :OUT P))))))
      (DOLIST (U (ORDERED-UNITS FILE))
	(LET ((NEW (NULL (EDUNIT-FORM U))))
	  (COND ((AND (NOT NEW)
		      (NOT (UNIT-CHANGED U PATH)))
		 (ENTER (EDUNIT-IN U))
		 (PUT (COPY-EDUNIT U)))
		(T (LET ((N (LET ((*PRINT-CASE*
				    (COND (NEW *PRINT-CASE*)
					  ((LOWER-CASE-TEXT-P (EDUNIT-TEXT U)) ':DOWNCASE)
					  (T ':UPCASE))))
			      (NEW-UNIT U PATH))))
		     (COND ((NULL N)
			    (SETQ PENDING
				  (JOIN-TEXT PENDING
					     (GAP-WITHOUT-COMMENT (EDUNIT-GAP U)))))
			   (T (ENTER (EDUNIT-IN U))
			      (AND NEW
				   (SETF (EDUNIT-GAP N)
					 (JOIN-TEXT (SPACE) (EDUNIT-GAP N))))
			      (PUT N))))))))
      (MAKE-EDFILE :PATH PATH :FORMAT (EDFILE-FORMAT FILE)
		   :FOOT (COND ((STRING= (EDFILE-FOOT FILE) "")
				(JOIN-TEXT PENDING
					   ;; End with a newline
					   (COND ((> (LENGTH (SPACE)) 1)
						  (STRING #\Newline)))))
			       (T (JOIN-TEXT PENDING (EDFILE-FOOT FILE))))
		   :UNITS (NREVERSE RESULT)))))

;; The text that is in the file now, or NIL if it does not exist
(DEFUN TEXT-ON-DISK (FILE)
  (WITH-OPEN-FILE (S (EDFILE-PATH FILE) :IF-DOES-NOT-EXIST NIL
		     :EXTERNAL-FORMAT (EDFILE-FORMAT FILE))
    (AND S
	 (READ-ALL S))))

;; Write FILE.  Returns true, or NIL if that was not possible.
(DEFUN SAVE-FILE (FILE)
  (LET* ((PATH (EDFILE-PATH FILE))
	 (DISK (TEXT-ON-DISK FILE))
	 (LOST (MAPCAN #'(LAMBDA (U)
			   (AND (UNIT-CHANGED U PATH)
				(CONDITIONAL-TEXT-P (EDUNIT-TEXT U))
				(LIST (DEFINITION-SPEC (CAAR (EDUNIT-DEFS U))))))
		       (EDFILE-UNITS FILE))))
    (COND ((NOT (COND (DISK (STRING= DISK (FILE-TEXT FILE)))
		      ;; A new file
		      (T (NULL (EDFILE-UNITS FILE)))))
	   (EDSAY PATH " HAS BEEN CHANGED BY SOMETHING ELSE - NOT WRITTEN")
	   NIL)
	  ((AND LOST
		(PROGN
		  (FORMAT *QUERY-IO* "~&~A~%THESE WERE CHANGED, AND HAVE #+, #- OR #. WHICH WOULD BE LOST:~%~{  ~S~%~}"
			  PATH LOST)
		  (NOT (EDASK "WRITE IT ANYWAY?"))))
	   (EDSAY PATH " NOT WRITTEN")
	   NIL)
	  (T (LET* ((NEW (HANDLER-CASE (UPDATED-FILE FILE)
			   (ERROR (C)
			     (EDSAY PATH " NOT WRITTEN: " C)
			     (RETURN-FROM SAVE-FILE NIL))))
		    (TEXT (FILE-TEXT NEW)))
	       (WITH-OPEN-FILE (S PATH :DIRECTION :OUTPUT :IF-EXISTS :SUPERSEDE
				  :IF-DOES-NOT-EXIST :CREATE
				  :EXTERNAL-FORMAT (EDFILE-FORMAT FILE))
		 (WRITE-STRING TEXT S))
	       (REGISTER-FILE NEW NIL)
	       T)))))

;; Write all files in which something has changed.  Returns a list of them.
(DEFUN SAVEFILES ()
  (LET ((SAVED NIL))
    (DOLIST (F (ALL-FILES))
      (AND (OR (NEW-DEFINITIONS F)
	       (SOME #'(LAMBDA (U) (UNIT-CHANGED U (EDFILE-PATH F)))
		     (EDFILE-UNITS F)))
	   (SAVE-FILE F)
	   (PUSH (EDFILE-PATH F) SAVED)))
    (NREVERSE SAVED)))

#+:sbcl (defmacro save-image (file) `(sb-ext:save-lisp-and-die ,file))
#+:clisp (defmacro save-image (file) `(ext:saveinitmem ,file))
#+:ccl (defmacro save-image (file) `(ccl:save-application ,file))
