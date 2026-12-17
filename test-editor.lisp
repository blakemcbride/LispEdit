;;; Exhaustive tests for LispEdit structure editor

(cl:load "LispEdit.lisp")
(in-package "LISPEDIT")

(cl:defparameter *test-count* 0)
(cl:defparameter *pass-count* 0)
(cl:defparameter *fail-count* 0)

(cl:defun test-equal (name expected actual)
  (cl:incf *test-count*)
  (cond ((equal expected actual)
	 (cl:incf *pass-count*)
	 (format t "  PASS: ~A~%" name))
	(t
	 (cl:incf *fail-count*)
	 (let ((*print-circle* t) (*print-level* 5) (*print-length* 10))
	   (format t "  FAIL: ~A~%    Expected: ~S~%    Got:      ~S~%" name expected actual)))))

(cl:defun test-edits (name input commands expected)
  "Run EDITS with commands (OK is appended automatically by EDITS) and check result."
  (let ((result (apply #'edits input commands)))
    (test-equal name expected result)))

(format t "~%========================================~%")
(format t "LispEdit Structure Editor Tests~%")
(format t "========================================~%")

;;; ============================================================
;;; 1. Basic exit commands
;;; ============================================================
(format t "~%--- Basic exit commands ---~%")

(test-edits "OK returns edited copy"
	    '(A B C) '(OK) '(A B C))

(multiple-value-bind (val exit-type)
    (edits '(A B C) 'STOP)
  (test-equal "STOP returns STOP exit-type" 'STOP exit-type))

(multiple-value-bind (val exit-type)
    (edits '(A B C) 'SAVE)
  (test-equal "SAVE returns SAVE exit-type" 'SAVE exit-type))

;;; ============================================================
;;; 2. Positioning commands
;;; ============================================================
(format t "~%--- Positioning commands ---~%")

(test-edits "Descend into sublist and modify"
	    '(A (B C) D) '(2 (1 X) 0 OK) '(A (X C) D))

(test-edits "Negative index descent"
	    '(A (B C) (D E)) '(-1 (1 X) 0 OK) '(A (B C) (X E)))

(test-edits "! resets to top level"
	    '(A (B C) D) '(2 ! (1 X) OK) '(X (B C) D))

(test-edits "0 ascends one level"
	    '(A (B C) D) '(2 1 0 (1 X) 0 OK) '(A (X C) D))

(test-edits "Descend into 1st element"
	    '((A B) C D) '(1 (1 X) 0 OK) '((X B) C D))

(test-edits "Descend into 3rd element"
	    '(A B (C D)) '(3 (2 X) 0 OK) '(A B (C X)))

;;; ============================================================
;;; 3. Replacement commands
;;; ============================================================
(format t "~%--- Replacement commands ---~%")

(test-edits "Replace 1st element"
	    '(A B C) '((1 X) OK) '(X B C))

(test-edits "Replace 2nd element"
	    '(A B C) '((2 X) OK) '(A X C))

(test-edits "Replace 3rd element"
	    '(A B C) '((3 X) OK) '(A B X))

(test-edits "Replace with multiple elements"
	    '(A B C) '((2 X Y) OK) '(A X Y C))

;; (= e1 ...) goes UP then replaces, so e1 ... replace the position in parent
(test-edits "(= e1 e2) replaces cexpr position"
	    '(A (B C) D) '(2 (= X Y) 0 OK) '(A X Y D))

(test-edits "(= e1) replaces cexpr with single"
	    '(A (B C) D) '(2 (= (P Q)) 0 OK) '(A (P Q) D))

(test-edits "(R x y) replaces all occurrences"
	    '(A B A C A) '((R A Z) OK) '(Z B Z C Z))

(test-edits "(R x y) in nested structure"
	    '(A (B A) C) '((R A Z) OK) '(Z (B Z) C))

;;; ============================================================
;;; 4. Insertion commands
;;; ============================================================
(format t "~%--- Insertion commands ---~%")

(test-edits "Insert before 1st element"
	    '(A B C) '((-1 X) OK) '(X A B C))

(test-edits "Insert before 2nd element"
	    '(A B C) '((-2 X) OK) '(A X B C))

(test-edits "Insert before 3rd element"
	    '(A B C) '((-3 X) OK) '(A B X C))

(test-edits "Insert multiple before 2nd"
	    '(A B C) '((-2 X Y) OK) '(A X Y B C))

(test-edits "(N e1) appends to end"
	    '(A B C) '((N D) OK) '(A B C D))

(test-edits "(N e1 e2) appends multiple"
	    '(A B C) '((N D E) OK) '(A B C D E))

(test-edits "(A e1) adds after cexpr"
	    '(A (B C) D) '(2 (A X) 0 OK) '(A (B C) X D))

(test-edits "(A e1 e2) adds multiple after cexpr"
	    '(A (B C) D) '(2 (A X Y) 0 OK) '(A (B C) X Y D))

(test-edits "(B e1) adds before cexpr"
	    '(A (B C) D) '(2 (B X) 0 OK) '(A X (B C) D))

(test-edits "(B e1 e2) adds multiple before cexpr"
	    '(A (B C) D) '(2 (B X Y) 0 OK) '(A X Y (B C) D))

;;; ============================================================
;;; 5. Deletion commands
;;; ============================================================
(format t "~%--- Deletion commands ---~%")

(test-edits "Delete 1st element"
	    '(A B C) '((1) OK) '(B C))

(test-edits "Delete 2nd element"
	    '(A B C) '((2) OK) '(A C))

(test-edits "Delete 3rd element"
	    '(A B C) '((3) OK) '(A B))

(test-edits "Delete 1st of 2 elements"
	    '(A B) '((1) OK) '(B))

(test-edits "Delete last element of multi-element list"
	    '(A B C) '((3) OK) '(A B))

;; (1) when only one element in sublist - should remove sublist from parent
(test-edits "Delete last element of sublist removes sublist"
	    '(A (B) C) '(2 (1) OK) '(A C))

;; (=) deletes cexpr via UP then (1) -- works from descended position
(test-edits "(=) deletes cexpr after descent"
	    '(A (B C) D) '(2 (=) OK) '(A D))

;; (=) delete first element
(test-edits "(=) deletes first element"
	    '((A B) C D) '(1 (=) OK) '(C D))

;; (=) delete last element
(test-edits "(=) deletes last element"
	    '(A B (C D)) '(3 (=) OK) '(A B))

;; (=) delete middle element after descent
(test-edits "(=) delete middle element after descent"
	    '(A (B C) D E) '(2 (=) OK) '(A D E))

;; (= e1 ...) replaces cexpr
(test-edits "(= X Y Z) replaces cexpr"
	    '(A (B C) D) '(2 (= X Y Z) 0 OK) '(A X Y Z D))

(test-edits "(= (T Z)) replaces cexpr with single list"
	    '(A (B C) D) '(2 (= (T Z)) 0 OK) '(A (T Z) D))

;;; ============================================================
;;; 6. Parenthesis manipulation
;;; ============================================================
(format t "~%--- Parenthesis manipulation ---~%")

(test-edits "(BI 2 3) wraps elements 2 through 3"
	    '(A B C D) '((BI 2 3) OK) '(A (B C) D))

(test-edits "(BI 1 3) wraps elements 1 through 3"
	    '(A B C D) '((BI 1 3) OK) '((A B C) D))

(test-edits "(BI 2) wraps single element"
	    '(A B C) '((BI 2) OK) '(A (B) C))

(test-edits "(BO 2) removes both parens"
	    '(A (B C) D) '((BO 2) OK) '(A B C D))

(test-edits "(LI 2) inserts left paren before 2nd"
	    '(A B C D) '((LI 2) OK) '(A (B C D)))

(test-edits "(LO 1) removes left paren from 1st"
	    '((A B C) D E) '((LO 1) OK) '(A B C))

(test-edits "(RO 2) moves right paren of 2nd to end"
	    '(A (B C) D E) '((RO 2) OK) '(A (B C D E)))

(test-edits "(RI 1 2) moves right paren in"
	    '((A B C) D) '((RI 1 2) OK) '((A B) C D))

;;; ============================================================
;;; 7. MBD (embed) command
;;; ============================================================
(format t "~%--- MBD command ---~%")

(test-edits "(MBD (IF * T)) embeds cexpr"
	    '(A (PRINT X) C) '(2 (MBD (IF * T)) 0 OK) '(A (IF (PRINT X) T) C))

;;; ============================================================
;;; 8. XTR (extract) command
;;; ============================================================
(format t "~%--- XTR command ---~%")

(test-edits "(XTR 3) extracts 3rd element"
	    '(A (COND (X Y) (T Z)) C) '(2 (XTR 3) 0 OK) '(A (T Z) C))

(test-edits "(XTR 2) extracts 2nd element"
	    '(A (COND (X Y) (T Z)) C) '(2 (XTR 2) 0 OK) '(A (X Y) C))

;;; ============================================================
;;; 9. F (find) command
;;; ============================================================
(format t "~%--- Find command ---~%")

(test-edits "F finds atom and positions there"
	    '(A B C D) '(F C (1 X) 0 OK) '(A B X D))

(test-edits "F finds atom in nested structure"
	    '(A (B C D) E) '(F D (1 X) 0 0 OK) '(A (B C X) E))

(test-edits "F finds first occurrence"
	    '(A B C B D) '(F B (1 X) 0 OK) '(A X C B D))

;;; ============================================================
;;; 10. S/US (store/use) commands
;;; ============================================================
(format t "~%--- S/US commands ---~%")

(test-edits "S stores and US retrieves expression"
	    '(A (B C) D) '(2 S MYVAR 0 (US MYVAR (3 MYVAR)) OK) '(A (B C) (B C)))

;;; ============================================================
;;; 11. MARK and / commands
;;; ============================================================
(format t "~%--- MARK and / commands ---~%")

(test-edits "MARK and / return to marked position"
	    '(A (B C) D) '(2 (MARK M1) 0 (/ M1) (1 X) 0 OK) '(A (X C) D))

;;; ============================================================
;;; 12. E (eval) command
;;; ============================================================
(format t "~%--- E (eval) command ---~%")

(test-edits "E evaluates expression"
	    '(A B C) '(E (+ 1 2) OK) '(A B C))

;;; ============================================================
;;; 13. NX command
;;; ============================================================
(format t "~%--- NX command ---~%")

(test-edits "NX from tail position (no modification)"
	    '(A (B C) D) '(2 UP NX 0 OK) '(A (B C) D))

;; NX from a tail goes to the next element, not to the next tail.
(test-edits "NX after descent then modify"
	    '(A (B C) (D E)) '(2 UP NX (1 X) 0 (1 A) OK) '(A (B C) (X E)))

;;; ============================================================
;;; 14. UP command
;;; ============================================================
(format t "~%--- UP command ---~%")

(test-edits "UP from descended position"
	    '(A (B C) D) '(2 1 UP (1 X) 0 OK) '(A (X C) D))

;; After 2 2 UP, CL is the tail ((C D)) inside (B (C D)). (1 X) replaces (C D) with X.
(test-edits "UP from nested descent"
	    '(A (B (C D)) E) '(2 2 UP (1 X) 0 0 OK) '(A (B X) E))

;;; ============================================================
;;; 15. Complex/combined operations
;;; ============================================================
(format t "~%--- Complex operations ---~%")

(test-edits "Multiple replacements"
	    '(A B C D E) '((1 X) (3 Y) (5 Z) OK) '(X B Y D Z))

(test-edits "Deep nested modification"
	    '(A (B (C (D E))) F) '(2 2 2 (1 X) 0 0 0 OK) '(A (B (C (X E))) F))

(test-edits "Insert then delete"
	    '(A B C) '((-2 X) (3) OK) '(A X C))

(test-edits "Modify nested then append"
	    '(A (B C)) '(2 (1 X) 0 (N D) OK) '(A (X C) D))

(test-edits "(BI 2) then (BO 2) restores structure"
	    '(A B C D) '((BI 2 3) (BO 2) OK) '(A B C D))

(test-edits "Delete nested element preserves parent"
	    '(A (B C D) E) '(2 (2) 0 OK) '(A (B D) E))

(test-edits "Find deep and modify"
	    '(PROG (X) (SETQ X 1) (PRINT X)) '(F PRINT (2 Y) ! OK)
	    '(PROG (X) (SETQ X 1) (PRINT Y)))

(test-edits "Multiple deletions"
	    '(A B C D E) '((2) (2) OK) '(A D E))

(test-edits "Replace then insert"
	    '(A B C) '((2 X) (-3 Y) OK) '(A X Y C))

;;; ============================================================
;;; 16. Edge cases
;;; ============================================================
(format t "~%--- Edge cases ---~%")

(test-edits "Single element list - replace"
	    '(A) '((1 B) OK) '(B))

(test-edits "Deeply nested modification"
	    '((((A)))) '(1 1 1 (1 B) 0 0 0 OK) '((((B)))))

(test-edits "Replace in 2-element list"
	    '(A B) '((1 X) OK) '(X B))

(test-edits "Large list operations"
	    '(1 2 3 4 5 6 7 8 9 10)
	    '((5 X) (10 Y) OK)
	    '(1 2 3 4 X 6 7 8 9 Y))

(test-edits "(=) delete first element from top"
	    '((X Y) B C) '(1 (=) OK) '(B C))

(test-edits "(=) delete last element from top"
	    '(A B (X Y)) '(3 (=) OK) '(A B))

(test-edits "(=) delete middle sublist"
	    '(A (B) C) '(2 (=) OK) '(A C))

(test-edits "Append to nested list"
	    '(A (B C)) '(2 (N D) 0 OK) '(A (B C D)))

(test-edits "Insert at beginning of nested"
	    '(A (B C)) '(2 (-1 X) 0 OK) '(A (X B C)))

;;; ============================================================
;;; 17. EDITF/EDITV tests
;;; ============================================================
(format t "~%--- EDITF/EDITV ---~%")

;; Test EDITF - define a function then edit it
(defun test-fn (x) (+ x 1))
(editf test-fn '(R X Y) 'OK)
(let ((fncell (get 'test-fn 'fncell)))
  (test-equal "EDITF modifies function definition"
	      '(LAMBDA (Y) (+ Y 1))
	      fncell))

;; Test EDITV
(cl:defparameter *test-var* '(A B C))
(editv *test-var* '(1 X) 'OK)
(test-equal "EDITV modifies variable"
	    '(X B C) *test-var*)

;;; ============================================================
;;; 18. MAKEFILE test
;;; ============================================================
(format t "~%--- MAKEFILE ---~%")

(defun makefile-test-fn (x) (* x 2))
(let ((fname "/tmp/lispedit-test-output.lisp"))
  ;; The functions of this file were not defined by our DEFUN
  (handler-bind ((warning #'muffle-warning))
    (makefile fname))
  (test-equal "MAKEFILE returns filename"
	      fname
	      (if (probe-file fname) fname nil)))

(ignore-errors (delete-file "/tmp/lispedit-test-output.lisp"))

;;; ============================================================
;;; 19. Error handling
;;; ============================================================
(format t "~%--- Error handling ---~%")

(multiple-value-bind (val exit-type)
    (edits 'not-a-list 'OK)
  (test-equal "Non-list returns CANT-EDIT" 'CANT-EDIT exit-type))

(multiple-value-bind (val exit-type)
    (edits 42 'OK)
  (test-equal "Number returns CANT-EDIT" 'CANT-EDIT exit-type))

;;; ============================================================
;;; 20. STOP preserves original
;;; ============================================================
(format t "~%--- STOP preserves original ---~%")

(let ((orig '(A B C)))
  (multiple-value-bind (val exit-type)
      (edits orig 'STOP)
    (test-equal "STOP returns original structure" t (equal orig val))))

;;; ============================================================
;;; 21. Position tracking: tails, repeated elements, NIL elements, marks
;;; ============================================================
(format t "~%--- Position tracking ---~%")

;; UP has no effect on a tail (Interlisp manual 9.10)
(test-edits "UP twice is the same as UP once"
	    '(A B C D) '(3 UP UP (1 X) OK) '(A B X D))
(test-edits "(= x) after F atom" '(A B C D) '(F C (= X) OK) '(A B X D))
(test-edits "(B x) after F atom" '(A B C D) '(F C (B X) OK) '(A B X C D))
(test-edits "(A x) after F atom" '(A B C D) '(F C (A X) OK) '(A B C X D))
(test-edits "(=) after F atom" '(A B C D) '(F C (=) OK) '(A B D))
(test-edits "(=) after F of last atom" '(A B C) '(F C (=) OK) '(A B))
(test-edits "MBD on a tail uses its first element"
	    '(A B C D) '(F C (MBD (Q *)) OK) '(A B (Q C) D))
(test-edits "MBD leaves the new expression current"
	    '(A B C D) '(F C (MBD (Q *)) (1 R) OK) '(A B (R C) D))
(test-edits "XTR ending on a tail uses its first element"
	    '(Z (COND (N Y W)) E) '(2 (XTR F Y) OK) '(Z Y E))
(test-edits "XTR starting on a tail works on its first element"
	    '(A (P (Q R) S) T) '(2 UP (XTR 2) OK) '(A (Q R) T))
(test-edits "0 from a tail goes to the whole expression"
	    '(A B C D) '(F C 0 (1 X) OK) '(X B C D))

;; Repeated elements
(test-edits "(= x) on a repeated atom" '(A B A C) '(3 (= X) OK) '(A B X C))
(test-edits "(= x) on a repeated atom by negative index"
	    '(A B A C) '(-2 (= X) OK) '(A B X C))
(test-edits "(=) on a repeated atom" '(A B A C) '(3 (=) OK) '(A B C))
(test-edits "NX from a repeated atom" '(A B A C) '(3 NX (= Z) OK) '(A B A Z))
(test-edits "NX onto a repeated atom" '(A B C B) '(3 NX (= Z) OK) '(A B C Z))
(test-edits "F continues to a later repeated atom"
	    '(A X (B) X) '(3 F X (1 Z) OK) '(A X (B) Z))
(test-edits "F twice finds the second occurrence"
	    '(A X (B X) C) '(F X F X (= Z) OK) '(A X (B Z) C))
(test-edits "Delete second of two equal sublists"
	    '(X B X C) '((R X (P)) 3 (1) OK) '((P) B C))

;; NIL elements
(test-edits "(= x) on a NIL element" '(A NIL B) '(2 (= X) OK) '(A X B))
(test-edits "(= x) on the second NIL element"
	    '(A NIL B NIL) '(4 (= X) OK) '(A NIL B X))
(test-edits "NX onto a NIL element" '(A B NIL C) '(2 NX (= X) OK) '(A B X C))
(test-edits "NX off a NIL element" '(A NIL C) '(2 NX (= X) OK) '(A NIL X))
(test-edits "F NIL" '(A B NIL C) '(F NIL (1 X) OK) '(A B X C))
(test-edits "F NIL in a sublist" '(A (B NIL C)) '(F NIL (1 X) OK) '(A (B X C)))
(let* ((out (make-string-output-stream))
       (*query-io* (make-two-way-stream (make-string-input-stream "") out)))
  (edits '(A NIL B) 2 'P)
  (test-equal "P of a NIL element" (format nil "NIL~%")
	      (get-output-stream-string out)))

;; Marks
(test-edits "NX does not change a saved mark"
	    '(A B C D) '(2 UP (MARK M) NX (/ M) (1 X) OK) '(A X C D))
(test-edits "A mark on a repeated atom keeps its position"
	    '(A B A C) '(3 (MARK M) ! (/ M) (= X) OK) '(A B X C))
(test-edits "A mark survives an insertion before it"
	    '(A B A C) '(3 (MARK M) ! (-1 Z) (/ M) (= X) OK) '(Z A B X C))
(test-edits "A mark survives deletion of the first element"
	    '(A B C) '(2 (MARK M) ! (1) (/ M) (= X) OK) '(X C))

;;; ============================================================
;;; 22. Commands read in another package
;;; ============================================================
(format t "~%--- Commands in another package ---~%")

(defpackage "LISPEDIT-TEST" (:use "COMMON-LISP"))

(cl:defun edit-from-string (input commands &optional (package "LISPEDIT-TEST"))
  "Type COMMANDS at the editor with PACKAGE current.  Returns the values
of EDITS, or END-OF-FILE if the commands did not leave the editor."
  (let ((*package* (find-package package))
	(*query-io* (make-two-way-stream (make-string-input-stream commands)
					 (make-broadcast-stream))))
    (handler-case (edits input)
      (end-of-file () 'END-OF-FILE))))

(test-equal "Atomic commands"
	    '(A (X C) D)
	    (edit-from-string '(A (B C) D) "P ! 2 UP 1 (1 LISPEDIT::X) OK "))
(test-equal "List commands"
	    '(A (B C) X)
	    (edit-from-string '(A B C) "(BI 2 3) (N LISPEDIT::X) OK "))
(test-equal "STOP exit type"
	    'STOP
	    (nth-value 1 (edit-from-string '(A B C) "(1) STOP ")))
(test-equal "ESET command whose name is also an internal symbol"
	    '(B C)
	    (edit-from-string '(A B C) "(ESET TEMP (1)) TEMP OK "))

(test-equal "Documented way to use the package"
	    '(T DEFUN)
	    (let ((pkg (make-package "LISPEDIT-TEST-2" :use '("COMMON-LISP"))))
	      (shadowing-import '(defun defmacro load) pkg)
	      (list (use-package "LISPEDIT" pkg)
		    (find-symbol "DEFUN" pkg))))

;;; ============================================================
;;; 23. Errors in a list of commands
;;; ============================================================
(format t "~%--- Errors in a list of commands ---~%")

(cl:defun test-batch-error (name input &rest commands)
  "COMMANDS must exit as by STOP without reading any input."
  (test-equal name
	      (list input 'STOP)
	      (let ((*query-io* (make-two-way-stream (make-string-input-stream "")
						     (make-broadcast-stream))))
		(handler-case (multiple-value-list (apply #'edits input commands))
		  (end-of-file () 'END-OF-FILE)))))

(test-batch-error "Illegal command" '(A B C) '(1 X) '(FOO) '(2 Y))
(test-batch-error "F not found" '(A B C) '(1 X) 'F 'Q)
(test-batch-error "0 at top level" '(A B C) '(1 X) 0)
(test-batch-error "NX at the end" '(A B C) '(1 X) 3 'NX)
(test-batch-error "F without its argument" '(A B C) '(1 X) 'F)
(test-batch-error "S without its argument" '(A B C) '(1 X) 'S)
(test-batch-error "E without its argument" '(A B C) '(1 X) 'E)
(test-equal "OK is implied after the last command"
	    '((X B C) OK)
	    (multiple-value-list (edits '(A B C) '(1 X))))

(defun batch-fn (x) (+ x 1))
(let ((*query-io* (make-two-way-stream (make-string-input-stream "")
				       (make-broadcast-stream))))
  (editf batch-fn '(r 1 2) '(foo)))
(test-equal "A failed EDITF does not change the function"
	    '((LAMBDA (X) (+ X 1)) 6)
	    (list (get 'batch-fn 'fncell) (batch-fn 5)))
(test-equal "Errors at the terminal do not leave the editor"
	    '(X B C)
	    (edit-from-string '(A B C) "(FOO) (1 X) OK " "LISPEDIT"))

;;; ============================================================
;;; 24. Commands that do not fit the current expression
;;; ============================================================
(format t "~%--- Argument checks ---~%")

(test-batch-error "-n before the first element" '(A B C) -4)
(test-batch-error "-n far before the first element" '(A B C) -5)
(test-batch-error "n in an atom" '(A B C) 2 2)
(test-batch-error "1 in an atom" '(A B C) 2 1)
(test-batch-error "-n in an atom" '(A B C) 2 -1)
(test-batch-error "(n) in an atom" '(A B C) 2 '(2))
(test-batch-error "(1) in an atom" '(A B C) 2 '(1))
(test-batch-error "(1 x) in an atom" '(A B C) 2 '(1 X))
(test-batch-error "(-1 x) in an atom" '(A B C) 2 '(-1 X))
(test-batch-error "(-2 x) in an atom" '(A B C) 2 '(-2 X))
(test-batch-error "(N x) in an atom" '(A B C) 2 '(N X))
(test-batch-error "(N x) in NIL" '(A NIL C) 2 '(N X))
(test-batch-error "(BI n) in an atom" '(A B C) 2 '(BI 2))
(test-batch-error "F fails from an atom" '(A B C) 2 'F 'A)
(test-edits "F from an atom looks after it"
	    '(A B C) '(2 F C (1 X) OK) '(A B X))
(test-edits "F from an atom in a sublist looks in the rest"
	    '(A (B C) (D E)) '(2 1 F E (1 X) OK) '(A (B C) (D X)))
(test-edits "-n reaches the first element"
	    '((A) B C) '(-3 (1 X) OK) '((X) B C))

(test-batch-error "(BO n) of an atom" '(A B C) '(BO 2))
(test-batch-error "(LO n) of an atom" '(A B C) '(LO 2))
(test-batch-error "(RO n) of an atom" '(A B C) '(RO 2))
(test-batch-error "(RI n m) of an atom" '(A B C) '(RI 2 1))
(test-batch-error "(RI n 0)" '(A (B C) D) '(RI 2 0))
(test-batch-error "(RI n m) past the end" '(A (B C) D) '(RI 2 5))
(test-batch-error "(BI n 0)" '(A B C D) '(BI 2 0))
(test-batch-error "(BI n m) past the end" '(A B C D) '(BI 2 9))
(test-batch-error "(BI n x) not a number" '(A B C D) '(BI 2 X))

(test-batch-error "A list as a command name" '(A B C) '((A B) C))
(test-batch-error "A string as a command name" '(A B C) '("x" C))
(test-batch-error "A string as a command" '(A B C) "x")
(test-batch-error "MARK with a number" '(A B C) '(MARK 3))
(test-batch-error "MARK without a name" '(A B C) '(MARK))
(test-batch-error "US with a number" '(A B C) '(US 3 (1 3)))

;; Lists that end in a dotted pair
(test-batch-error "F fails in a dotted pair" '(A . B) 'F 'C)
(test-edits "F in a dotted list" '(A B . C) '(F B (1 X) OK) '(A X . C))
(test-edits "F goes on after a dotted pair"
	    '((A . B) C) '(1 F C (1 X) OK) '((A . B) X))
(test-edits "-n in a dotted list" '(A (B) . C) '(-1 (1 X) OK) '(A (X) . C))
(let* ((out (make-string-output-stream))
       (*query-io* (make-two-way-stream (make-string-input-stream "") out)))
  (edits '(A B . C) 2 'UP 'P)
  (test-equal "P of a dotted tail" (format nil "--- B . C )~%")
	      (get-output-stream-string out)))

;;; ============================================================
;;; 25. Lisp errors do not leave the editor
;;; ============================================================
(format t "~%--- Lisp errors ---~%")

(test-batch-error "E signals an error in a list of commands"
		  '(A B C) '(1 X) 'E '(error "x") '(2 Y))
(test-equal "E signals an error at the terminal"
	    '(A (X C))
	    (edit-from-string '(A (B C)) "2 E (error \"x\") (1 X) OK " "LISPEDIT"))
(test-equal "E may handle its own errors"
	    '(X B)
	    (edit-from-string '(A B) "E (ignore-errors (error \"x\")) (1 X) OK "
			      "LISPEDIT"))
(test-equal "Malformed command"
	    '(X B C)
	    (edit-from-string '(A B C) "(BI . 2) (1 X) OK " "LISPEDIT"))
(test-equal "Unreadable command: rest of the line is ignored"
	    '(A X C)
	    (edit-from-string '(A B C)
			      (format nil "(1 no-such-pkg::y) (1 Z) OK~%(2 X) OK ")
			      "LISPEDIT"))
(test-equal "End of input still leaves the editor"
	    'END-OF-FILE
	    (edit-from-string '(A B C) "(1 X) " "LISPEDIT"))
(test-equal "End of input in the middle of a command"
	    'END-OF-FILE
	    (edit-from-string '(A B C) "(1 X" "LISPEDIT"))
(test-equal "End of input while reading an argument"
	    'END-OF-FILE
	    (edit-from-string '(A B C) "F" "LISPEDIT"))

;;; ============================================================
;;; 26. R command
;;; ============================================================
(format t "~%--- R command ---~%")

(test-edits "(R NIL x) replaces elements, not list ends"
	    '(A NIL (B NIL) C) '((R NIL X) OK) '(A X (B X) C))
(test-edits "R replaces a dotted end" '(A (B C) (B . C)) '((R C D) OK)
	    '(A (B D) (B . D)))
(test-edits "R does not look inside the replacement"
	    '(A B . A) '((R A (A A)) OK) '((A A) B A A))

(test-edits "R replaces a list" '(CONS (CAR) B) '((R (CAR) (CAR X)) OK)
	    '(CONS (CAR X) B))
(test-edits "R replaces a string" '(A ("s") C) '((R "s" "t") OK) '(A ("t") C))
(test-batch-error "R without any occurrence" '(A B C) '(1 X) '(R Q Z))
(test-batch-error "R does not match cexpr itself" '(A (B) C) 2 '(R (B) Z))

;;; ============================================================
;;; 27. Command arguments are copied
;;; ============================================================
(format t "~%--- Copying ---~%")

(test-edits "ESET command used twice"
	    '(A) '((ESET ADD1 (N Z)) ADD1 ADD1 OK) '(A Z Z))
(test-edits "ESET command used in two places"
	    '((A) (B)) '((ESET ADD1 (N Z)) 1 ADD1 0 2 ADD1 (2 Y) OK)
	    '((A Z) (B Y)))
(test-edits "ESET command that inserts, used in two places"
	    '((A) (B)) '((ESET INS (-1 Z)) 1 INS 0 2 INS (2 Y) OK)
	    '((Z A) (Z Y)))
(test-edits "MBD with two *"
	    '(A (P X)) '(2 (MBD (COND (Q *) (R *))) 2 2 (2 Y) OK)
	    '(A (COND (Q (P Y)) (R (P X)))))
(test-edits "R makes separate copies"
	    '(X X) '((R X (F 1)) 1 (2 9) OK) '((F 9) (F 1)))
(let ((command (list 'N 'D (list 'E))))
  (edits '(A B C) command command 5 '(1 X))
  (test-equal "The caller's commands are not modified"
	      '(N D (E)) command))

;;; ============================================================
;;; 28. Element numbers past the end
;;; ============================================================
(format t "~%--- Past the end ---~%")

(test-batch-error "n past the end" '(A B C) 4)
(test-batch-error "(n) past the end" '(A B C) '(4))
(test-batch-error "(n x) past the end" '(A B C) '(4 X))
(test-batch-error "(-n x) past the end" '(A B C) '(-4 X))
(test-batch-error "(2) with one element" '(A) '(2))
(test-batch-error "(2 x) in a dotted pair" '(A . B) '(2 X))
(test-edits "(n x) at the end" '(A B C) '((3 X) OK) '(A B X))
(test-edits "(-n x) at the end" '(A B C) '((-3 X) OK) '(A B X C))
(test-edits "(A x) after the last element" '(A (B)) '(2 (A X Y) OK) '(A (B) X Y))
(test-edits "(A x) after the only element" '((B)) '(1 (A X) OK) '((B) X))

(test-batch-error "(BI n m) with m before n" '(A B C D) '(BI 3 1))
(test-edits "(BI n n)" '(A B C D) '((BI 3 3) OK) '(A B (C) D))

;;; ============================================================
;;; 29. EDITF
;;; ============================================================
(format t "~%--- EDITF ---~%")

(defun block-fn (x)
  "Doc"
  (declare (ignorable x))
  (if x (return-from block-fn 1))
  2)
(editf block-fn '(r 1 10))
(test-equal "EDITF keeps the block, documentation and declarations"
	    '(10 2 "Doc" T)
	    (list (block-fn t) (block-fn nil) (documentation 'block-fn 'function)
		  (compiled-function-p #'block-fn)))

(defun save-fn (x) (list x))
(editf save-fn '(n 1) 'save)
(test-equal "SAVE does not change the function" '(5) (save-fn 5))
(editf save-fn '(r 1 2) 'save)
(editf save-fn '(r 2 3))
(test-equal "Saved edits are continued"
	    '(LAMBDA (X) (LIST X) 3) (get 'save-fn 'fncell))
(test-equal "OK removes the saved edit" nil (get 'save-fn 'edit-save))
(editf save-fn '(n old) 'save)
(defun save-fn (x) (list x 'new))
(let ((*query-io* (make-two-way-stream (make-string-input-stream "")
				       (make-broadcast-stream))))
  (editf save-fn '(r new newer)))
(test-equal "A saved edit of an older definition is not used"
	    '(5 NEWER) (save-fn 5))

;;; ============================================================
;;; 30. MAKEFILE contents
;;; ============================================================
(format t "~%--- MAKEFILE contents ---~%")

(defpackage "LISPEDIT-TEST-3"
  (:use "COMMON-LISP")
  (:shadowing-import-from "LISPEDIT" "DEFUN" "DEFMACRO" "LOAD"))
(in-package "LISPEDIT-TEST-3")

(defun double (x) (* x 2))
(defmacro twice (x) `(progn ,x ,x))
(cl:defun no-source (x) x)
(cl:defmacro no-source-macro (x) x)
(cl:defconstant five 5)
(cl:defvar *data* (list 1 "two" #\3 'four))
(cl:defvar *long* (list 1 2 3 4 5 '(6 (7 (8)))))
(cl:defvar *circular* (let ((x (list 1 2))) (setf (cddr x) x)))
(cl:defvar *unreadable* (list 1 (make-broadcast-stream)))
(cl:defvar *table* (list 1 (make-hash-table)))

(cl:defvar lispedit::*makefile-warning* nil)
(let ((*package* (find-package "LISPEDIT-TEST-3"))
      (*print-length* 2)
      (*print-level* 2)
      (fname "/tmp/lispedit-test-output.lisp"))
  (handler-bind ((warning #'(lambda (c)
			      (setq lispedit::*makefile-warning* (princ-to-string c))
			      (muffle-warning c))))
    (lispedit:makefile fname))
  (fmakunbound 'double)
  (fmakunbound 'twice)
  (setq *data* nil *long* nil *circular* nil)
  (handler-bind ((warning #'muffle-warning))
    (lispedit:load fname))
  (delete-file fname)
  (lispedit::test-equal "Functions are restored" 10 (double 5))
  (lispedit::test-equal "Macros are restored" '(progn a a)
			(macroexpand-1 '(twice a)))
  (lispedit::test-equal "Variables are restored" '(1 "two" #\3 four) *data*)
  (lispedit::test-equal "Print limits are ignored"
			'(1 2 3 4 5 (6 (7 (8)))) *long*)
  (lispedit::test-equal "Circular values are restored" t
			(and (eql 2 (cadr *circular*))
			     (eq *circular* (cddr *circular*))))
  (lispedit::test-equal "Constants may be loaded again" 5 five)
  (lispedit::test-equal "Functions without source are left alone" 3 (no-source 3))
  (lispedit::test-equal "What was not saved is reported"
			'(t t t nil nil)
			(mapcar #'(lambda (name)
				    (and (search name lispedit::*makefile-warning*) t))
				'("NO-SOURCE" "NO-SOURCE-MACRO" "*UNREADABLE*"
				  "DOUBLE" "FIVE"))))
(in-package "LISPEDIT")

;; A package that uses our DEFUN only by its full name
(defpackage "LISPEDIT-TEST-4" (:use "COMMON-LISP"))
(let ((*package* (find-package "LISPEDIT-TEST-4"))
      (fname "/tmp/lispedit-test-output.lisp"))
  (eval (read-from-string "(lispedit:defun f4 (x) (list x))"))
  (makefile fname)
  (fmakunbound (read-from-string "f4"))
  (handler-bind ((warning #'muffle-warning))
    (load fname))
  (delete-file fname)
  (test-equal "MAKEFILE in a package without the shadowing-import"
	      '(1) (eval (read-from-string "(f4 1)")))
  (test-equal "Loading it does not change the package"
	      'cl:defun (read-from-string "defun")))

;;; ============================================================
;;; 31. UNDO
;;; ============================================================
(format t "~%--- UNDO ---~%")

(test-edits "UNDO" '(A B C) '((1 X) UNDO OK) '(A B C))
(test-edits "UNDO only undoes the last change"
	    '(A B C) '((1 X) (2 Y) UNDO OK) '(X B C))
(test-edits "UNDO twice" '(A B C) '((1 X) (2 Y) (3) UNDO UNDO OK) '(X B C))
(test-edits "UNDO skips commands that change nothing"
	    '(A (B) C) '((1 X) 2 1 0 UNDO OK) '(A (B) C))
(test-edits "UNDO restores the position"
	    '(A (B C) D) '(2 (1 X) ! UNDO (2 Y) OK) '(A (B Y) D))
(test-edits "!UNDO" '(A (B C) D) '((1 X) 2 (N E) (=) !UNDO (3 Z) OK)
	    '(A (B C) Z))
(test-batch-error "Nothing to UNDO" '(A B C) 'UNDO)
(test-batch-error "Nothing to !UNDO" '(A B C) '(1 X) 'UNDO '!UNDO)
(dolist (command '((1) (2) (1 X Y) (2 X Y) (-1 X Y) (-3 X Y) (N X Y) (BI 2 3)
		   (BI 1) (BO 2) (BO 3) (LI 2) (LO 2) (RO 2) (RI 2 1) (R B Z)
		   (R (E F) (G B)) (2 NIL)))
  (test-edits (format nil "UNDO of ~S" command)
	      '(A (B C) (D) (E F) B) (list command 'UNDO 'OK)
	      '(A (B C) (D) (E F) B)))
(dolist (command '((=) (= X Y) (A X Y) (B X Y) (MBD (Q * *)) (XTR 2) (1) (R C Z)))
  (test-edits (format nil "UNDO of ~S in a sublist" command)
	      '(A (B C) (B C)) (list 2 command 'UNDO '(N Z) 'OK)
	      '(A (B C Z) (B C))))
(test-edits "UNDO of a user command undoes all of it"
	    '(A B C) '((ESET TWO (1 X) (2 Y)) TWO UNDO OK) '(A B C))
(test-equal "A failed command changes nothing"
	    '(A (B C) Z)
	    (edit-from-string '(A (B C) D)
			      "(ESET BAD 2 (1 X) (9 Y)) BAD (3 Z) OK " "LISPEDIT"))
(test-batch-error "Endless recursion" '(A B C) '(ESET LOOP1 LOOP1) 'LOOP1)
(test-equal "OK in a user command"
	    '((X B C) OK)
	    (multiple-value-list (edits '(A B C) '(ESET DONE (1 X) OK) 'DONE '(2 Y))))

;;; ============================================================
;;; 32. BK and NX
;;; ============================================================
(format t "~%--- BK and NX ---~%")

(test-edits "BK" '(A (B) C) '(3 BK (1 X) OK) '(A (X) C))
(test-edits "BK from a tail" '(A (B) C) '(F C BK (1 X) OK) '(A (X) C))
(test-edits "NX after F of an atom" '(A B (C) D) '(F B NX (1 X) OK) '(A B (X) D))
(test-edits "BK from a repeated atom" '(A B A C) '(3 BK (= Z) OK) '(A Z A C))
(test-edits "(NX n)" '(A B C D) '(1 (NX 2) (= X) OK) '(A B X D))
(test-edits "(BK n)" '(A B C D) '(4 (BK 2) (= X) OK) '(A X C D))
(test-edits "(NX -n)" '(A B C D) '(4 (NX -3) (= X) OK) '(X B C D))
(test-edits "0 after NX from a tail" '(A B C D) '(3 UP NX 0 (1 X) OK) '(X B C D))
(test-batch-error "BK at the start" '(A B C) 1 'BK)
(test-batch-error "(NX n) too far" '(A B C) 1 '(NX 3))
(test-batch-error "(NX 0)" '(A B C) 1 '(NX 0))
(test-batch-error "BK at the top level" '(A B C) 'BK)

;;; ============================================================
;;; 33. DELETE
;;; ============================================================
(format t "~%--- DELETE ---~%")

(test-edits "DELETE" '(A (B C) D) '(2 DELETE OK) '(A D))
(test-edits "DELETE leaves the next expression first"
	    '(A (B C) D) '(2 DELETE (1 X) OK) '(A X))
(test-edits "DELETE the last element" '(A B C) '(3 DELETE OK) '(A B))
(test-edits "DELETE the last element leaves the one before it first"
	    '(A B C) '(3 DELETE (1 X) OK) '(A X))
(test-edits "DELETE the second of two" '(A B) '(2 DELETE (1 X) OK) '(X))
(test-edits "DELETE the only element leaves NIL"
	    '(A (B) C) '(2 1 DELETE OK) '(A NIL C))
(test-edits "(=) of the only element leaves NIL"
	    '(COND ((MEMB X Y)) (T Y)) '(F MEMB DELETE OK) '(COND NIL (T Y)))
(test-edits "DELETE after F of an atom" '(A B C D) '(F C DELETE OK) '(A B D))
(test-batch-error "DELETE the only element of the top level" '(A) 1 'DELETE)
(test-batch-error "DELETE at the top level" '(A B) 'DELETE)
(test-edits "UNDO of DELETE" '(A (B) C) '(2 1 DELETE UNDO (= X) OK) '(A (X) C))
(test-edits "UNDO of DELETE at the end" '(A B C) '(3 DELETE UNDO (= X) OK) '(A B X))

(test-edits "MBD without *" '(A (P Y)) '(2 (MBD SETQ X) OK) '(A (SETQ X (P Y))))
(test-edits "MBD without * leaves the larger expression current"
	    '(A (P Y)) '(2 (MBD RETURN) (1 Z) OK) '(A (Z (P Y))))

;;; ============================================================
;;; 34. Patterns
;;; ============================================================
(format t "~%--- Patterns ---~%")

(test-edits "F (x &)" '(A (NUL X) (NUL Y Z)) '(F (NUL & &) (1 Q) OK) '(A (NUL X) (Q Y Z)))
(test-edits "F (x --)" '(A (CDR) (CDR X Y)) '(2 (N W) ! F (CDR X --) (1 Q) OK)
	    '(A (CDR W) (Q X Y)))
(test-edits "-- matches no elements" '(A (CDR)) '(F (CDR --) (1 Q) OK) '(A (Q)))
(test-edits "-- in the middle" '(Z (A B C) (A B C (D) E)) '(F (A -- (&) --) (1 Q) OK)
	    '(Z (A B C) (Q B C (D) E)))
(test-batch-error "-- must be followed by a match" '(Z (A B C (D) E)) 'F '(A -- (&)))
(test-edits "& in a dotted pair" '(Z (A . B)) '(F (A . &) (1 Q) OK) '(Z (Q . B)))
(test-edits "*ANY*" '(Z (A) (B)) '(F ((*ANY* B C)) (1 Q) OK) '(Z (A) (Q)))
(test-edits "$ in F" '(Z (VERYLONGATOM X)) '(F VER$ (1 Q) OK) '(Z (Q X)))
(test-edits "$ matches a string" '(Z "VERYLONG") '(F $LONG$ (1 Q) OK) '(Z Q))
(test-batch-error "$ only matches where it is" '(Z VERYLONGATOM) 'F '$LONG)
(test-edits "F (x --) in the first element" '((A B) C) '(F (A --) (1 Q) OK) '((Q B) C))
(test-edits "Patterns do not depend on the package"
	    '(Z (A B)) '(F (A cl-user::&) (1 Q) OK) '(Z (Q B)))
(let* ((out (make-string-output-stream))
       (*query-io* (make-two-way-stream (make-string-input-stream "") out)))
  (edits '(Z (SETQ VERYLONG X)) 'F '(SETQ VER$ &))
  (test-equal "F shows what $ matched" (format nil "=VERYLONG~%")
	      (get-output-stream-string out)))

(test-edits "R with &" '(A (SETQ X 1) (SETQ Y 2) (SETQ X 3))
	    '((R (SETQ X &) (PRINT $)) OK)
	    '(A (PRINT (SETQ X 1)) (SETQ Y 2) (PRINT (SETQ X 3))))
(test-edits "R with $ at the end" '(FOO FOO2 (XFOO1)) '((R FOO$ FIE$) OK)
	    '(FIE FIE2 (XFOO1)))
(test-edits "R with two $" '(FOO FOO2 (XFOO1)) '((R $FOO$ $FIE$) OK)
	    '(FIE FIE2 (XFIE1)))
(test-edits "R only replaces the first in each name" '(LIST (CADR X) (CADDR Y))
	    '((R $D$ $A$) OK) '(LIST (CAAR X) (CAADR Y)))
(test-edits "R with $ only in the pattern" '(AND/OR) '((R $/$ $) OK) '(AND))
(test-edits "R with $ in a list" '(FOO1 FLU1) '((R $1 (CAR $)) OK)
	    '((CAR FOO) (CAR FLU)))
(test-edits "R with $ in strings" '("FOOX" B) '((R FOO$ FIE$) OK) '("FIEX" B))
(test-edits "$ in a string pattern is an ordinary character"
	    '("$5" "X5") '((R "$5" "$6") OK) '("$6" "X5"))
(test-edits "UNDO of R with $" '(FOO1 (FOO2)) '((R FOO$ FIE$) UNDO OK) '(FOO1 (FOO2)))

;;; ============================================================
;;; 35. Locations
;;; ============================================================
(format t "~%--- Locations ---~%")

(test-edits "LC"
	    '(Z (COND (A B)) (COND (C D E))) '((LC COND 2 1) (= X) OK)
	    '(Z (COND (X B)) (COND (C D E))))
(test-edits "LC goes on if a command fails"
	    '(Z (COND (A B)) (COND (C D E))) '((LC COND 2 3) (= X) OK)
	    '(Z (COND (A B)) (COND (C D X))))
(test-batch-error "LC fails" '(Z (COND (A B)) (COND (C D E))) '(LC COND 2 4))
(test-batch-error "LC with a command that always fails" '(Z (COND (A B))) '(LC COND 0 99))
(test-edits "LC with a list to search for"
	    '(Z (PRINT Y) (PRINT X)) '((LC (PRINT X)) (1 Q) OK) '(Z (PRINT Y) (Q X)))
(test-edits "LC with a string" '(Z (PRINT "a")) '((LC "a") (1 X) OK) '(Z (PRINT X)))
(test-batch-error "LC without a location" '(A B) '(LC))
(test-edits "LC can leave cexpr" '(Z (A) (B C)) '(2 (LC C) (1 X) OK) '(Z (A) (B X)))
(test-batch-error "LCL can't leave cexpr" '(Z (A) (B C)) 2 '(LCL C))
(test-edits "LCL" '(Z (A (C D)) (C E)) '(2 (LCL C 2) (= X) OK) '(Z (A (C X)) (C E)))
(test-edits "Moving up after LCL"
	    '(Z (A (C D)) E) '(2 (LCL C) 0 0 (1 X) OK) '(X (A (C D)) E))
(test-batch-error "Unknown commands are only searched for in a location"
		  '(A B) 'B)
(test-edits "XTR with an atom as location"
	    '(Z (COND ((NULL L) NIL) (T (PRINT L)))) '(2 (XTR PRINT) OK) '(Z (PRINT L)))
(test-edits "XTR with a list as location"
	    '(Z (COND ((NULL L) NIL) (T (PRINT L)))) '(2 (XTR (PRINT L)) OK) '(Z (PRINT L)))
(test-edits "XTR of a list makes it current"
	    '(Z (COND (T (PRINT L)))) '(2 (XTR 2 2) (1 Q) OK) '(Z (Q L)))
(test-edits "XTR of an atom makes it the first of a tail"
	    '(Z (COND (X Y)) W) '(2 (XTR Y) (2 Q) OK) '(Z Y Q))
(test-batch-error "XTR does not look outside of cexpr" '(Z (A) (PRINT L)) 2 '(XTR PRINT))
(test-edits "XTR of NIL" '(Z (A NIL)) '(2 (XTR 2) OK) '(Z NIL))

;;; ============================================================
;;; 36. INSERT, REPLACE and DELETE
;;; ============================================================
(format t "~%--- INSERT, REPLACE and DELETE ---~%")

(test-edits "INSERT BEFORE" '(PROG (X) (PRINT X)) '((INSERT LAB BEFORE PRINT) OK)
	    '(PROG (X) LAB (PRINT X)))
(test-edits "INSERT AFTER" '(A (B C) D) '((INSERT X Y AFTER 2) OK) '(A (B C) X Y D))
(test-edits "INSERT AFTER at the end of a sublist"
	    '(LAMBDA (X) (PROG (X) (F X))) '((INSERT (RETURN) AFTER PROG -1) OK)
	    '(LAMBDA (X) (PROG (X) (F X) (RETURN))))
(test-edits "INSERT FOR" '(A (B C) D) '((INSERT X Y FOR C) OK) '(A (B X Y) D))
(test-edits "INSERT does not move" '(A (B C) D) '(2 (INSERT X AFTER 1) (N Y) OK)
	    '(A (B X C Y) D))
(test-edits "INSERT before cexpr keeps its position"
	    '(A (B C) D) '(2 (INSERT X BEFORE ! 1) (N Y) OK) '(X A (B C Y) D))
(test-edits "INSERT BEFORE HERE" '(A (B C) D) '(2 (INSERT X BEFORE HERE) (N Y) OK)
	    '(A X (B C Y) D))
(test-edits "REPLACE WITH" '(Z (COND (A B) (T C))) '((REPLACE COND -1 WITH (T D)) OK)
	    '(Z (COND (A B) (T D))))
(test-edits "REPLACE BY" '(A B C) '((REPLACE 2 BY X Y) OK) '(A X Y C))
(test-edits "CHANGE TO" '(A (B C) D) '((CHANGE C TO X) OK) '(A (B X) D))
(test-edits "REPLACE without a location" '(A (B C) D) '(2 (REPLACE WITH X) OK) '(A X D))
(test-edits "REPLACE a list that contains cexpr"
	    '(A (B (C)) D) '(2 2 (REPLACE ! 2 WITH X) (1 Q) OK) '(Q X D))
(test-edits "DELETE at a location" '(A (B C) D) '((DELETE C) (3 X) OK) '(A (B) X))
(test-edits "DELETE the form with a name" '(A (SETQ X Y) D) '((DELETE SETQ) OK) '(A D))
(test-batch-error "INSERT without a keyword" '(A B C) '(INSERT X 2))
(test-batch-error "REPLACE without a keyword" '(A B C) '(REPLACE 2 X))
(test-batch-error "REPLACE at a location that does not exist" '(A B C) '(REPLACE Q WITH X))
(test-edits "UNDO of INSERT" '(A (B C) D) '((INSERT X AFTER C) UNDO OK) '(A (B C) D))

(test-edits "E in a location is searched for"
	    '(A (B E) C) '((INSERT X BEFORE E) (LC E) (= Y) OK) '(A (B X Y) C))

;;; ============================================================
;;; 37. MOVE
;;; ============================================================
(format t "~%--- MOVE ---~%")

(test-edits "MOVE TO AFTER" '(A B C D) '((MOVE 2 TO AFTER 4) OK) '(A C D B))
(test-edits "MOVE TO BEFORE" '(A B C D) '((MOVE 4 TO BEFORE 2) OK) '(A D B C))
(test-edits "MOVE TO BEFORE the first" '(A B C) '((MOVE 3 TO BEFORE 1) OK) '(C A B))
(test-edits "MOVE the first" '(A B C) '((MOVE 1 TO AFTER 3) OK) '(B C A))
(test-edits "MOVE TO ="
	    '(PROG ((L L)) (EDLOC (CDDR C)) (RETURN (CAR L))) '((MOVE 2 TO = CAR) OK)
	    '(PROG (EDLOC (CDDR C)) (RETURN ((L L)))))
(test-edits "MOVE TO N" '((SELECTQ O) (RETURN X) LP) '((MOVE 2 TO N 1) OK)
	    '((SELECTQ O (RETURN X)) LP))
(test-edits "MOVE out of a list" '(A (B C D) E) '((MOVE C TO AFTER E) OK) '(A (B D) E C))
(test-edits "MOVE out of a list to before it"
	    '(A (B (C) D) E) '((MOVE 2 2 TO BEFORE 2) OK) '(A (C) (B D) E))
(test-edits "MOVE the only element" '(A ((C)) E) '((MOVE 2 1 TO AFTER 3) OK) '(A NIL E (C)))
(test-edits "MOVE a part over the whole" '(A (B (C) D) E) '((MOVE 2 2 TO = 2) OK) '(A (C) E))
(test-edits "MOVE a repeated atom" '(A B A C) '((MOVE 3 TO AFTER 4) OK) '(A B C A))
(test-edits "MOVE to before itself" '(A B C) '((MOVE 2 TO BEFORE 2) OK) '(A B C))
(test-edits "MOVE to after itself" '(A (B) C) '((MOVE 2 TO AFTER 2) OK) '(A (B) C))
(test-edits "MOVE does not change cexpr"
	    '(A (B C) D) '(2 (MOVE ! 1 TO AFTER 2) (N X) OK) '((B C A X) D))
(test-edits "MOVE TO N HERE" '(A (B) (C)) '(2 (MOVE (C) TO N HERE) (N X) OK) '(A (B (C) X)))
(test-edits "MOVE cexpr goes along"
	    '(A (B) (C D)) '(2 (MOVE TO AFTER D) 1 (N X) OK) '(A (C D (B X))))
(test-edits "MOVE cexpr goes along with BEFORE"
	    '(A (B) (C D)) '(2 (MOVE TO BEFORE D) 1 (N X) OK) '(A (C (B X) D)))
(test-batch-error "MOVE into itself" '(A (B C) D) '(MOVE 2 TO AFTER C))
(test-batch-error "MOVE to the end of itself" '(A (B C) D) '(MOVE 2 TO N 2))
(test-batch-error "MOVE over itself" '(A (B C) D) '(MOVE 2 TO = 2))
(test-batch-error "MOVE the top level" '(A (B C) D) '(MOVE TO AFTER 2))
(test-batch-error "MOVE without TO" '(A B C) '(MOVE 2 AFTER 3))
(test-batch-error "MOVE without a command" '(A B C) '(MOVE 2 TO))
(test-edits "UNDO of MOVE" '(A (B (C) D) E) '((MOVE 2 2 TO BEFORE 2) UNDO OK)
	    '(A (B (C) D) E))

;;; ============================================================
;;; 38. Macros
;;; ============================================================
(format t "~%--- Macros ---~%")

(test-edits "M with an atom" '(A (B) C) '((M BX BK (1 X)) 3 BX OK) '(A (X) C))
(test-edits "M with parameters"
	    '(A B C D) '((M (PUT) (N V) (N V)) (PUT 2 X) (PUT 3 Y) OK) '(A X Y D))
(test-edits "Parameters are replaced at the same time"
	    '(A B) '((M (TWO) (P1 P2) (N P1 P2)) (TWO P2 Q) OK) '(A B P2 Q))
(test-edits "Missing arguments are NIL" '(A) '((M (TWO) (P1 P2) (N P1 P2)) (TWO X) OK)
	    '(A X NIL))
(test-edits "M with all arguments" '(A) '((M (ADD) ARGS (N . ARGS)) (ADD X Y) OK) '(A X Y))
(test-edits "M without parameters" '(A) '((M (ADDZ) NIL (N Z)) (ADDZ) (ADDZ) OK) '(A Z Z))
(test-edits "Atom and list definitions are independent"
	    '(A) '((M BOTH (N ATOM)) (M (BOTH) (Y) (N Y)) BOTH (BOTH LIST) OK) '(A ATOM LIST))
(test-edits "M may use other definitions"
	    '(A) '((M M1 (N X)) (M M2 M1 M1) M2 OK) '(A X X))
(test-edits "Redefining a command"
	    '(A (B) C) '((M NX (ORIGINAL BK)) 3 NX (1 X) (M NX) OK) '(A (X) C))
(test-edits "Commands do not use definitions of the user"
	    '(A (B) C) '((M UP (99)) 2 (= X) (M UP) OK) '(A X C))
(test-edits "M in a location" '(Z (P1 (A B))) '((M SECOND1 2) (LC A SECOND1) (= X) OK)
	    '(Z (P1 (A X))))
(test-edits "M with LC" '(Z (A) (A B)) '((M (2ND) X (LC . X) (LC . X)) (2ND A) (N Q) OK)
	    '(Z (A) (A B Q)))
(test-batch-error "Removed definition" '(A) '(M GONE (N X)) '(M GONE) 'GONE)
(test-batch-error "Removed list definition" '(A) '(M (GONE) (Y) (N Y)) '(M (GONE)) '(GONE 1))
(test-batch-error "M without a name" '(A) '(M 3 P))
(test-edits "UNDO of a list macro"
	    '(A B C D) '((M (PUT2) (V) (1 V) (2 V)) (PUT2 X) UNDO OK) '(A B C D))

;;; ============================================================
;;; 39. Output
;;; ============================================================
(format t "~%--- Output ---~%")

(cl:defun output-of (function)
  "What FUNCTION prints on *QUERY-IO*"
  (let* ((out (make-string-output-stream))
	 (*query-io* (make-two-way-stream (make-string-input-stream "") out)))
    (funcall function)
    (get-output-stream-string out)))

(test-equal "P of a tail shows strings and symbols as they are read"
	    (format nil "--- \"b c\" |x y| (D \"e\") )~%")
	    (output-of #'(lambda ()
			   (edits '(A "b c" |x y| (D "e")) 2 'UP 'P))))

;;; ============================================================
;;; 40. Changing the top level
;;; ============================================================
(format t "~%--- Changing the top level ---~%")

(test-edits "(= x) at the top level" '(A B) '((= (X Y Z)) (2 Q) OK) '(X Q Z))
(test-edits "MBD at the top level" '(PRINT X) '((MBD (COND (T *))) OK)
	    '(COND (T (PRINT X))))
(test-edits "MBD without * at the top level" '(PRINT X) '((MBD RETURN) (1 Q) OK)
	    '(Q (PRINT X)))
(test-edits "MBD with two * at the top level"
	    '(P X) '((MBD (Q * *)) 2 (2 Y) OK) '(Q (P Y) (P X)))
(test-edits "XTR at the top level"
	    '(COND ((NULL L) NIL) (T (PRINT L))) '((XTR 3 2) (2 M) OK) '(PRINT M))
(test-edits "REPLACE at the top level" '(A (B C)) '(2 (REPLACE ! WITH (X Y)) OK) '(X Y))
(test-edits "UNDO at the top level" '(PRINT X) '((MBD RETURN) UNDO OK) '(PRINT X))
(test-batch-error "(= x y) at the top level" '(A B) '(= (X) (Y)))
(test-batch-error "(= x) with an atom at the top level" '(A B) '(= X))
(test-batch-error "XTR of an atom at the top level" '(A B) '(XTR 2))
(test-batch-error "MBD of two expressions at the top level" '(A B) '(MBD (X *) (Y *)))

;;; ============================================================
;;; 41. EDITF and SETF functions
;;; ============================================================
(format t "~%--- EDITF and SETF functions ---~%")

(defun no-def-fn (x) (list x))
(test-equal "EDITF does not store what is not a definition"
	    '("NOT A DEFINITION" (LAMBDA (X) (LIST X)) (5))
	    (list (subseq (output-of #'(lambda () (editf no-def-fn '(mbd progn)))) 0 16)
		  (get 'no-def-fn 'fncell)
		  (no-def-fn 5)))
(editf no-def-fn '(xtr 2) 3 '(n 1))
(test-equal "That edit can be continued" '(5 1) (no-def-fn 5))

(defun (setf third-of) (new x) (setf (third x) new) new)
(test-equal "DEFUN of a SETF function" '((A B Z) Z)
	    (let ((x (list 'A 'B 'C)))
	      (list x (setf (third-of x) 'Z))))
(editf (setf third-of) '(r third second))
(test-equal "EDITF of a SETF function" '(A Z C)
	    (let ((x (list 'A 'B 'C)))
	      (setf (third-of x) 'Z)
	      x))
(editf (setf third-of) '(r second first) 'save)
(editf (setf third-of) '(r first third))
(test-equal "SAVE of a SETF function" '(A B Z)
	    (let ((x (list 'A 'B 'C)))
	      (setf (third-of x) 'Z)
	      x))
(let ((fname "/tmp/lispedit-test-output.lisp"))
  (handler-bind ((warning #'muffle-warning))
    (makefile fname)
    (fmakunbound '(setf third-of))
    (with-open-file (s fname)
      (do ((form (read s nil s) (read s nil s)))
	  ((eq form s))
	(when (equal (cadr form) '(setf third-of))
	  (eval form)))))
  (delete-file fname)
  (test-equal "MAKEFILE saves a SETF function" '(A B Z)
	      (let ((x (list 'A 'B 'C)))
		(funcall (fdefinition '(setf third-of)) 'Z x)
		x)))

;;; ============================================================
;;; 42. LOAD
;;; ============================================================
(format t "~%--- LOAD ---~%")

(defvar *load-results* nil)
(let ((fname "/tmp/lispedit-test-output.lisp"))
  (with-open-file (s fname :direction :output :if-exists :supersede)
    (format s "(in-package \"COMMON-LISP-USER\")~%:eof~%~
               (push *package* lispedit::*load-results*)~%"))
  (test-equal "LOAD returns true" t (load fname))
  (test-equal "LOAD goes on after :EOF, and obeys IN-PACKAGE"
	      (list (find-package "COMMON-LISP-USER")) *load-results*)
  (test-equal "IN-PACKAGE has no effect after LOAD"
	      (find-package "LISPEDIT") *package*)
  (test-equal "LOAD with keyword arguments" '(t t)
	      (let* ((result nil)
		     (text (with-output-to-string (*standard-output*)
			     (setq result (load fname :verbose t :print t)))))
		(list result (and (search ":EOF" text) t))))
  (delete-file fname)
  (test-equal "LOAD of a missing file with :IF-DOES-NOT-EXIST NIL"
	      nil (load fname :if-does-not-exist nil))
  (test-equal "LOAD of a missing file" 'ERROR
	      (handler-case (load fname)
		(file-error () 'ERROR))))

(test-equal "NOT EDITABLE is printed like other messages"
	    (format nil "NOT EDITABLE~%") (output-of #'(lambda () (edits 'A))))

(cl:defvar *save-var* '(A B))
(cl:defun type-commands (commands function)
  (let ((*query-io* (make-two-way-stream (make-string-input-stream commands)
					 (make-broadcast-stream))))
    (funcall function)))
(defun save-value (function)
  (type-commands "" function)
  *save-var*)

(test-equal "SAVE in EDITV does not change the variable" '(A B)
	    (save-value #'(lambda () (editv *save-var* '(1 X) 'SAVE))))
(test-equal "EDITV continues the saved edit" '(X Y)
	    (save-value #'(lambda () (editv *save-var* '(2 Y)))))
(test-equal "OK ends the saved edit" nil (get '*save-var* 'value-edit-save))

(setq *save-var* '(A (B C) D))
(test-equal "SAVE keeps the position and marks" '(M (B Y) N)
	    (save-value #'(lambda ()
			    (editv *save-var* 1 '(mark m) '! 3 '(mark n) '! 2 'SAVE)
			    (editv *save-var* '(2 Y) '(/ M) '(= M) '(/ N) '(= N)))))

(setq *save-var* '(A (B C) D))
(test-equal "SAVE keeps / and /P" '(A (X C) Z)
	    (save-value #'(lambda ()
			    (editv *save-var* 'F 'B 'P '! 'P 'SAVE)
			    (editv *save-var* '/P '(1 X) '! '(3 Z)))))

(setq *save-var* '(A B C))
(test-equal "STOP leaves the saved edit as it was" '(X B Z)
	    (save-value #'(lambda ()
			    (editv *save-var* '(1 X) 'SAVE)
			    (editv *save-var* '(2 Y) '(1) 'STOP)
			    (editv *save-var* '(3 Z)))))

(setq *save-var* '(A B C))
(test-equal "UNDO is blocked after SAVE" '(A B C)
	    (save-value #'(lambda ()
			    (editv *save-var* '(1 X) 'SAVE)
			    (editv *save-var* 'UNDO))))
(test-equal "UNBLOCK after SAVE" '(A B Z)
	    (save-value #'(lambda ()
			    (editv *save-var* '(2 Y) 'UNDO 'UNBLOCK 'UNDO '(3 Z)))))

(setq *save-var* '(A B C))
(test-equal "SAVE twice" '(X Y Z)
	    (save-value #'(lambda ()
			    (editv *save-var* '(1 X) 'SAVE)
			    (editv *save-var* '(2 Y) 'SAVE)
			    (editv *save-var* '(3 Z)))))

(setq *save-var* (list 'A 'B 'C))
(test-equal "A saved edit is ignored if the value was changed" '(A Q Z)
	    (save-value #'(lambda ()
			    (editv *save-var* '(1 X) 'SAVE)
			    (setf (second *save-var*) 'Q)
			    (editv *save-var* '(3 Z)))))

(setf (symbol-plist 'save-sym) (list 'P1 1 'P2 2))
(type-commands "" #'(lambda () (editp save-sym '(2 5) 'SAVE)))
(test-equal "SAVE in EDITP does not change the properties" 1 (get 'save-sym 'P1))
(type-commands "" #'(lambda () (editp save-sym '(4 6))))
(test-equal "EDITP continues the saved edit" '(P1 5 P2 6) (symbol-plist 'save-sym))
(test-equal "EDITV and EDITP type SAVE and OK" '(X Y)
	    (progn
	      (setq *save-var* '(A B))
	      (type-commands "(1 X) SAVE (2 Z) OK " #'(lambda () (editv *save-var*)))
	      (type-commands "(2 Y) OK " #'(lambda () (editv *save-var*)))
	      *save-var*))

(defun save-fn2 (x) (list x 1))
(type-commands "" #'(lambda ()
		      (editf save-fn2 'F 'LIST 'SAVE)
		      (editf save-fn2 '(3 2))))
(test-equal "SAVE in EDITF keeps the position" '(5 2) (save-fn2 5))

(test-edits "TEST and !UNDO" '(A B C) '((1 X) TEST (2 Y) (3 Z) !UNDO OK) '(X B C))
(test-edits "UNBLOCK" '(A B C) '((1 X) TEST (2 Y) !UNDO UNBLOCK UNDO OK) '(A B C))
(test-batch-error "UNDO after TEST" '(A B C) '(1 X) 'TEST 'UNDO)
(test-batch-error "!UNDO after TEST" '(A B C) '(1 X) 'TEST '!UNDO)
(test-batch-error "UNBLOCK without a block" '(A B C) '(1 X) 'UNBLOCK)

;;; ============================================================
;;; 43. Evaluation and control
;;; ============================================================
(format t "~%--- Evaluation and control ---~%")

(defvar *test-value* nil)
(test-edits "IF in a location"
	    '(Z (PLUS X Y) (PLUS X 3)) '((LC PLUS (IF (NUMBERP (CEXPR 3)))) (1 Q) OK)
	    '(Z (PLUS X Y) (Q X 3)))
(test-batch-error "IF false" '(A B) '(IF NIL))
(test-batch-error "IF with an error in the condition" '(A B) '(IF (error "x")))
(test-batch-error "IF false with one list" '(A B) '(IF NIL ((1 X))))
(test-edits "IF true" '(A B) '((IF (EQ (CEXPR 1) 'A) ((1 X)) ((2 Y))) OK) '(X B))
(test-edits "IF else" '(A B) '((IF (EQ (CEXPR 1) 'B) ((1 X)) ((2 Y))) OK) '(A Y))
(test-edits "IF with NIL" '(A B) '((IF T NIL ((1 X))) (2 Y) OK) '(A Y))
(test-edits "ORR takes the first that works"
	    '(A B) '((ORR ((1 X) 9) (2 (1 Y)) ((2 Y)) ((1 Z))) OK) '(A Y))
(test-edits "ORR with atoms" '(A (B C) D) '(2 1 NX (ORR NX (0 NX) NIL) (= X) OK)
	    '(A (B C) X))
(test-edits "ORR with NIL" '(A B) '((ORR NX NIL) (1 X) OK) '(X B))
(test-batch-error "ORR fails" '(A B) '(ORR NX (9)))
(test-edits "LP" '(Z (PRINT A) (Q (PRINT B))) '((LP F PRINT (N T)) OK)
	    '(Z (PRINT A T) (Q (PRINT B T))))
(test-edits "LP with IF" '(Z (PRINT A) (PRINT B 1))
	    '((LPQ F PRINT (IF (CEXPR 3) NIL ((N T)))) OK) '(Z (PRINT A T) (PRINT B 1)))
(test-edits "LP with ORR" '(Z (PRINT A) (PRINT B 1))
	    '((LPQ F PRINT (ORR (3 0) ((N T)))) OK) '(Z (PRINT A T) (PRINT B 1)))
(test-edits "LP undoes the incomplete execution"
	    '(A B C D E) '((LPQ (N X) (1) (1) (IF (CDDR (CEXPR)))) OK) '(E X X))
(test-edits "LP stays at the last complete execution"
	    '(A (B 1) (B 2) C) '((LPQ F B) (1 X) OK) '(A (B 1) (X 2) C))
(test-edits "UNDO of LP" '(A B C) '((LPQ (2)) UNDO OK) '(A B C))
(test-equal "LP says how often" (format nil "2 OCCURRENCES~%")
	    (output-of #'(lambda () (edits '(A B C) '(LP (2))))))
(let ((*edmaxloop* 5))
  (test-equal "LP that does not end"
	      (format nil "MAXLOOP EXCEEDED~%5 OCCURRENCES~%")
	      (output-of #'(lambda () (edits '(A) '(LP (N X)))))))
(test-edits "I" '(A B C) '((I 2 (LIST 'X (CEXPR 1))) OK) '(A (X A) C))
(test-edits "I evaluates the command" '(A B) '((I (CAR '(N)) (+ 1 2)) OK) '(A B 3))
(test-edits "COMS" '(A B) '((COMS (LIST 1 ''X) NIL (LIST 'N (CEXPR 1))) OK)
	    '('X B 'X))
(test-edits "COMSQ" '(A B) '((COMSQ (1 X) (2 Y)) OK) '(X Y))
(test-edits "(S x loc)" '(A (B C) D) '((S *TEST-VALUE* 2 1) (I N *TEST-VALUE*) OK)
	    '(A (B C) D B))
(test-edits "(S x) can be used by US" '(A (B C)) '(2 (S *TEST-VALUE*) 0 (US *TEST-VALUE* (1 *TEST-VALUE*)) OK)
	    '((B C) (B C)))
(test-equal "(E x) and (E x T)" (format nil "B~%")
	    (output-of #'(lambda () (edits '(A B) '(E (CEXPR 2)) '(E (CEXPR 1) T)))))
(test-edits "NIL does nothing" '(A B) '(NIL (1 X) OK) '(X B))
(test-edits "IF in a macro" '(A (B) C)
	    '((M (ADD-IF) (P1 X1) (IF (EQUAL (CEXPR) 'P1) ((N X1)) NIL))
	      2 (ADD-IF (B) Q) (ADD-IF (Z) R) OK)
	    '(A (B Q) C))
(test-equal "CEXPR outside of the editor" 'EDITOR-ERROR
	    (handler-case (cexpr 1) (editor-error () 'EDITOR-ERROR)))

;;; ============================================================
;;; 44. Going back
;;; ============================================================
(format t "~%--- Going back ---~%")

(test-edits "/ after F" '(A (B C) (D E)) '(F B F D / (1 X) OK) '(A (X C) (D E)))
(test-edits "/ twice" '(A (B C) (D E)) '(F B F D / / (1 X) OK) '(A (B C) (X E)))
(test-edits "/ after !" '(A (B C) D) '(2 ! / (1 X) OK) '(A (X C) D))
(test-edits "/ after LC" '(A (B C) (D E)) '(2 (LC D) / (1 X) OK) '(A (X C) (D E)))
(test-edits "/ after LCL" '(A (B (C D))) '(2 (LCL C) / (1 X) OK) '(A (X (C D))))
(test-edits "/ after a mark" '(A (B C) (D E)) '(2 (MARK M) 0 3 (/ M) / (1 X) OK)
	    '(A (B C) (X E)))
(test-edits "/ after INSERT goes there" '(A (B C) D) '((INSERT X AFTER C) / (= Y) OK)
	    '(A (B Y X) D))
(test-edits "/ after MOVE goes there" '(A (B C) D) '((MOVE 3 TO N B) / (1 X) OK)
	    '(A (X C D)))
(test-edits "/ to a place that was deleted goes above it"
	    '(A (B (C)) D) '(2 2 ! (= (Z (Q))) / (1 X) OK) '(X (Q)))
(test-batch-error "/ without a jump" '(A (B C) D) 2 '/)
(test-edits "/P" '(A (B C) D) '(P 2 1 P /P (1 X) OK) '(X (B C) D))
(test-edits "/P twice" '(A ((B) C) D) '(P 2 1 P /P /P (1 X) OK) '(A ((X) C) D))
(test-edits "/P after moving" '(A ((B) C) D) '(2 P 1 /P (1 X) OK) '(A (X C) D))
(test-batch-error "/P without printing" '(A (B C) D) 2 '/P)
(test-batch-error "/P with nothing printed elsewhere" '(A (B C) D) 2 'P '/P)
(test-edits "Division is found with F" '(Z (/ A B)) '(F / (2 X) OK) '(Z (/ X B)))

;;; ============================================================
;;; 45. Searching
;;; ============================================================
(format t "~%--- Searching ---~%")

(test-edits "BF" '(PROG NIL (SETQ X (SETQ Y (LIST Z))) (COND ((SETQ W 1) 2)))
	    '(F LIST BF SETQ (1 Q) OK) '(PROG NIL (SETQ X (Q Y (LIST Z))) (COND ((SETQ W 1) 2))))
(test-edits "BF looks inside before the expression itself" '(PROG NIL (SETQ X (SETQ Y (LIST Z))) (COND ((SETQ W 1) 2)))
	    '(F COND BF SETQ (1 Q) OK) '(PROG NIL (SETQ X (Q Y (LIST Z))) (COND ((SETQ W 1) 2))))
(test-edits "BF from the top level starts at the end" '(PROG NIL (SETQ X (SETQ Y (LIST Z))) (COND ((SETQ W 1) 2)))
	    '(BF SETQ (1 Q) OK) '(PROG NIL (SETQ X (SETQ Y (LIST Z))) (COND ((Q W 1) 2))))
(test-edits "BF goes up" '(A (B 1) (C (D)) E) '(F D BF B (1 Q) OK) '(A (Q 1) (C (D)) E))
(test-edits "BF of the function around cexpr" '(A (B (C) (D))) '(F D BF B (1 Q) OK)
	    '(A (Q (C) (D))))
(test-edits "BF from a repeated atom" '(A X B X) '(4 BF X (1 Q) OK) '(A Q B X))
(test-edits "BF with a pattern" '(Z (A 1) (A 2) B) '(4 BF (A &) (1 Q) OK) '(Z (A 1) (Q 2) B))
(test-batch-error "BF does not look after cexpr" '(A (B) (C)) 2 'BF 'C)
(test-batch-error "BF without its argument" '(A (B) (C)) 'BF)

(test-edits "F looks at the elements first" '(PROG (GO LP) LP) '(F LP (1 Q) OK)
	    '(PROG (GO LP) Q))
(test-edits "(F x N) does not" '(PROG (GO LP) LP) '((F LP N) (1 Q) OK) '(PROG (GO Q) LP))
(test-edits "(F x T) stays" '(Z (COND (COND))) '(2 (F COND T) (1 Q) OK) '(Z (Q (COND))))
(test-edits "(F x T) goes on" '(Z (A (COND))) '(2 (F COND T) (1 Q) OK) '(Z (A (Q))))
(test-edits "(F x n)" '(FOO1 FOO2 FOO3) '((F FOO$ 3) (1 Q) OK) '(FOO1 FOO2 Q))
(test-batch-error "(F x n) too many" '(FOO1 FOO2 FOO3) '(F FOO$ 4))
(test-edits "(F x) only looks at elements"
	    '(PROG NIL (SETQ X (COND (A))) (COND (B))) '((F (COND --)) (1 Q) OK)
	    '(PROG NIL (SETQ X (COND (A))) (Q (B))))
(test-batch-error "(F x) does not look further" '(A (B C)) '(F C))

(test-edits "(_ x)" '(COND ((NULL X) (COND (F1 A))) (T (CADR L))) '(F CADR (_ COND) (1 Q) OK)
	    '(Q ((NULL X) (COND (F1 A))) (T (CADR L))))
(test-edits "(_ list)" '(A (B 1 (C (D)))) '(F D (_ (B --)) (1 Q) OK) '(A (Q 1 (C (D)))))
(test-batch-error "(_ x) does not match cexpr" '(A (B C)) 2 '(_ B))
(test-edits "(BELOW x)" '(Z (COND ((NULL X) (P (CADR L))))) '(F CADR (BELOW COND) (1 Q) OK)
	    '(Z (COND (Q (P (CADR L))))))
(test-edits "(BELOW x n)" '(Z (COND ((NULL X) (P (CADR L))))) '(F CADR (BELOW COND 2) (1 Q) OK)
	    '(Z (COND ((NULL X) (Q (CADR L))))))
(test-edits "(BELOW x) does not count tails" '(Z (COND (A B C))) '(F COND 2 2 UP 2 (BELOW COND) (1 Q) OK)
	    '(Z (COND (Q B C))))
(test-batch-error "(BELOW x n) too far" '(Z (COND (A))) 2 2 '(BELOW COND 2))
(test-edits "MOVE with BELOW" '(COND (A (P (Q1 1) (Q1 2))) (B))
	    '(F P (MOVE 3 TO AFTER (BELOW COND)) OK) '(COND (A (P (Q1 1))) (Q1 2) (B)))

;;; ============================================================
;;; 46. Elements given by a location
;;; ============================================================
(format t "~%--- Elements given by a location ---~%")

(dolist (command '((BI 2 CONS) (BI X -1) (BI X Z) (BI -2 -1) (BI 2 3) (BI (CAR 1) 3)))
  (test-edits (format nil "~S" command) '(LIST (CAR X) (SETQ Y (CONS W Z))) (list command 'OK) '(LIST ((CAR X) (SETQ Y (CONS W Z))))))
(test-edits "(BI -n)" '(A B (C D) F G) '((BI -2) OK) '(A B (C D) (F) G))
(test-batch-error "(BI n m) with a location before n" '(LIST (CAR X) (SETQ Y (CONS W Z))) '(BI 3 X))
(test-batch-error "(BI n) with a location that does not exist" '(LIST (CAR X) (SETQ Y (CONS W Z))) '(BI Q))
(test-edits "(BO x)" '(A B (C D E) F) '((BO D) OK) '(A B C D E F))
(test-edits "(LI -n)" '(A B C D) '((LI -2) OK) '(A B (C D)))
(test-edits "(LO x)" '(A (B C) D) '((LO C) OK) '(A B C))
(test-edits "(RI x y)" '(A (B C D E) F) '((RI B C) OK) '(A (B C) D E F))
(test-edits "(RI -n -m)" '(A (B C D E) F) '((RI -2 -3) OK) '(A (B C) D E F))
(test-edits "(RO -n)" '(A (B) C D) '((RO -3) OK) '(A (B C D)))
(test-batch-error "An atom that is the first element is not searched for" '(A B C) '(BI A B))
(test-edits "The first element by number" '(A B C) '((BI 1 B) OK) '((A B) C))

(test-edits "(NTH n)" '(A B C D) '((NTH 3) (1 X) OK) '(A B X D))
(test-edits "(NTH -n)" '(A B C D) '((NTH -1) (1 X) OK) '(A B C X))
(test-edits "(NTH x)" '(PROG LP (COND A) (SETQ UNFIND UF) (RETURN L)) '((NTH UF) (2 X) OK)
	    '(PROG LP (COND A) (SETQ UNFIND UF) X))
(test-edits "(NTH 1) does not move" '((A) B) '(1 (NTH 1) 0 (2 X) OK) '((A) X))
(test-batch-error "(NTH n) past the end" '(A B C) '(NTH 4))
(test-edits "SW" '(LIST (CONS (CAR X) (CAR Y)) (CONS (CDR X) (CDR Y))) '((SW 2 3) OK)
	    '(LIST (CONS (CDR X) (CDR Y)) (CONS (CAR X) (CAR Y))))
(test-edits "SW with locations" '(LIST (CONS (CAR X)) (CONS (CDR X))) '((SW CDR CAR) OK)
	    '(LIST (CONS (CDR X)) (CONS (CAR X))))
(test-edits "UNDO of SW" '(A B C) '((SW 1 3) UNDO OK) '(A B C))
(test-batch-error "SW with one argument" '(A B C) '(SW 1))
(test-equal "(P n) and (P n m)"
	    (format nil "B~%(C (D (E)))~%(C (D #))~%(A B (C #))~%")
	    (let ((x '(A B (C (D (E))))))
	      (output-of #'(lambda ()
			     (edits x '(P 2) '(P D 5) '(P -1) '(P 0))))))

(test-edits "!0" '(A B C D) '((NTH 2) (NTH 2) !0 (1 X) OK) '(X B C D))
(test-batch-error "!0 at the top level" '(A B) '!0)
(test-edits "!NX" '(COND ((NULL (SETQ L (CDR L))) (ERR)) (T)) '(F CDR !NX (1 X) OK)
	    '(COND ((NULL (SETQ L (CDR L))) (X)) (T)))
(test-edits "!NX goes up even if there is a next" '(Z ((N1 (F1 (CAR L) (CADR L))) (GO LP)))
	    '(F CAR !NX (1 X) OK) '(Z ((N1 (F1 (CAR L) (CADR L))) (X LP))))
(test-batch-error "!NX at the end" '(A (B (C))) 2 2 '!NX)
(test-batch-error "!NX at the top level" '(A B) '!NX)

;;; ============================================================
;;; 47. EXTRACT and EMBED
;;; ============================================================
(format t "~%--- EXTRACT and EMBED ---~%")

(dolist (command '((EXTRACT Y FROM COND) (EXTRACT 2 -1 FROM COND) (EXTRACT Y FROM 2)
		   (EXTRACT 2 -1 FROM 2)))
  (test-edits (format nil "~S" command)
	      '(PRINT (COND ((NULL X) Y) (T Z))) (list command 'OK) '(PRINT Y)))
(test-edits "EXTRACT does not move" '(A (B (C (D))) E) '((EXTRACT D FROM C) (3 X) OK)
	    '(A (B (D)) X))
(test-edits "EMBED without *" '(A (PRINT X) B) '((EMBED PRINT IN SETQ Y) OK)
	    '(A (SETQ Y (PRINT X)) B))
(test-edits "EMBED with *" '(A (COND (B C)) D) '((EMBED COND 2 1 IN (OR * (NULL X))) OK)
	    '(A (COND ((OR B (NULL X)) C)) D))
(test-edits "SURROUND WITH" '(A (NUMBERP X)) '((SURROUND NUMBERP WITH (AND * (MINUSP X))) OK)
	    '(A (AND (NUMBERP X) (MINUSP X))))
(test-edits "EMBED without a location" '(A (B) C) '(2 (EMBED IN PROGN) OK) '(A (PROGN (B)) C))
(test-edits "/ goes to what was embedded" '(A (G X) B) '((EMBED G IN Q) / (N Z) OK)
	    '(A (Q (G X) Z) B))
(test-batch-error "EXTRACT without FROM" '(A (B C)) '(EXTRACT C 2))
(test-edits "UNDO of EMBED" '(A (G X) B) '((EMBED G IN Q) UNDO OK) '(A (G X) B))

;;; ============================================================
;;; 48. PP
;;; ============================================================
(format t "~%--- PP ---~%")

(test-equal "PP prints everything" '(A (B (C (D (E F G)))))
	    (let ((*print-level* 2)
		  (*print-length* 2))
	      (read-from-string
	       (output-of #'(lambda () (edits '(A (B (C (D (E F G))))) 'PP))))))

;;; ============================================================
;;; 49. Edit sessions
;;; ============================================================
(format t "~%--- Edit sessions ---~%")

(edits '(A (B) C) 2 'P '!)
(test-equal "Nothing is left of an edit session" '(NIL NIL)
	    (list *edunfind* *edprinted*))

;;; ============================================================
;;; 50. Marks
;;; ============================================================
(format t "~%--- Marks ---~%")

(edits '(A (B) C) 2 '(MARK OLD-MARK))
(test-batch-error "A mark of another edit session" '(A (B) C) '(/ OLD-MARK) '(1 X))
(test-edits "Setting a mark again" '(A (B) (C)) '(2 (MARK M) ! 3 (MARK M) ! (/ M) (1 X) OK)
	    '(A (B) (X)))

;;; ============================================================
;;; 51. THRU and TO
;;; ============================================================
(format t "~%--- THRU and TO ---~%")

(test-edits "DELETE THRU" '(A B C D E) '((DELETE (2 THRU 4)) OK) '(A E))
(test-edits "DELETE TO" '(A B C D E) '((DELETE (2 TO 4)) OK) '(A D E))
(test-edits "DELETE THRU the end" '(A B C D E) '((DELETE (3 THRU)) OK) '(A B))
(test-edits "DELETE TO the end" '(A B C D E) '((DELETE (C TO)) OK) '(A B))
(test-edits "DELETE with names" '(A (B C D E) F) '((DELETE (C THRU D)) OK) '(A (B E) F))
(test-edits "DELETE forms" '(Z (F1 1) (F2 2) (F3 3)) '((DELETE (F1 THRU F2)) OK) '(Z (F3 3)))
(test-edits "DELETE one element" '(A B C) '((DELETE (2 THRU 2)) OK) '(A C))
(test-edits "DELETE all elements of a list" '(A (B C) D) '((DELETE 2 (1 THRU)) OK) '(A NIL D))
(test-edits "DELETE with a number counted from a name"
	    '(A B C D E) '((DELETE (B THRU 2)) OK) '(A D E))
(test-edits "DELETE with $" '(X FAIL USER NOTE CURRENTFORM IS) '((DELETE (USER THRU CURR$)) OK)
	    '(X FAIL IS))
(test-edits "DELETE a segment at a location"
	    '(A (COND B C D) E) '((DELETE COND (2 THRU 3)) OK) '(A (COND D) E))
(test-edits "Segments with lists as locations"
	    '(A (G1 1) (G2 (G3 2)) E) '((DELETE (((G1 --)) THRU ((G3 2)))) OK)
	    '(A E))
(test-edits "REPLACE" '(A B C D) '((REPLACE (2 THRU 3) WITH X Y Z) OK) '(A X Y Z D))
(test-edits "INSERT BEFORE a segment" '(A B C D) '((INSERT X BEFORE (2 THRU 3)) OK) '(A X B C D))
(test-edits "INSERT AFTER a segment" '(A B C D) '((INSERT X AFTER (2 THRU 3)) OK) '(A B C X D))
(test-edits "INSERT FOR a segment" '(A B C D) '((INSERT X FOR (2 THRU 3)) OK) '(A X D))
(test-edits "MOVE BEFORE" '(1A 2A 3A 4A 5A 6A 7A) '((MOVE (3 THRU 4) TO BEFORE 7) OK)
	    '(1A 2A 5A 6A 3A 4A 7A))
(test-edits "MOVE AFTER" '(1A 2A 3A 4A 5A) '((MOVE (4 THRU 5) TO AFTER 1) OK) '(1A 4A 5A 2A 3A))
(test-edits "MOVE to next to it" '(1A 2A 3A 4A) '((MOVE (2 THRU 3) TO AFTER 1) OK) '(1A 2A 3A 4A))
(test-edits "MOVE TO" '(LP (S 1) (Q 2) OUT (R 3)) '((MOVE (1 TO OUT) TO N HERE) OK)
	    '(OUT (R 3) LP (S 1) (Q 2)))
(test-edits "MOVE TO the end"
	    '(PROG (V (R1 1) (R2 2)) X) '(2 (MOVE (2 TO) TO N (_ PROG)) (N G1) OK)
	    '(PROG (V G1) X (R1 1) (R2 2)))
(test-edits "MOVE over an element" '(1A 2A 3A 4A) '((MOVE (3 THRU 4) TO = 1) OK) '(3A 4A 2A))
(test-batch-error "MOVE a segment into itself" '(A B (C) D) '(MOVE (2 THRU 3) TO AFTER C))
(test-batch-error "MOVE a segment to its own middle" '(A B (C) D) '(MOVE (2 THRU 4) TO AFTER 3))
(test-edits "EXTRACT"
	    '(Z (COND ((A) (SETQ T1 X) W (SETQ T2 (CADR T1)) (GO S)) (T Y)))
	    '((EXTRACT (SETQ THRU CADR) FROM COND) OK)
	    '(Z (SETQ T1 X) W (SETQ T2 (CADR T1))))
(test-edits "XTR" '(Z (COND (A B C D)) Y) '(2 (XTR (B THRU C)) OK) '(Z B C Y))
(test-edits "EMBED"
	    '(LAMBDA (X) (S1 X A) (S2 (CDR A)) (S3 A))
	    '((EMBED (S1 TO) IN (MAP C (FUNCTION (LAMBDA (A) *)))) OK)
	    '(LAMBDA (X) (MAP C (FUNCTION (LAMBDA (A) (S1 X A) (S2 (CDR A)) (S3 A))))))
(test-edits "EMBED without *" '(A B C D) '((EMBED (2 THRU 3) IN PROGN) OK) '(A (PROGN B C) D))
(test-edits "LC makes one list" '(A (B (C D) E (F G) I) J) '((LC (C THRU G)) (N X) OK)
	    '(A (B ((C D) E (F G) X) I) J))
(test-edits "LC with numbers" '(A B C D) '((LC (2 THRU 3)) (N X) OK) '(A (B C X) D))
(test-edits "A segment by itself" '(A B C D) '((B1 THRU C) OK) '(A B C D))
(test-edits "(n TO x) outside of a location is a replacement"
	    '(LOOP FOR I X) '((4 TO 10) OK) '(LOOP FOR I TO 10))
(test-batch-error "End before the start" '(A B C D) '(DELETE (3 THRU 2)))
(test-batch-error "Nothing in the segment" '(A B C D) '(DELETE (3 TO 3)))
(test-batch-error "End not found" '(A B C D) '(DELETE (2 THRU Q)))
(test-batch-error "Past the end" '(A B C D) '(DELETE (2 THRU 5)))
(test-edits "The position stays" '(A (B C D) E) '(2 (DELETE (2 THRU 3)) (N X) OK) '(A (B X) E))
(test-edits "UNDO" '(A B C D E) '((MOVE (2 THRU 3) TO AFTER 5) UNDO OK) '(A B C D E))

;;; ============================================================
;;; 52. State after OK
;;; ============================================================
(format t "~%--- State after OK ---~%")

(setq *save-var* (list 'A (list 'B 'C) 'D))
(cl:defun after-ok (&rest edits)
  "Edit *SAVE-VAR* with each list of commands, and return what it is then"
  (dolist (commands edits *save-var*)
    (type-commands "" #'(lambda () (eval `(editv *save-var* ,@commands))))))

(test-equal "The next edit starts at the top level" '(X (B C) D)
	    (after-ok '(2) '('(1 X))))
(test-equal "/ goes to where the last edit ended" '(X (Y C) D)
	    (after-ok '(2) '('/ '(1 Y))))
(test-equal "UNDO is blocked after OK" '(X (Z C) D)
	    (after-ok '(2 '(1 Z)) '('undo)))
(test-equal "UNBLOCK and UNDO after OK" '(X (Y C) D)
	    (after-ok '('unblock 'undo)))
(test-equal "Marks are kept after OK" '(X (Y Q) D)
	    (after-ok '(2 2 '(mark m)) '('(/ m) '(= Q))))
(test-equal "Nothing is kept if the value was changed" '(X (Y Q) CHANGED)
	    (progn (setf (third *save-var*) 'CHANGED)
		   (after-ok '('unblock '(1 Z)))))
(test-equal "Nor is what was kept affected by changes to the value" '(X (Y Q) E)
	    (progn (after-ok '('(3 E)))
		   (setf (first *save-var*) 'OTHER)
		   (after-ok '('unblock 'undo))
		   (setf (first *save-var*) 'X)
		   *save-var*))
(test-equal "STOP does not change what was kept" '(X (Y Q) CHANGED)
	    (after-ok '('unblock 'undo 'stop) '('unblock 'undo)))

(defun ok-fn (x) (list x 1))
(type-commands "" #'(lambda ()
		      (editf ok-fn 'f 'list '(3 2))
		      (editf ok-fn '/ '(n 3))))
(test-equal "State after OK in EDITF" '(5 2 3) (ok-fn 5))
(type-commands "" #'(lambda () (editf ok-fn 'unblock 'undo 'unblock 'undo)))
(test-equal "UNDO of two edits with EDITF" '(5 1) (ok-fn 5))

(setf (symbol-plist 'ok-sym) (list 'P1 1 'P2 2))
(type-commands "" #'(lambda ()
		      (editp ok-sym '(2 5))
		      (editp ok-sym 'unblock 'undo '(4 6))))
(test-equal "State after OK in EDITP" '(P1 1 P2 6) (symbol-plist 'ok-sym))

(setq *save-var* '(A B))
(test-equal "A function and a variable of the same name are separate" 2
	    (let ((*edrecent* nil))
	      (eval '(defun *save-var* (x) x))
	      (type-commands "" #'(lambda ()
				    (editv *save-var* '(1 x))
				    (editf *save-var* '(n 1))))
	      (length *edrecent*)))
(let ((*edrecent* nil)
      (*edmaxrecent* 1))
  (type-commands "" #'(lambda ()
			(editv *save-var* '(1 y))
			(editp ok-sym '(2 7))))
  (test-equal "Only the last ones are kept" '((plist-edit-save . ok-sym))
	      (mapcar #'car *edrecent*)))

;;; ============================================================
;;; 53. MAKEFILE and M
;;; ============================================================
(format t "~%--- MAKEFILE and M ---~%")

(defpackage "LISPEDIT-TEST-5" (:use "COMMON-LISP"))
(let ((*package* (find-package "LISPEDIT-TEST-5"))
      (fname "/tmp/lispedit-test-output.lisp")
      (names nil))
  (flet ((in-pkg (text) (read-from-string text))
	 (commands (text)
	   (edit-from-string '(A (B) C) text "LISPEDIT-TEST-5")))
    (setq names (list (in-pkg "bx") (in-pkg "add2") (in-pkg "rest") (in-pkg "all")))
    (test-equal "Commands before MAKEFILE" '(A (B X Y) C)
		(commands "(m bx (n lispedit::x)) (m (add2) (p1 p2) (n p1 p2))
                           (m rest bx) (m (bx) nil (1 bx2)) (m (all) args (n . args))
                           2 bx (n lispedit::y) ok "))
    (makefile fname)
    (dolist (name names)
      (remprop name 'deedita)
      (remprop name 'deeditl))
    (test-equal "They are gone" 'END-OF-FILE (commands "bx (add2 1 2) ok2 "))
    (load fname)
    (delete-file fname)
    (test-equal "MAKEFILE saves commands" '(A (B X 1 2) C)
		(commands "2 bx (add2 1 2) ok "))
    (test-equal "Also without or with any number of parameters" '(T (B) C 1 2 3)
		(commands "(m (bx) nil (1 t)) (bx) (all 1 2 3) ok "))
    (test-equal "Also if named like a Common Lisp function" '(A (B) C X)
		(commands "rest ok "))
    (dolist (name names)
      (remprop name 'deedita)
      (remprop name 'deeditl))))

;;; ============================================================
;;; 54. TTY
;;; ============================================================
(format t "~%--- TTY ---~%")

(test-equal "TTY in a location" '(A (COND (B) (C X)) D)
	    (edit-from-string '(A X (COND (B) (C)) D)
			      "(MOVE 2 TO AFTER COND TTY) 3 1 OK OK " "LISPEDIT"))
(test-equal "TTY in a list of commands" '(X (Y C) Z)
	    (let ((*query-io* (make-two-way-stream (make-string-input-stream "2 (1 Y) OK ")
						   (make-broadcast-stream))))
	      (edits '(A (B C) D) '(1 X) 'TTY 0 '(3 Z))))
(test-equal "STOP in TTY makes the command fail" '(A X (COND (B)) Z)
	    (edit-from-string '(A X (COND (B)) D)
			      "(MOVE 2 TO AFTER COND TTY) (N Q) STOP (4 Z) OK " "LISPEDIT"))
(test-equal "Errors in TTY do not leave it" '(A (COND (B) X) D)
	    (edit-from-string '(A X (COND (B)) D)
			      "(MOVE 2 TO AFTER COND TTY) 9 (FOO) E (error \"x\") 2 OK OK "
			      "LISPEDIT"))
(test-equal "UNDO in TTY" '(A (B Y) D)
	    (edit-from-string '(A (B C) D)
			      "(COMSQ 2 TTY) (1 X) UNDO UNDO (2 Y) OK OK " "LISPEDIT"))
(test-equal "UNDO of a command with TTY undoes all of it" '(A (B C) Z)
	    (edit-from-string '(A (B C) D)
			      "(COMSQ (1 X) TTY (3 Z)) 2 (1 Q) (2 R) 0 OK UNDO (3 Z) OK "
			      "LISPEDIT"))
(test-equal "The outer edit goes on where TTY ended" '(A (X C) D)
	    (edit-from-string '(A (B C) D) "TTY 2 OK (1 X) OK " "LISPEDIT"))
(test-equal "TTY in TTY" '(A (B (X)) D)
	    (edit-from-string '(A (B (C)) D) "TTY 2 TTY 2 OK (1 X) OK OK " "LISPEDIT"))
(test-equal "SAVE in TTY goes on" '(X B)
	    (edit-from-string '(A B) "TTY SAVE (1 X) OK OK " "LISPEDIT"))
(test-equal "ORR goes on after STOP in TTY" '(A Y)
	    (edit-from-string '(A B) "(ORR (TTY) ((2 Y))) (1 X) STOP OK " "LISPEDIT"))
(test-equal "End of input in TTY" 'END-OF-FILE
	    (edit-from-string '(A B) "TTY (1 X) " "LISPEDIT"))
(test-equal "User commands in TTY" '(A B Z)
	    (edit-from-string '(A B) "(M ADDZ (N Z)) TTY ADDZ OK (M ADDZ) OK " "LISPEDIT"))

;;; ============================================================
;;; 55. SWAP
;;; ============================================================
(format t "~%--- SWAP ---~%")

(test-edits "SWAP"
	    '(LIST (CONS (CDR X) (CDR Y)) (CONS (CAR X) (CAR Y))) '((SWAP CAR CDR) OK)
	    '(LIST (CONS (CAR X) (CDR Y)) (CONS (CDR X) (CAR Y))))
(test-edits "SWAP with lists" '(A (COND (B1 C1) D1) E1) '((SWAP (COND 2 1) -1) OK)
	    '(A (COND (E1 C1) D1) B1))
(test-edits "SWAP on different levels" '(A (B1 (C1 2)) D1) '((SWAP 1 C1) OK)
	    '((C1 2) (B1 A) D1))
(test-edits "SWAP atoms of the same name" '(X1 (Q1 X1) Z) '((SWAP 1 (Q1 1)) OK)
	    '(Q1 (X1 X1) Z))
(test-edits "SWAP keeps the position" '(A (B1 C1) D) '(2 (SWAP (! 1) (! 3)) (N X) OK)
	    '(D (B1 C1 X) A))
(test-batch-error "SWAP with a part" '(A (B1 (C1))) '(SWAP 2 C1))
(test-batch-error "SWAP of a part with the whole" '(A (B1 (C1))) '(SWAP C1 2))
(test-batch-error "SWAP with the top level" '(A (B1)) '(SWAP ! 2))
(test-batch-error "SWAP with one location" '(A (B1)) '(SWAP 2))
(test-edits "UNDO of SWAP" '(A (B1) C) '((SWAP 1 2) UNDO OK) '(A (B1) C))

;;; ============================================================
;;; 56. R1
;;; ============================================================
(format t "~%--- R1 ---~%")

(test-edits "R1" '(A (B X) X) '((R1 X Y) OK) '(A (B Y) X))
(test-edits "R1 of the first element" '(X X) '((R1 X Y) OK) '(Y X))
(test-edits "R1 goes on after cexpr" '(X (B) (C X) X) '(2 (R1 X Y) (N Z) OK)
	    '(X (B Z) (C Y) X))
(test-edits "R1 from an atom" '(X B X) '(2 (R1 X Y) OK) '(X B Y))
(test-edits "R1 with a pattern" '(Z (SETQ X 1) (SETQ X 2)) '((R1 (SETQ X &) (PRINT $)) OK)
	    '(Z (PRINT (SETQ X 1)) (SETQ X 2)))
(test-edits "R1 with $" '(FOO1 FOO2) '((R1 FOO$ FIE$) OK) '(FIE1 FOO2))
(test-edits "R1 again" '(X X X) '((R1 X Y) (R1 X Z) OK) '(Y Z X))
(test-batch-error "R1 does not look before cexpr" '(X (B) C) 2 '(R1 X Y))
(test-edits "UNDO of R1" '(A (X)) '((R1 X Y) UNDO OK) '(A (X)))

;;; ============================================================
;;; 57. EDITFNS
;;; ============================================================
(format t "~%--- EDITFNS ---~%")

(defun fns1 (x) (list x 'fie))
(defun fns2 (x) (list x 'other))
(defun fns3 (x) (list 'fie x))
(test-equal "EDITFNS prints the names and goes on after an error"
	    (format nil "FNS1~%FNS2~%NOT FOUND~%NO-SUCH-FN~%FUNCTION NOT DEFINED~%FNS3~%")
	    (output-of #'(lambda ()
			   (editfns '(fns1 fns2 no-such-fn fns3) '(r fie fum)))))
(test-equal "EDITFNS changes all functions" '((1 fum) (1 other) (fum 1))
	    (list (fns1 1) (fns2 1) (fns3 1)))
(test-equal "EDITFNS evaluates the list, and returns NIL" '(nil (2 foe))
	    (let ((names (list 'fns1)) (result t))
	      (output-of #'(lambda () (setq result (editfns names '(r fum foe)))))
	      (list result (fns1 2))))

;;; ============================================================
;;; 58. EDITE and EDITL
;;; ============================================================
(format t "~%--- EDITE and EDITL ---~%")

(let* ((x (list 'a 'b 'c))
       (y (list 'ref x)))
  (test-equal "EDITE changes the list itself" '((x b c d) (ref (x b c d)))
	      (list (edite x '((1 x) (n d))) y))
  (test-equal "EDITE without changes does not call the function" nil
	      (let ((called nil))
		(edite x '(p) 'at 'ty #'(lambda (&rest args) (setq called args)))
		called))
  (test-equal "EDITE calls the function after a change" '(at (q b c d) ty t)
	      (let ((called nil))
		(edite x '((1 q)) 'at 'ty #'(lambda (&rest args) (setq called args)))
		called))
  (test-equal "EDITE with an error changes nothing" '((q b c d) STOP)
	      (multiple-value-list (edite x '((1 z) (9)))))
  (test-equal "EDITE of an atom" 'EDITOR-ERROR
	      (handler-case (edite 'x '(p)) (editor-error () 'EDITOR-ERROR))))

(let* ((top (list 'a (list 'b 'c) 'd))
       (inner (second top)))
  (test-equal "EDITL" '(((x c y) (a (x c y) d)) t t)
	      (let ((l (editl (list inner top) '((1 x) (n y)))))
		(list l (eq (first l) inner) (eq (second l) top))))
  (test-equal "EDITL returns where it ended" '(d (a (x c y) d))
	      (editl (list inner top) '(nx)))
  (test-equal "EDITL with a tail" '((c y) (x c y) (a (x c y) d))
	      (editl (list (cdr inner) inner top) '(p)))
  (test-equal "EDITL with an error changes nothing" '(EDITOR-ERROR (a (x c y) d))
	      (list (handler-case (editl (list inner top) '((1 q) (2 r) (9)))
		      (editor-error () 'EDITOR-ERROR))
		    top))
  (test-equal "EDITL with STOP changes nothing" '(EDITOR-ERROR (a (x c y) d))
	      (list (handler-case (editl (list inner top) '((1 q) stop))
		      (editor-error () 'EDITOR-ERROR))
		    top))
  (test-equal "EDITL with something that is not in the list" 'EDITOR-ERROR
	      (handler-case (editl (list (list 'z) top) '(p))
		(editor-error () 'EDITOR-ERROR)))
  (test-equal "EDITL asks for commands" '((a (w c y) d))
	      (let* ((out (make-string-output-stream))
		     (*query-io* (make-two-way-stream
				  (make-string-input-stream "2 (1 w) 0 ok ") out)))
		(editl (list top) nil "HELLO"))))
(test-edits "UNDO of EDITL in a command" '(A (B C) D)
	    '((E (EDITL (LIST (CEXPR)) '((1 X) (3 Y))) T) UNDO (N Z) OK) '(A (B C) D Z))

;;; ============================================================
;;; 59. Matching and replacing from programs
;;; ============================================================
(format t "~%--- Matching and replacing from programs ---~%")

(test-equal "EDIT4E" '(t nil t t nil)
	    (list (edit4e '(a -- (&)) '(a b (c)))
		  (edit4e '(a &) '(a b c))
		  (edit4e 'ver$ "VERYLONG")
		  (edit4e '(*any* a b) 'b)
		  (edit4e nil '(a))))
(test-equal "EDITFINDP" '(t t nil nil)
	    (list (editfindp '(a (b c)) 'c)
		  (editfindp '(a (b c)) '(b &))
		  (editfindp '(a (b c)) 'd)
		  (editfindp '(a (b c)) 'a)))
(let ((x (list 'a (list 'b 'a) 'foo1)))
  (test-equal "ESUBST" '((z (b z) foo1) t)
	      (let ((y (esubst 'z 'a x))) (list y (eq x y))))
  (test-equal "ESUBST with $" '(z (b z) fie1) (esubst 'fie$ 'foo$ x))
  (test-equal "ESUBST with parts of names" '(z (b z) fxe1) (esubst 'x 'i x nil t))
  (test-equal "ESUBST with parts of strings" '("a-b" c) (esubst "-" " " (list "a b" 'c) nil t))
  (test-equal "ESUBST that finds nothing" (list (format nil "Q ?~%") 'EDITOR-ERROR)
	      (let ((result nil))
		(list (output-of #'(lambda ()
				     (setq result (handler-case (esubst 'r 'q x t)
						    (editor-error () 'EDITOR-ERROR)))))
		      result))))
(test-equal "ESUBST leaves nothing behind" nil *edlog*)
(test-edits "UNDO of ESUBST in a command" '(A (B A))
	    '((E (ESUBST 'X 'A (CEXPR)) T) UNDO (N Z) OK) '(A (B A) Z))
(defun change-fn (x) (if x (list x 'old) 'none))
(test-equal "CHANGENAME" '(change-fn (1 new))
	    (list (changename 'change-fn 'old 'new) (change-fn 1)))
(test-equal "CHANGENAME that finds nothing" nil (changename 'change-fn 'old 'new))
(test-equal "CHANGENAME of an unknown function" nil (changename 'no-such-fn 'old 'new))

;;; ============================================================
;;; 60. FINDCALLERS and EDITCALLERS
;;; ============================================================
(format t "~%--- FINDCALLERS and EDITCALLERS ---~%")

(defpackage "LISPEDIT-TEST-6"
  (:use "COMMON-LISP")
  (:shadowing-import-from "LISPEDIT" "DEFUN" "DEFMACRO" "LOAD"))
(in-package "LISPEDIT-TEST-6")
(defun c1 (x) (list x (helper x) (helper 2)))
(defun c2 (x) (list x))
(defmacro c3 (x) `(helper ,x))
(defun (setf c4) (new x) (helper new) x)
(defun helper (x) (list 'h x))
(defun helper2 (x) (helper x))
(in-package "LISPEDIT")

(cl:defun names-of (fns)
  (mapcar #'(lambda (fn) (cond ((consp fn) (list (symbol-name (cadr fn))))
			       (t (symbol-name fn))))
	  fns))
(let ((helper (find-symbol "HELPER" "LISPEDIT-TEST-6")))
  (test-equal "FINDCALLERS" '(("C4") "C1" "C3" "HELPER2")
	      (names-of (findcallers helper "LISPEDIT-TEST-6")))
  (test-equal "FINDCALLERS with $" '("HELPER2")
	      (progn (eval `(defun ,(intern "HELPER2" "LISPEDIT-TEST-6") (x) (wheel3 x)))
		     (names-of (findcallers '(wh$ nothing) "LISPEDIT-TEST-6"))))
  (test-equal "FINDCALLERS that finds nothing" nil (findcallers 'nothing "LISPEDIT-TEST-6"))
  (test-equal "EDITCALLERS with commands" '(3 (h 3) (h 2) end)
	      (progn
		(output-of #'(lambda ()
			       (editcallers (list helper) "LISPEDIT-TEST-6"
					    '((if (eq (cexpr 1) 'lambda) ((f list t) (n 'end)))))))
		(mapcar #'(lambda (x)
			    (cond ((consp x) (list (intern (symbol-name (car x))) (cadr x)))
				  (t x)))
			(funcall (find-symbol "C1" "LISPEDIT-TEST-6") 3))))
  ;; C4, then C1 with two places, then C3
  (let* ((out (make-string-output-stream))
	 (*query-io* (make-two-way-stream
		      (make-string-input-stream "ok (2 10) ok (2 20) ok stop ") out)))
    (editcallers helper "LISPEDIT-TEST-6"))
  (test-equal "EDITCALLERS asks at each place" '((list x (helper 10) (helper 20) 'end))
	      (read-from-string
	       (string-downcase
		(let ((*package* (find-package "LISPEDIT-TEST-6")))
		  (prin1-to-string
		   (cddr (function-source (find-symbol "C1" "LISPEDIT-TEST-6")))))))))

;;; ============================================================
;;; 61. Commas in backquoted expressions
;;; ============================================================
(format t "~%--- Backquote ---~%")

;; CCL expands backquotes when it reads them, so this is not for CCL.
#-:ccl
(defmacro bq1 (x &rest y) `(list ,(car x) ,@(cdr y) (tag . ,y)))
#-:ccl
(cl:defun bq1-after (&rest commands)
  "Edit BQ1 and return what a call of it expands to"
  (type-commands "" #'(lambda () (editf1 'bq1 commands)))
  (macroexpand-1 '(bq1 (p1 q1) r1 s1)))
#-:ccl
(test-equal "EDITF without changes keeps commas" '(list p1 s1 (tag r1 s1))
	    (bq1-after 'ok))
#-:ccl
(test-equal "F finds what follows a comma" '(list (q1) s1 (tag r1 s1))
	    (bq1-after 'f 'car '(1 cdr)))
#-:ccl
(test-equal "R after ,@" '(list (q1) r1 s1 (tag r1 s1))
	    (bq1-after '(r (cdr y) (append y nil))))
#-:ccl
(test-equal "UNDO after OK" '(list (q1) s1 (tag r1 s1))
	    (bq1-after 'unblock 'undo))
#-:ccl
(test-equal "DELETE an expression with its comma" '(list s1 (tag r1 s1))
	    (bq1-after 'f '(cdr x) '!0 'delete))
#-:ccl
(test-equal "What follows a dot and a comma" '(list s1 (tag p1 q1))
	    (bq1-after '(lc tag 3) '(= x)))
#-:ccl
(test-equal "INSERT an expression with a comma" '(list s1 (p1 q1) (tag p1 q1))
	    (bq1-after (list 'insert (second (second '`(z ,x))) 'before '(tag --))))
#-:ccl
(test-equal "SAVE and continue" '(list s1 (p1 q1) (tag2 p1 q1))
	    (progn (bq1-after 'f 'tag 'save)
		   (bq1-after '(1 tag2))))
#-:ccl
(cl:defun define-bq2 ()
  (eval (read-from-string "(defmacro bq2 (x) `(list ,x))")))
#-:ccl
(test-equal "A saved edit still applies if the same definition is read again" '(list z2 z2)
	    (progn (define-bq2)
		   (type-commands "" #'(lambda () (editf bq2 '(r (list --) (list . $)) 'stop)))
		   (type-commands "" #'(lambda ()
					 (editf bq2 'f 'list
						(list 'n (second (second '`(z ,x)))) 'save)))
		   (define-bq2)
		   (type-commands "" #'(lambda () (editf bq2 'ok)))
		   (macroexpand-1 '(bq2 z2))))
#-:ccl
(test-equal "Commas are printed as such"
	    ;; CLISP prints (UNQUOTE X) if it is not inside of a backquote
	    '("`(LIST ,X ,@Y)" #+:clisp "(SYSTEM::UNQUOTE X)" #-:clisp ",X")
	    (let ((*print-pretty* t))
	      (list (string-trim '(#\Newline)
				 (output-of #'(lambda () (edits '(z `(list ,x ,@y)) 2 '??))))
		    (string-trim '(#\Newline)
				 (output-of #'(lambda () (edits '(z `(list ,x ,@y)) 'f 'x '0 '0 2 '??)))))))
#-:ccl
(defun bq3 (x) `(bold ,(old x)))
#-:ccl
(defun old (x) x)
#-:ccl
(defun new (x) (list x))
#-:ccl
(test-equal "FINDCALLERS looks after commas" t
	    (and (member 'bq3 (findcallers 'old)) t))
#-:ccl
(test-equal "CHANGENAME after a comma" '(bq3 (bold (1)))
	    (list (changename 'bq3 'old 'new) (bq3 1)))
#-:ccl
(test-equal "EDITFINDP and EDIT4E" '(t t)
	    (list (editfindp '(z `(y ,(f1 c))) '(f1 &))
		  (and (edit4e '(z --) '(z `(y ,x))) t)))
#-:ccl
(cl:defun comma-form ()
  (copy-tree '(let ((v 7)) `(m1 ,v))))
#-:ccl
(test-equal "ESUBST in place" '(n1 8)
	    (let ((form (comma-form)))
	      (esubst 'n1 'm1 form)
	      (esubst '(+ v 1) 'v (third form))
	      (eval form)))
#-:ccl
(test-equal "EDITE in place" '(m1 8)
	    (let ((form (comma-form)))
	      (edite form '(bf v (= (+ v 1))))
	      (eval form)))
#-:ccl
(test-equal "EDITL in place" '(m1 8)
	    (let ((form (comma-form)))
	      (editl (list form) '(bf v (= (+ v 1))))
	      (eval form)))
#-:ccl
(test-equal "EDITL with an error leaves the commas" '(m1 7)
	    (let ((form (comma-form)))
	      (handler-case (editl (list form) '(bf v (= 3) (99)))
		(editor-error () nil))
	      (eval form)))
#-:ccl
(test-equal "Evaluation in I" '(a1 (b1 1))
	    (edits '(a1) '(i n `(b1 ,(+ 0 1)))))
#-:ccl
(test-equal "Evaluation in E" (format nil "(B1 1)~%")
	    (output-of #'(lambda () (edits '(a1) '(e `(b1 ,(+ 0 1)))))))

;;; ============================================================
;;; 62. The record of definitions
;;; ============================================================
(format t "~%--- Record of definitions ---~%")

(defparameter *record-file* "/tmp/lispedit-test-record.lisp")
(defparameter *record-source* "
(defpackage \"LISPEDIT-TEST-REC\" (:use \"COMMON-LISP\") (:nicknames \"LTR\")
  (:shadow \"SEARCH\") (:import-from \"LISPEDIT\" \"EDITS\") (:export \"AREA\" \"PT\"))
(in-package \"LISPEDIT-TEST-REC\")
(defstruct pt \"A point\" (x 0) y)
(defstruct (pt3 (:include pt) (:conc-name p3-) (:constructor new-pt3)) z)
(defvar *start* (list 'computed (+ 1 2)) \"When started\")
(defvar *origin* (make-pt :x 0 :y 0))
(defvar *unbound*)
(deftype small () '(integer 0 9))
(declaim (inline zz-first))
(defun zz-first (x) \"Doc\" (call-later x))
(defun call-later (x) (list x *start*))
(defgeneric area (s))
(defclass shape () ((n :initarg :n :accessor shape-n)))
(defmethod area ((s shape)) (shape-n s))
(defmethod area ((s pt)) 'point)
(defmethod area :around ((s pt)) (list (call-next-method)))
(defmethod print-object ((s shape) stream) (write-string \"a shape\" stream))
(define-condition oops (error) ((why :reader oops-why)))
(progn (defun (setf zz-first) (new x) (setf (car x) new))
       (eval-when (:compile-toplevel :load-toplevel :execute)
         (defmacro aa-last (x) `(list ,x))))
(defun search (x) (aa-last x))
")

(cl:defun write-record-file (text)
  (with-open-file (s *record-file* :direction :output :if-exists :supersede)
    (write-string text s)))
(cl:defun record-file-text ()
  (with-open-file (s *record-file*)
    (with-output-to-string (out)
      (loop for c = (read-char s nil) while c do (write-char c out)))))
(cl:defun in-record (string)
  "Evaluate what is in STRING in the test package."
  (let ((*package* (find-package "LISPEDIT-TEST-REC")) (value nil) (start 0))
    (loop
      (multiple-value-bind (x end) (read-from-string string nil :eof :start start)
	(when (eq x :eof) (return value))
	(setq value (eval x) start end)))))
(cl:defun saved-text ()
  "The text of MAKEFILE, and its warning."
  (let ((warning nil))
    (handler-bind ((warning #'(lambda (c)
				(setq warning (princ-to-string c))
				(muffle-warning c))))
      (makefile *record-file* "LISPEDIT-TEST-REC"))
    (values (record-file-text) warning)))
(cl:defun in-order (text &rest strings)
  "True if STRINGS occur in TEXT in this order."
  (let ((start 0))
    (dolist (s strings t)
      (let ((n (search s text :start2 start :test #'char-equal)))
	(if n (setq start (+ n (length s))) (return (list 'missing s)))))))
(cl:defun forget-record ()
  (maphash #'(lambda (k d)
	       (if (eq (eddef-package d) (find-package "LISPEDIT-TEST-REC"))
		   (remhash k *definitions*)))
	   *definitions*)
  (delete-package "LISPEDIT-TEST-REC"))

(write-record-file *record-source*)
(load *record-file*)
(multiple-value-bind (text warning) (saved-text)
  (test-equal "Everything is saved" nil warning)
  (test-equal "Definitions are written in their order" t
	      (in-order text "DEFPACKAGE" "IN-PACKAGE" "(DEFSTRUCT PT " "PT3"
			"*START*" "(+ 1 2)" "When started" "*ORIGIN*" "*UNBOUND*"
			"DEFTYPE" "DECLAIM" "DEFUN ZZ-FIRST" "DEFUN CALL-LATER"
			"DEFGENERIC" "DEFCLASS" "DEFMETHOD AREA" "DEFMETHOD AREA"
			":AROUND" "PRINT-OBJECT" "DEFINE-CONDITION"
			"(SETF ZZ-FIRST)" "DEFMACRO AA-LAST" "DEFUN SEARCH"))
  ;; As in a new image
  (forget-record)
  (load *record-file*)
  (test-equal "What was saved can be loaded"
	      '(5 (:a (computed 3)) (point) "a shape" (7) 0 nil "When started")
	      (in-record "(list (area (make-instance 'shape :n 5))
                                (sublis '((a . :a) (computed . lispedit::computed)) (zz-first 'a))
                                (sublis '((point . lispedit::point)) (area *origin*))
                                (princ-to-string (make-instance 'shape))
                                (search 7) (p3-x (new-pt3)) (boundp '*unbound*)
                                (documentation '*start* 'variable))"))
  (test-equal "The package is restored"
	      '(:external ("LTR") t t)
	      (list (nth-value 1 (find-symbol "AREA" "LISPEDIT-TEST-REC"))
		    (package-nicknames "LISPEDIT-TEST-REC")
		    (eq 'edits (find-symbol "EDITS" "LISPEDIT-TEST-REC"))
		    (not (eq 'search (find-symbol "SEARCH" "LISPEDIT-TEST-REC")))))
  (test-equal "Saving again gives the same text" t (equal text (saved-text)))
  (load *record-file*)
  (test-equal "Loading again does not change the order" t (equal text (saved-text))))

(test-equal "Functions from the standard DEFUN can be edited" '(4 (call-later))
	    (progn
	      (in-record "(lispedit:editf call-later '(r list vector) 'lispedit::ok)")
	      (list (length (concatenate 'list "abcd"))
		    (mapcar #'(lambda (f) (intern (symbol-name f)))
			    (findcallers (find-symbol "VECTOR" "CL") "LISPEDIT-TEST-REC")))))
(test-equal "An edited function keeps its place" t
	    (in-order (saved-text) "DEFUN ZZ-FIRST" "DEFUN CALL-LATER" "(VECTOR X" "DEFGENERIC"))
(in-record "(setq *start* 17)")
(test-equal "SETQ does not change a definition" t
	    (in-order (saved-text) "*START*" "(+ 1 2)"))
(in-record "(setq *start* (list 1 2)) (lispedit:editv *start* '(1 99) 'lispedit::ok)")
(test-equal "EDITV does" t
	    (in-order (saved-text) "(DEFVAR *START*" "(99 2)" "When started"))

;; Definitions at the terminal
(test-equal "USE-LISPEDIT" t
	    (progn (make-package "LISPEDIT-TEST-REC-2" :use '("COMMON-LISP"))
		   (use-lispedit "LISPEDIT-TEST-REC-2")))
(let ((*package* (find-package "LISPEDIT-TEST-REC-2")))
  (cl:flet ((ev (s) (eval (read-from-string s))))
    (test-equal "Definers return the name" "PP"
		(symbol-name (ev "(defstruct (pp) a)")))
    (ev "(defun early (x) x)")
    (ev "(defun other (x) x)")
    (ev "(defvar *v* 1)")
    (ev "(defmacro helper (x) (help x))")
    (ev "(defun help (x) (list '+ x '*v*))")
    (ev "(editf early '(3 (helper x)) 'lispedit::ok)")
    (makefile *record-file*)
    (test-equal "What a changed function needs is put before it" t
		(in-order (record-file-text) "DEFSTRUCT (PP)" "DEFMACRO HELPER"
			  "DEFUN EARLY" "DEFUN OTHER" "DEFVAR *V*" "DEFUN HELP "))
    (ev "(defmacro helper (x) (help (help x)))")
    (makefile *record-file*)
    (test-equal "And what a changed macro needs" t
		(in-order (record-file-text) "DEFUN HELP " "DEFMACRO HELPER"
			  "DEFUN EARLY" "DEFUN OTHER"))
    (test-equal "DELDEF" '("OTHER" nil nil)
		(list (symbol-name (ev "(deldef 'other)"))
		      (ev "(fboundp 'other)")
		      (ev "(deldef 'other)")))
    (makefile *record-file*)
    (test-equal "A forgotten definition is not written" nil
		(search "OTHER" (record-file-text)))))
(delete-file *record-file*)

;;; ============================================================
;;; 63. Comments
;;; ============================================================
(format t "~%--- Comments ---~%")

(write-record-file "
;;; The header

(defpackage \"LISPEDIT-TEST-REC\" (:use \"COMMON-LISP\"))
(in-package \"LISPEDIT-TEST-REC\")

;; Above F
(defun f (x) ; the number
  \"Doc; not a comment\"
  ;; First line
  ;; second line
  (let ((y 1) ; one
        (z 2)) #| two |#
    (cond ((null x) nil)
          ;; the usual case
          (t (+ x y z)))
    ;; last
    ))
(defvar *v* '(a ; in data
              b)) ; behind V
(defvar *odd* '; between
  foo)
(defvar *looks* '((* \"data\") 5))
(defvar *circ* '#1=(a ; round
                    . #1#))
(defun g (x) (char= x #\\;))
(progn
  ;; inside progn
  (defun h () #.(+ 1 1)))
;; The end
")
(let ((moved nil) text)
  (handler-bind ((warning #'(lambda (c)
			      (setq moved (princ-to-string c))
			      (muffle-warning c))))
    (load *record-file*))
  (test-equal "Moved comments are reported" '(t nil)
	      (list (in-order moved "between") (and (search "usual" moved) t)))
  (test-equal "Comments are part of the source"
	      '(lambda (x) (* "the number") "Doc; not a comment"
		(** "First line
second line"))
	      (sublis (list (cons (in-record "'x") 'x))
		      (subseq (get (in-record "'f") 'fncell) 0 5)))
  (test-equal "But not of the code" '(4 nil (:a :b) ((* "data") 5) t 2)
	      (in-record "(list (f 1) (f nil) (sublis '((a . :a) (b . :b)) *v*) *looks*
                                (eq *circ* (cdr *circ*)) (h))"))
  (setq text (saved-text))
  (test-equal "Comments are saved" t
	      (in-order text ";;; The header" ";; Above F" "(DEFUN F (X)" "; the number"
			"not a comment" ";; First line" ";; second line" "(Y 1)" "; one"
			"(Z 2)" "; two" "NIL)" ";; the usual case" "(T " ";; last" "))"
			"; in data" "B))" "; behind V" ";; between" "*ODD*"
			"*LOOKS*" "(* \"data\")" ";; inside progn" "DEFUN H" ";; The end"))
  (forget-record)
  (handler-bind ((warning #'muffle-warning))
    (load *record-file*))
  (test-equal "They can be loaded again" 4 (in-record "(f 1)"))
  (test-equal "And saved as the same text" t (equal text (saved-text))))
(test-equal "FINDCALLERS ignores comments" nil
	    (findcallers "the$" "LISPEDIT-TEST-REC"))
(in-record "(lispedit:editf f '(3 (* \"changed\")) 'lispedit::ok)")
(test-equal "Editing comments" t
	    (in-order (saved-text) ";; Above F" "(DEFUN F (X)" "; changed" "not a comment"))
(test-equal "The function still works" 4 (in-record "(f 1)"))
(in-record "(lispedit:editv *v* '(1 (* \"value\")) 'lispedit::ok)")
(test-equal "A value that looks like a comment stays a value" t
	    (in-order (saved-text) "(DEFVAR *V*" "((* \"value\") B)"))
(in-record "(lispedit:defun typed (x) (* \"by hand\") (list x))")
(test-equal "A comment typed at the terminal" '((1) t)
	    (list (in-record "(typed 1)")
		  (in-order (saved-text) "TYPED (X)" "; by hand" "(LIST X)")))
(delete-file *record-file*)

;;; ============================================================
;;; 64. EDITD
;;; ============================================================
(format t "~%--- EDITD ---~%")

(forget-record)
(write-record-file "
(defpackage \"LISPEDIT-TEST-REC\" (:use \"COMMON-LISP\"))
(in-package \"LISPEDIT-TEST-REC\")
(defstruct pt x ; across
  y)
(defstruct (pt3 (:include pt)) z)
(defun sum (p) (+ (pt-x p) (pt-y p)))
(defun unrelated () 1)
(defclass shape () ((n :initarg :n)))
(defgeneric area (s))
(defmethod area ((s shape)) 1)
(defmethod area ((s pt)) (pt-y s))
(defmethod area :around ((s pt)) (call-next-method))
(defvar *v* 1)
(defvar *dup* 2)
(deftype *dup* () 'integer)
(defmacro mac (x) x)
")
(load *record-file*)

(cl:defun say-record (string &optional (input ""))
  "Evaluate STRING in the test package with INPUT at the terminal.  Returns the output."
  (let* ((out (make-string-output-stream))
	 (*query-io* (make-two-way-stream (make-string-input-stream input) out)))
    (in-record string)
    (get-output-stream-string out)))

(in-record "(defvar *shape* (make-instance 'shape :n 1))")
(say-record "(lispedit:editd shape '(4 (n (size :initform 7))) 'lispedit::ok)")
(test-equal "Edit a class" '(7 7)
	    (in-record "(list (slot-value (make-instance 'shape) 'size) (slot-value *shape* 'size))"))
(test-equal "The new class is saved" t
	    (in-order (saved-text) "DEFCLASS SHAPE" ":INITFORM 7" "DEFGENERIC"))
(test-equal "Edit one method" '(2 5)
	    (progn (say-record "(lispedit:editd (defmethod area (shape)) '(4 2) 'lispedit::ok)")
		   (in-record "(list (area *shape*) (area (make-pt :y 5)))")))
(test-equal "Edit a method with a qualifier" '(5)
	    (progn (say-record "(lispedit:editd (defmethod area :around (pt)) '(5 (list (call-next-method))) 'lispedit::ok)")
		   (in-record "(area (make-pt :y 5))")))
(test-equal "Choose one of several" t
	    (in-order (say-record "(lispedit:editd area)" (format nil "2~%P OK "))
		      "1  (DEFGENERIC" "2  (DEFMETHOD" "3  (DEFMETHOD" "4  (DEFMETHOD"
		      "WHICH ONE?" "DEFMETHOD"))
(test-equal "Or none" t
	    (in-order (say-record "(lispedit:editd area)" (format nil "9~%")) "NOT EDITED"))
(test-equal "The kind tells which" t
	    (progn (say-record "(lispedit:editd (defvar *dup*) '(3 8) 'lispedit::ok)")
		   (eql 8 (in-record "*dup*"))))
(test-equal "Unknown definition" t
	    (in-order (say-record "(lispedit:editd nothing)") "NO RECORDED DEFINITION"))

(test-equal "Editing a variable sets it if its value was changed" '(1 (5) nil)
	    (list (progn (say-record "(lispedit:editd *v* '(n \"doc\") 'lispedit::ok)")
			 (in-record "(prog1 *v* (setq *v* '(5)))"))
		  (progn (say-record "(lispedit:editd *v* '(4 \"other\") 'lispedit::ok)")
			 (in-record "*v*"))
		  (progn (say-record "(lispedit:editd *v* '(3 nil) 'lispedit::ok)")
			 (in-record "*v*"))))
(test-equal "It is still a DEFVAR" t (in-order (saved-text) "(DEFVAR *V* NIL \"other\")"))
(test-equal "Functions are edited as by EDITF" 3
	    (progn (say-record "(lispedit:editd unrelated '(3 3) 'lispedit::ok)")
		   (in-record "(unrelated)")))

;; Structures
(let ((text (say-record "(lispedit:editd pt '(-3 color) 'lispedit::ok)" (format nil "y~%y~%y~%y~%"))))
  (test-equal "What uses a structure is defined again" t
	      (in-order text "PT3" "SUM" "AREA" "AREA"))
  (test-equal "But nothing else" nil (search "UNRELATED" text)))
(test-equal "Edit a structure" '(3 (9) 4 red)
	    (sublis (list (cons (in-record "'red") 'red))
		    (in-record "(list (sum (make-pt :x 1 :y 2)) (area (make-pt :y 9))
                                      (pt3-z (make-pt3 :z 4)) (pt-color (make-pt3 :color 'red)))")))
(test-equal "Its comments are kept" t
	    (in-order (saved-text) "(DEFSTRUCT PT" "COLOR" "X" "; across" "Y)"))

;; What can't be a definition
(test-equal "An error keeps the old definition" t
	    (in-order (say-record "(lispedit:editd *v* '(3 (car 5)) 'lispedit::ok)")
		      "ERROR" "EDIT SAVED"))
(test-equal "And not a definition" t
	    (in-order (say-record "(lispedit:editd shape '(1 foo) 'lispedit::ok)")
		      "NOT A DEFINITION" "EDIT SAVED"))
(test-equal "Both are unchanged" t
	    (in-order (saved-text) "DEFCLASS SHAPE" "(DEFVAR *V* NIL"))
(say-record "(lispedit:editd *v* '(3 6) 'lispedit::ok)")
(test-equal "The edit goes on from the saved one" 6 (in-record "*v*"))

(test-equal "Another name makes another definition" t
	    (in-order (say-record "(lispedit:editd (defmethod area (shape)) '(3 ((s integer))) 'lispedit::ok)")
		      "NEW DEFINITION"))
(test-equal "Both methods are there" '(2 2)
	    (in-record "(list (area *shape*) (area 1))"))
(test-equal "DELDEF of one method" '(2 gone)
	    (progn (in-record "(lispedit:deldef '(defmethod area (integer)))")
		   (list (in-record "(area *shape*)")
			 (handler-case (in-record "(area 1)")
			   (error () 'gone)))))
(delete-file *record-file*)

;;; ============================================================
;;; 65. Files
;;; ============================================================
(format t "~%--- Files ---~%")

(forget-record)
(clrhash *files*)
(clrhash *definitions*)
(defparameter *files-source* "
;;; The header

(defpackage \"LISPEDIT-TEST-REC\" (:use \"COMMON-LISP\"))
(in-package \"LISPEDIT-TEST-REC\")
#+no-such-lisp (defun other-lisp () 'kept)
(defvar *a* 1)   ; tail of a
(defvar *b*   2)
(setf (get 'x 'y)    'other-form)

;; About one
(defun one (x)
     (list    x))  ; behind one
(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; helper
  (defun helper (x) x)
  (setq *b* 3))
(defun cond-fn () #-no-such-lisp 1)

;;; Section

;; About gone
(defun gone () 1)
(defun last-one () (one 1))
#+no-such-lisp (foo)
;; The end
")
(cl:defun files-output ()
  (with-output-to-string (*standard-output*) (files?)))
(cl:defun replace-text (text &rest pairs)
  "Replace each first string in TEXT by the next one."
  (loop for (from to) on pairs by #'cddr
	do (let ((p (search from text)))
	     (unless p (error "~S not found" from))
	     (setq text (concatenate 'string (subseq text 0 p) to
				     (subseq text (+ p (length from)))))))
  text)
(cl:defun same-text (a b)
  "T, or both from where they differ."
  (let ((m (mismatch a b)))
    (or (null m) (list (subseq a m) (subseq b m)))))

(write-record-file *files-source*)
(load *record-file*)
(test-equal "Nothing has changed" t (in-order (files-output) "Nothing has changed"))
(test-equal "Nothing to save" nil (savefiles))

(in-record "(lispedit:editf one '(3 (vector x)) 'lispedit::ok)")
(test-equal "FILES? shows what has changed" t
	    (in-order (files-output) "lispedit-test-record" "CHANGED" "ONE"))
(test-equal "SAVEFILES returns the files" 1 (length (savefiles)))
(defparameter *expected*
  (replace-text *files-source* "(defun one (x)
     (list    x))" (string-trim '(#\Newline #\Space)
			       (let ((*print-case* :downcase)
				     (*package* (find-package "LISPEDIT-TEST-REC")))
				 (form-text (in-record "'(defun one (x) (vector x))") nil)))))
(test-equal "Only the changed definition is different in the file" t
	    (same-text *expected* (record-file-text)))
(test-equal "Nothing has changed any more" t
	    (in-order (files-output) "Nothing has changed"))

;; In an EVAL-WHEN, deleted, and new
(in-record "(lispedit:editf helper '(3 (one x)) 'lispedit::ok)
            (lispedit:deldef 'gone)
            (lispedit:defmacro brand-new (x) `(list ,x))
            (lispedit:editf last-one '(3 (brand-new 5)) 'lispedit::ok)")
(test-equal "Changed, new and removed" t
	    (in-order (files-output) "CHANGED" "HELPER" "CHANGED" "LAST-ONE"
		      "NEW" "BRAND-NEW" "REMOVED" "GONE"))
(savefiles)
(let ((text (record-file-text)))
  (test-equal "The file has them" t
	      (in-order text "(eval-when" ":execute)" ";; helper" "(defun helper (x)"
			"(one x)" "(setq *b* 3)" "#-no-such-lisp 1" ";;; Section"
			"(defmacro brand-new" "(defun last-one" "(brand-new 5)"
			"#+no-such-lisp (foo)" ";; The end"))
  (test-equal "A comment goes with its definition" nil (search "gone" text))
  (test-equal "The rest is the same" t
	      (eql (search "(eval-when" text) (search "(eval-when" *expected*)))
  (forget-record)
  (load *record-file*)
  (test-equal "It can be loaded" '(5) (in-record "(last-one)"))
  (test-equal "And is unchanged" t (in-order (files-output) "Nothing has changed")))

;; Something that would be lost
(in-record "(lispedit:editf cond-fn '(3 2) 'lispedit::ok)")
(let ((before (record-file-text)))
  (test-equal "Ask before #- is lost" t
	      (in-order (say-record "(lispedit:savefiles)" (format nil "n~%"))
			"COND-FN" "NOT WRITTEN"))
  (test-equal "It was not written" t (same-text before (record-file-text)))
  (say-record "(lispedit:savefiles)" (format nil "y~%"))
  (test-equal "It is if that is right" t
	      (same-text (replace-text before "#-no-such-lisp 1" "2") (record-file-text))))

;; Changed by something else
(in-record "(lispedit:editf one '(3 (list x x)) 'lispedit::ok)")
(write-record-file (concatenate 'string (record-file-text) "; from another editor"))
(let ((before (record-file-text)))
  (test-equal "A file changed by something else is not written" t
	      (in-order (say-record "(lispedit:savefiles)") "CHANGED BY SOMETHING ELSE"))
  (test-equal "It is as it was" t (same-text before (record-file-text))))

;; Removed with another editor
(write-record-file (replace-text (record-file-text) "(defvar *b*   2)" ""))
(load *record-file*)
(test-equal "What was removed from a file does not come back" '(t nil t)
	    (list (in-order (files-output) "In no file" "*B*")
		  (savefiles)
		  (in-record "(boundp '*b*)")))

;; A file that can't be loaded completely
(defparameter *record-file-2* "/tmp/lispedit-test-record-2.lisp")
(ignore-errors (delete-file *record-file-2*))
(let ((*record-file* *record-file-2*))
  (write-record-file "(in-package \"LISPEDIT-TEST-REC\") (defun second-fn () 1) (car 5) (defun third-fn () 1)")
  (ignore-errors (load *record-file*))
  (in-record "(lispedit:editf second-fn '(3 2) 'lispedit::ok)")
  (test-equal "A file that was not loaded completely is not written" '(nil t)
	      (list (savefiles) (in-order (record-file-text) "second-fn () 1" "third-fn"))))
(delete-file *record-file-2*)

;; Moving to a new file
(in-record "(lispedit:deldef 'second-fn)
            (lispedit:deldef '*b*)
            (lispedit:addtofile '*a* \"/tmp/lispedit-test-record-2.lisp\")")
(test-equal "ADDTOFILE moves a definition to a new file" 2 (length (savefiles)))
(test-equal "It is there" t
	    (let ((*record-file* *record-file-2*))
	      (in-order (record-file-text) "(in-package \"LISPEDIT-TEST-REC\")" "(defvar *a* 1)")))
(test-equal "And not in the old one" nil (search "*a*" (record-file-text)))
(test-equal "Then nothing has changed" t (in-order (files-output) "Nothing has changed"))
(forget-record)
(clrhash *files*)
(load *record-file*)
(load *record-file-2*)
(test-equal "Both can be loaded" '(1 (5)) (in-record "(list *a* (last-one))"))

;; MAKEFILE
(makefile *record-file* "LISPEDIT-TEST-REC")
(test-equal "A copy made by MAKEFILE does not take definitions away" t
	    (and (equal (eddef-file (car (find-definitions (in-record "'*a*"))))
			(file-path *record-file-2*))))
(delete-file *record-file-2*)
(forget-record)
(clrhash *files*)
(make-package "LISPEDIT-TEST-REC" :use '("COMMON-LISP"))
(use-lispedit "LISPEDIT-TEST-REC")
(in-record "(defun m1 () 1) (defvar *m2* 2)")
(makefile *record-file* "LISPEDIT-TEST-REC")
(test-equal "Definitions belong to the file written by MAKEFILE" t
	    (in-order (files-output) "Nothing has changed"))
(in-record "(defun m1 () 3) (defstruct m3 a)")
(test-equal "And are tracked from then on" t
	    (in-order (files-output) "CHANGED" "M1" "NEW" "M3"))
(savefiles)
(test-equal "SAVEFILES updates it" t
	    (in-order (record-file-text) "DEFPACKAGE" "(DEFUN M1 () 3)" "*M2*"
		      "(DEFSTRUCT M3" (string #\Newline)))
(test-equal "What was new is now in the file" t
	    (in-order (files-output) "Nothing has changed"))
(forget-record)
(clrhash *files*)
(load *record-file*)
(test-equal "It can be loaded too" '(3 2) (in-record "(list (m1) *m2*)"))
(delete-file *record-file*)

;;; ============================================================
;;; Summary
;;; ============================================================
(format t "~%========================================~%")
(format t "Results: ~A/~A passed, ~A failed~%"
	*pass-count* *test-count* *fail-count*)
(format t "========================================~%")

(if (zerop *fail-count*)
    (format t "ALL TESTS PASSED~%")
    (format t "SOME TESTS FAILED~%"))

(sb-ext:exit :code *fail-count*)
