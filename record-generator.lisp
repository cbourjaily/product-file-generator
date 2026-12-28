#|Program name: record-generator.lisp
Author: Christopher Vote
Description: A GUI that creates book records from data input by a user
in text fields.|#


;;;; Startup Code ========================================================


;;; To allow file to run as a script from the terminal
(unless (find-package "QL")
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))

;;; Loads "ltk": LTK Common Lisp binding to TK
;;; Loads "parse-float": Used in #'verify-price and #'format-price
;;; Loads "cl-csv": CL library for CSVs, used in #'generate-product-file
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload '("ltk" "parse-float" "cl-csv")))

;;; Creates this program's package and gives it access to Common Lisp and
;;; LTK.
(defpackage :product-file-generator
  (:use :common-lisp :ltk))

;;; Everything below belongs to this package
(in-package :product-file-generator)     ; Also put this in REPL to use.

;;; Loads data.lisp from the same directory
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "data.lisp"
			 (or *compile-file-truename* *load-truename*))))

;;; Seeds random
(setf *random-state* (make-random-state t))


;;;; Storage =============================================================

;;; default-dir : Default directory to which the save path for generated
;;; records may be restored.
(defparameter *default-dir*
  (merge-pathnames "Documents/record-generator/"
		   (user-homedir-pathname)))

;;; records-dir : directory where generated records are saved.
;;; Starts as the default; replaced by the saved path if one exists.
(defparameter *records-dir*
  (merge-pathnames "Documents/record-generator/"
		   (user-homedir-pathname)))

;;; Check if *records-dir* directory exists or try to create it if not.
(ensure-directories-exist *records-dir*)


;;; *saved-path-dir* : directory for saving the output path of
;;; generated files.
(defparameter *saved-path-dir*
  (uiop:xdg-config-home "record-generator/"))

;;; Check if *saved-path-dir* directory exists or try to create
(ensure-directories-exist *saved-path-dir*)

;;; *saved-path-filename*  : complete directory and filename path for save
;;; location of current record output location
(defparameter *saved-path-filename*
  (merge-pathnames "saved-path.txt" *saved-path-dir*))

;;; *db-dir* : directory for file saving databases.
(defparameter *db-dir*
  (uiop:xdg-data-home "record-generator/db/"))

;;; Check if *db-dir* directory exists or try to create it if not.
(ensure-directories-exist *db-dir*)

;;; *id-db-filename* : holds complete path and filename for saving file.
;;; location of *id-db*.
(defparameter *id-db-filename*
  (merge-pathnames "ids.db" *db-dir*))

;;; *id-db* : database for saving all ids generated.
(defparameter *id-db* nil)

;;; *pending-filename* : complete path and filename for saving the pending
;;; record list between sessions.
(defparameter *pending-filename*
  (merge-pathnames "pending-records.db" *db-dir*))

#| Code citation: #'save-db and #'load-db from and associated functions
adapted from:
Seibel, Peter. Practical Common Lisp, Chapter 3, "Syntax and Semantics."
Apress, 2005.|#

;;; save-db : data filepath -> does not return
;;; Takes data contents and a complete filename and saves the
;;; data to the file. 
(defun save-file (data filename)
  (with-open-file (out filename
		       :direction :output
		       :if-exists :supersede)
    (with-standard-io-syntax
      (print data out))))

;;; load-file : filename -> data or nil
;;; Reads and returns the data in filename. Returns nil if the file
;;; doesn't exist yet.
;;; usage: (setf *id-db* (load-file *id-db-filename*))
(defun load-file (filename)
  (with-open-file (in filename :if-does-not-exist nil)
    (when in
      (with-standard-io-syntax
	(let ((*read-eval* nil))
	  (read in))))))

;;; Load saved IDs (nil on first run, when no file exists yet)
(setf *id-db* (load-file *id-db-filename*))

;;; Load saved output path, if one exists; otherwise keep the default
(let ((saved-path (load-file *saved-path-filename*)))
  (when saved-path
    (setf *records-dir* saved-path)))


;;;;----------------------------------------------------------------------
;;;; Program code
;;;;----------------------------------------------------------------------


;;;; Constants ===========================================================


;;; *id-length* : Sets the global length for *current-id*
(defparameter *id-length* 40)

;;; *id-chars* : The characters from which an ID may be created
(defparameter *id-chars*
  "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ1234567890")

;;; *error-string-length* : max length for format strings of erroneous
;;; input so as not to produce excessively lengthy *error-report*
;;; string.
(defparameter *error-string-length* 13)

;;; *year-length* : constant for the length of a valid year entry.
(defparameter *year-length* 4)

;;; *last-row* : constant for the final row of record-gui.
(defparameter *last-row* 30)


;;;; Functions ================================================================


;;; generate-id : (uses *id-chars*, *id-length*)
;;; Generates a random string sequence of length *id-length*, comprised of
;;; random characters from *id-chars*.
(defun generate-id (&optional (accum ""))
  ;; Guard: Stop if every possible ID is taken.
  (when (and (string= accum "")
	     (>= (length *id-db*)
		 (expt (length *id-chars*) *id-length*)))
    (error "All possible IDs are in use."))
  (let* ((char-range (length *id-chars*))
	 (rand (random char-range))
	 (id-char (subseq *id-chars* rand (1+ rand))))
    (cond
      ((= (length accum) *id-length*)
       ;; Ensure that accum is not in *id-db*, recreate if it is.
       (if (member accum *id-db* :test #'string=)
	   ;; is in DB, regenerate
	   (generate-id)
	   ;; is not in DB, set and save.
	   (progn
	     (push accum *id-db*)
	     (save-file *id-db* *id-db-filename*)
	     (setf *current-id* accum))))
      (T (generate-id (concatenate 'string accum id-char))))))


;;; make-info-button : parent, info, label -> button
;;; Creates a button that pops up info text. Default behavior creates a button
;;; labeled "?".
(defun make-info-button (parent info &optional (label "?"))
  (make-instance 'button
		 :master parent
		 :text label
		 :command (lambda ()
			    (do-msg info))))


;;; make-row : master widget, info string, row number, label string -> GUI entry
;;; Takes a reference to a master container, text description of expected input,
;;; designated row, and label text. Creates a GUI row within the master widget,
;;; and returns the entry field. See data.lisp for *row-info-list* structure.
(defun make-rows (parent &optional (data-list *row-info-list*))
  (if data-list
      (progn
	(let* ((data (car data-list))
	       (info-string (cadr data))
	       (title (car data))
	       (row-num (caddr data))
	       (field-key (cadddr data))
	       (info-button (make-info-button parent info-string))
	       (label (make-instance 'label
				     :master parent
				     :text title))
	       (entry (make-instance 'entry
				     :master parent
				     :width 30)))
	  (grid info-button row-num 0 :sticky "e" :padx 5 :pady 5)
	  (grid label row-num 1 :sticky "w" :padx 5 :pady 5)
	  (grid entry row-num 2 :padx 5 :pady 5)
	  ;; build associative list
	  (setf *entry-log* (cons field-key (cons entry *entry-log*))))
	(make-rows parent (cdr data-list)))))


#|Code citation: error handling with handler-case in #'set-path function
referenced at:
https://lispcookbook.github.io/cl-cookbook/error_handling.html.|#

;;; set-path : GUI entry -> Does not return.
;;; Confirms new filepath entry is legal, and creates requisite directory or
;;; directories if needed. Handles file-error in event of an illegal path,
;;; alerting the user, and displaying the retained path. If a path is
;;; successfully changed, the new path is displayed in a popup.
(defun set-path (entry win)
  ;; Check if entry ends with a "/" and if not, add one.
  (cond
    ((not (string= (subseq entry (1- (length entry))) "/"))
     (set-path (concatenate 'string entry "/") win))
    (T
     (let* ((error-flag 'T)
	    (proposed-path
	      (handler-case
		  (ensure-directories-exist entry)
		(file-error ()
		  (progn
		    (setf error-flag 'F)
		    (do-msg (format nil
				    "~a is not a valid path name.~%Retaining path: ~a"
				    entry *records-dir*))
		    (destroy win))))))
       (unless (eq error-flag 'F)
	 (progn
	   ;; Set path in global variable
	   (setf *records-dir* (truename proposed-path))
	   ;; Save the path to file
	   (save-file *records-dir* *saved-path-filename*)
	   ;; Alert the user of success
	   (do-msg (format nil "Path set to ~a" *records-dir*))
	   ;; Close window.
	   (destroy win)))))))

(defun confirm-default-path (win)
  (let* ((default-win (make-instance 'toplevel))
	 (default-lf (make-instance 'labelframe
				    :master default-win
				    :text "Restore Default Filepath"))
	 (default-message (make-instance 'message
					 :master default-lf
					 :text "Restore output filepath to default?"))
	 (button-frame (make-instance 'frame :master default-lf))
	 (confirm-button (make-instance 'button
					:master button-frame
					:text "Confirm"
					:command (lambda ()
						   (destroy default-win)
						   (set-path (namestring *default-dir*) win))))
	 (cancel-button (make-instance 'button
				       :master button-frame
				       :text "Cancel"
				       :command (lambda ()
						  (destroy default-win)))))
    (grid default-message 0 0 :padx 5 :pady 5)
    (grid button-frame 1 0 :sticky "e" :padx 5 :pady 5)
    (pack confirm-button :side :left :padx 5)
    (pack cancel-button :side :left :padx 5)
    (pack default-lf :padx 10 :pady 10)))


;;; edit-filepath : handle the edit filepath option.
;;; Opens a frame which includes a field pre-filled with the current filepath.
;;; Editing the path triggers an operation that checks if a path is legal,
;;; including creating the requisite directory or directories, if applicable.
;;; Success is indicated by a popup message which displays the new path, while
;;; failure is indicated with an alert that notifies the user and displays the
;;; current filepath, unchanged.
(defun edit-filepath ()
  (let* ((win (make-instance 'toplevel))
	 (path-lf (make-instance 'labelframe
				 :master win
				 :text "Edit Filepath"))
	 ;; Info button to explain edit-filepath usage.
	 (info-button (make-info-button path-lf *edit-usage* "Usage Info"))
	 (entry-frame (make-instance 'frame :master path-lf))
	 (path-label (make-instance 'label
				    :master entry-frame
				    :text "Filepath:"))
	 (path-entry (make-instance 'entry
				    :master entry-frame
				    :width 30))
	 (button-frame (make-instance 'frame :master path-lf))
	 (confirm-button (make-instance 'button
					:master button-frame
					:text "Confirm"
					:command (lambda ()
						   (set-path (text path-entry) win))))
	 (cancel-button (make-instance 'button
				       :master button-frame
				       :text "Cancel"
				       :command (lambda ()
						  (destroy win))))
	 (default-button (make-instance 'button
					:master button-frame
					:text "Restore Default"
					:command (lambda ()
						   (confirm-default-path win)))))
    ;; Set initial text value of path-entry
    (setf (text path-entry) *records-dir*)
    (grid info-button 0 0 :sticky "e" :padx 5 :pady 5)
    (grid entry-frame 1 0 :sticky "w" :padx 5 :pady 5)
    (grid button-frame 2 0 :sticky "e" :padx 5 :pady 5)
    (pack confirm-button :side :left :padx 5)
    (pack cancel-button :side :left :padx 5)
    (pack default-button :side :left :padx 5)
    (pack path-label :side :left :padx 5)
    (pack path-entry :side :left :padx 5)
    (pack path-lf :padx 10 :pady 10)))


;;; do-clear : (uses *id-label* global), list of entries -> Does not return.
;;; Empties every entry in the log, then gives new record a new ID.
;;; entry log format: (assoc key, entry alternating)
(defun do-clear (&optional (log *entry-log*))
  (cond
    ((null log)
     (setf (text *id-label*) (generate-id)))
    (T
     (setf (text (cadr log)) "")
     (do-clear (cddr log)))))


;;; clear-gui : -> Does not return.
;;; Clears entries in *entry-log* and seperately resets record ID.
;;; Triggers a warning to protect against accidental deletion of
;;; entries.
(defun clear-gui ()
  (let* ((win (make-instance 'toplevel))
	 (clear-lf (make-instance 'labelframe
				  :master win
				  :text "Clear Records"))
	 (clear-message (make-instance 'message
				       :master clear-lf
				       :text *clear-text*))
	 (button-frame (make-instance 'frame :master clear-lf))
	 (cancel-button (make-instance 'button
				       :master button-frame
				       :text "Cancel"
				       :command (lambda ()
						  (destroy win))))
	 (confirm-button (make-instance 'button
					:master button-frame
					:text "Confirm"
					:command (lambda ()
						   (do-clear)
						   (destroy win)))))
    (grid clear-message 0 0 :sticky "e" :padx 5 :pady 5)
    (grid button-frame 1 0 :sticky "e" :padx 5 :pady 5)
    (pack cancel-button :side :left :padx 5)
    (pack confirm-button :side :left :padx 5)
    (pack clear-lf :padx 10 :pady 10)))


;;; verify-req : (Uses *req-list* and 'nil accumulator)
;;; Checks for blank inputs among required entries.
;;; Required entries: Title, Price, Description, Binding Text, Book Condition.
;;; curr-data form: (car <- accessor) (cadr <- title)
(defun verify-req (&optional (data *req-list*) (accum nil))
  (if (null data)
      accum
      (let* ((curr-data (car data))
	     (content (funcall (car curr-data) *record-struct*))
	     (title (cadr curr-data)))
	(cond
	  ((string= content "")
	   ;; if content is empty, recursively add title to accum
	   (verify-req (cdr data)
		       (cons title accum)))
	  (T (verify-req (cdr data) accum))))))


;;; verify-length : (uses *verify-length-list* and 'nil accumulator) -> list
;;; Helper function for verify-struct to check the lengths of the members.
;;; Returns a list of lists of too-long items, expected length, and actual
;;; length.
;;; curr-data format: (car <- accessor) (cadr <- max length) (caddr <- title)
(defun verify-length (&optional (data *length-list*) (accum nil))
  (if (null data)
      accum
      (let* ((curr-data (car data))
	     (len (length (funcall (car curr-data) *record-struct*)))
	     (expected (cadr curr-data))
	     (title (caddr curr-data)))
	(cond
	  ((> len (cadr curr-data))
	   ;; If violation, recursively add report to accum
	   (verify-length (cdr data) (cons
				      (format nil
					      "~a.~%Max length: ~a.~%Actual length: ~a"
					      title expected len)
				      accum)))
	  (T (verify-length (cdr data) accum))))))


;;; format-price : (edits *record-struct*) -> does not return
;;; re-formats the price in the struct into a float with two decimals.
(defun format-price ()
  (let* ((price (parse-float:parse-float
		 (record-price *record-struct*)))
	 (format-price
	   ;; minimum price is 1.00 so handle that as a branch
	   (if (< price 1)
	       "1.00"
	       (format nil "~,2f" price))))
    ;; Procedure simply modifies price entry in *record-struct*
    (setf (record-price *record-struct*) format-price)))


#|Code citation: multiple-value-bind usage referenced at:
https://lisp-docs.github.io/cl-language-reference/chap-5/f-d-dictionary/multiple-value-bind_macro
parse-float usage referenced at:
https://quickdocs.org/parse-float|#

;;; verify-price : (uses #'record-price, *record-struct*) -> 'T or nil
;;; Checks that price is an integer or float. If so, formats price into
;;; a two-decimal float and returns 'T. Otherwise, returns nil.
(defun verify-price ()
  (let* ((price (record-price *record-struct*))
	 (is-valid-price
	   ;; First return value is parsed float or nil and second is
	   ;; index into the string of the delimiter that terminated
	   ;; parse or upper bounding index.
	   (multiple-value-bind (num pos)
	       (parse-float:parse-float price :junk-allowed T)
	     ;; price is valid float if num is not nil and pos = (length price)
	     (if (or (null num)
		     (not (= (length price) pos))
		     ;; special check for negative numbers; lacking this, a negative
		     ;; would be set to 1.00, which might not be desirable.
		     (< num 0))
		 nil
		 T))))
    (if is-valid-price
	(progn
	  (format-price)
	  T)
	nil)))


;;; is-integer : string -> boolean
;;; Takes a string and returns T if the string is of an integer and
;;; false otherwise.
(defun is-integer (s)
  (multiple-value-bind (num pos)
      ;; First return value is parsed int or nil and second is
      ;; index into the string of the delimiter that terminated
      ;; parse or upper bounding index.
      (parse-integer s :junk-allowed T)
    ;; s is valid int if num is not nil and pos = (length year)
    (if (or (null num)
	    (not (= (length s) pos)))
	nil
	;; return the number so it can be used as int or boolean
	num)))


;;; verify-year : (uses #'record-year, *record-struct*)
;;; Checks that year is integer of length 4.
(defun verify-year ()
  (let* ((year (record-year *record-struct*))
	 (is-valid-year
	   (cond
	     ;; If year is empty, consider it valid
	     ((string= year "") T)
	     ((not (is-integer year)) nil)
	     ;; year must be length 4
	     (T (= (length year) 4)))))
    is-valid-year))


;;; verify-quantity : (uses #'record-quantity, *record-struct*)
;;; Checks that quantity is integer between 0 and 999
(defun verify-quantity ()
  (let* ((quantity (record-quantity *record-struct*))
	 (is-int (is-integer quantity))
	 (is-valid-quantity
	   (cond
	     ;; If quantity is empty, consider it valid
	     ((string= quantity "") T)
	     ((not is-int) nil)
	     ;; check that the int is in range 0-999
	     (T (and (>= is-int 0) (<= is-int 999))))))
	 is-valid-quantity))

;;; build-error-report : list, list, bool, bool, bool -> does not return
;;; (fills *error-report*)
;;; generates error report by formatting a string with results of req-check,
;;; length-check, price-check, year-check, and quantity check.
(defun build-error-report (req-check length-check price-check year-check quantity-check)
  ;; first, clear *error-report* to ensure a clean slate
  (setf *error-report* "")
  ;; truncate-string : string -> string
  ;; Formats error strings by truncating strings of excessive length.
  ;; Uses constant *error-string-length* to truncate too-lengthy inputs.
  ;; Called by build-price and build-year.
  (flet ((truncate-string (error-string)
	   (if (<= (length error-string) *error-string-length*)
	       error-string
	       (format nil "~a~a~%"
		       ;; *error-string-length* currently set to 13.
		       (subseq error-string 0 (- *error-string-length* 3)) "..."))))
    (labels (;; build-req : (list-of-titles) ("" accum) -> formatted string
	     ;; Recursively processes req-check and builds a string to document any
	     ;; errors in the way of empty required entries.
	     ;; req-check format: (car <- title)
	     (build-req (&optional (req-errors req-check) (accum ""))
	       (cond
		 ((null req-errors) accum)
		 (T
		  (cond
		    ;; Handle first error detected
		    ((string= accum "")
		     ;; Check if there is only one req error or multiple
		     (if (= (length req-check) 1)
			 ;; one error
			 (build-req (cdr req-errors)
				    (format nil "~a~%~a.~%~%" *one-req-pref*
					    (car req-errors)))
			 ;; multiple errors
			 (build-req (cdr req-errors)
				    (format nil "~a~%~a" *mult-req-pref*
					    (car req-errors)))))
		    ;; format for last item on string
		    ((null (cdr req-errors))
		     (build-req (cdr req-errors)
				(format nil "~a, ~a.~%~%" accum  (car req-errors))))
		    ;; format for other than last item.
		    (T (build-req (cdr req-errors)
				  (format nil "~a, ~a" accum (car req-errors))))))))
	     ;; build-length : (list-of-formatted-strings) ("" accum) -> formatted string
	     ;; Recursively processeses length-check and builds a string to document any
	     ;; errors in the way of longer-than-expected-max-length entries.
	     ;; length-check format: (car <- formatted length error string)
	     (build-length (&optional (length-errors length-check) (accum ""))
	       (cond
		 ((null length-errors) accum)
		 (T
		  (cond
		    ;; Handle first error detected
		    ((string= accum "")
		     ;; Check if there is one length error or multiple
		     (if (= (length length-check) 1)
			 ;; One length error
			 (build-length (cdr length-errors)
				       (format nil "~a~%~a.~%~%" *one-len-pref*
					       (car length-errors)))
			 ;; multiple length errors
			 (build-length (cdr length-errors)
				       (format nil "~a~%~a~%" *mult-len-pref*
					       (car length-errors)))))
		    ;; Check if this is the last error
		    ((null (cdr length-errors))
		     ;; extra ~% for last substring
		     (build-length (cdr length-errors)
				   (format nil "~a~a~%~%" accum (car length-errors))))
		    ;; other than last substring
		    (T (build-length (cdr length-errors)
				     (format nil "~a~a~%" accum (car length-errors))))))))
	     ;; build-price : (uses boolean: price-check) -> formatted string or empty string
	     ;; Calls (record-price *record-struct*) to retrieve current input.
	     ;; Takes boolean indicating presence or not of price error, and returns
	     ;; a formatted string if an error is present; otherwise an empty string.
	     ;; price-check format: nil indicates error.
	     (build-price ()
	       (if (not price-check)
		   ;; error detected, construct formatted string
		   (format nil "~a~%Actual input: ~a~%~%" *price-pref*
			   (truncate-string (record-price *record-struct*)))
		   ;; Returning empty string on no error necessary for
		   ;; constructing *error-report*
		   ""))
	     ;; build-year : (uses boolean: year-check) -> formatted string or empty string
	     ;; Calls (record-year *record-struct*) to retrieve current input.
	     ;; Takes boolean indicating presence or not of year error, and returns a formatted
	     ;; string if an error is present; otherwise an empty string.
	     ;; year-check format: nil indicates error.
	     (build-year ()
	       (if (not year-check)
		   ;; error detected, construct formatted string
		   (format nil "~a~%Actual input: ~a~%~%"
			   *year-pref*
			   (truncate-string
			    (record-year *record-struct*)))
		   ""))
	     (build-quantity ()
	       (if (not quantity-check)
		   ;; error detected, construct formatted string
		   (format nil "~a~%Actual input: ~a~%"
			   *quantity-pref*
			   (truncate-string
			    (record-quantity *record-struct*)))
		   "")))		   
      ;; Assemble errors
      (let ((error-message
	      (format nil "~a~a~a~a~a"
		      (build-req)
		      (build-length)
		      (build-price)
		      (build-year)
		      (build-quantity))))
	;; Build *error-report* with complete message if error-message is not empty
	(if (not (string= error-message ""))
	    (setf *error-report* (format nil "~a~%~%~a~%~a"
					 *error-pref*
					 error-message
					 *error-suffix*)))))))


;;; verify-struct : accum "" -> string 
;;; Uses globals *record-struct*, *error-report*.
;;; Populates default values. Calls functions to check for errors based on entry specs.
;;; Calls a function to construct *error-report*.
(defun verify-struct ()
  ;; Empty quantity becomes 1.
  (when
      (string= (record-quantity *record-struct*) "")
    ;; set default quantity in struct to 1
    (setf (record-quantity *record-struct*) "1")
    ;; set default quantity in field to 1
    (setf (text (getf *entry-log* :quantity)) "1"))
  ;; Empty product-type becomes "book"
  (when
      (string= (record-product-type *record-struct*) "")
    ;; set default product-type value in struct to "book" 
    (setf (record-product-type *record-struct*) "book")
    ;; set default product-type value in field to "book"
    (setf (text (getf *entry-log* :product-type)) "book"))
  ;; check for missing required entries; excess lengths; bad price/year formats
  (let (;; detect missing required fields
	(req-check (verify-req))
	;; detect excess lengths
	(length-check (verify-length))
	;; detect (and if possible correct) malformed price input
	(price-check (verify-price))
	;; detect malformed year input
	(year-check (verify-year))
	(quantity-check (verify-quantity)))
    (build-error-report req-check length-check price-check year-check quantity-check)))


;;; record-values : record -> list
;;; Returns a record's field values in AbeBooks column order.
(defun record-values (rec)
  (list (record-listing-id rec) (record-title rec) (record-author rec)
        (record-illustrator rec) (record-price rec) (record-quantity rec)
        (record-product-type rec) (record-description rec) (record-binding rec)
        (record-condition rec) (record-publisher rec) (record-place rec)
        (record-year rec) (record-isbn rec) (record-catalog1 rec)
        (record-catalog2 rec) (record-catalog3 rec) (record-keywords rec)
        (record-jacket rec) (record-edition rec) (record-printing rec)
        (record-signed rec) (record-volume rec) (record-size rec)
        (record-img rec) (record-weight rec) (record-weight-unit rec)
        (record-shipping-id rec) (record-language rec)))

;;; backup-pending : -> Does not return.
;;; Saves the pending record list to disk, so it survives a restart.
(defun backup-pending ()
  (save-file *record-list* *pending-filename*))


;;; restore-pending : -> Does not return.
;;; Loads the pending record list saved by #'backup-pending, if one exists.
(defun restore-pending ()
  (setf *record-list* (load-file *pending-filename*)))


;;; store-record : -> Does not return.
;;; Adds the current record to the pending list, backs it up, and clears
;;; the form.
(defun store-record ()
  (push *record-struct* *record-list*)
  (backup-pending)
  (do-clear)
  (do-msg (format nil "Record added. ~a record(s) pending."
                  (length *record-list*))))


;;; display-errors : (uses *error-report*) -> does not return
;;; Displays a report of errors to the user in a window, and gives the options to
;;; edit the file, which simply closes the window, or to override, which calls
;;; #'store-record.
(defun display-errors ()
  (let* ((win (make-instance 'toplevel))
	 (error-frame (make-instance 'frame
				     :master win))
	 (error-message (make-instance 'message
				       :master error-frame
				       :text *error-report*))
	 (button-frame (make-instance 'frame :master error-frame))
	 (edit-button (make-instance 'button
				     :master button-frame
				     :text "Edit Entries"
				     :command (lambda ()
						     (destroy win))))
	 (override-button (make-instance 'button
					 :master button-frame
					 :text "Override"
					 :command (lambda ()
						    (destroy win)
						    (store-record)))))
    (grid error-message 0 0 :padx 5 :pady 5)
    (grid button-frame 1 0 :sticky "e" :padx 5 :pady 5)
    (pack edit-button :side :left :padx 5)
    (pack override-button :side :left :padx 5)
    (pack error-frame)))


;;; add-record : -> Does not return
;;; The function builds *record-struct* by calling #'build-struct. It then verifies the
;;; data and applies default behaviors by calling #'verify-struct. If errors are found,
;;; the user is shown the errors, and given the choice to edit the fields, or override
;;; the record with errors. If no errors are detected, a record is created directly.
;;; When a record is created, it is saved in a pending list.
(defun add-record ()
  (build-struct)
  (verify-struct)
  (if (string= *error-report* "")
      (store-record)
      (display-errors)))


#|Code citations:
For GUI construction, I referred to the LTK tutorials and man pages at:
https://www.peter-herth.de/ltk/ltkdoc/, along with the TK man pages at:
https://www.tcl-lang.org/man/tcl9.0.2/ and LTK the guide at:
https://en.wikibooks.org/wiki/Common_Lisp/External_libraries/Ltk and
the guidance specific to scroll bars at:
https://mailman3.common-lisp.net/hyperkitty/list/ltk-user@lists.common-lisp.net/thread/QWLYQ6WAQ7ZFAHWCQKKV4F32UKRCYQSU/
|#

;;; record-gui : collects book record data from user in a GUI interface.
;;; Includes buttons to clear and add record.
(defun record-gui ()  
  (let* ((win (make-instance 'toplevel))
	 (scroll-frame (make-instance 'ltk:scrolled-frame :master win))
	 (lf (make-instance 'labelframe
			    :master (interior scroll-frame)
			    :text "Add Record"))
	 ;; listing ID
	 (id-info (make-info-button lf (cadr *id-info*)))
	 (unique-id (generate-id))
	 (id-label (make-instance 'label
				  :master lf
				  :text (car *id-info*)))
	 (id-content (make-instance 'label
				    :master lf
				    :text unique-id
				    :width 30))
	 (add-button (make-instance 'button
				    :master lf
				    :text "Add Record"
				    :command (lambda ()
					       (add-record))))
	 (button-frame (make-instance 'frame :master lf))
	 (clear-button (make-instance 'button
				      :master button-frame
				      :text "Clear"
				      :command (lambda ()
						 (clear-gui)))))
    ;; Fresh entry log for this form
    (setf *entry-log* nil)
    ;; Make ID label reachable from anywhere (used by do-clear)
    (setf *id-label* id-content)
    ;; Additional rows are created by #'make-rows which extracts data from *row-info-list*
    (make-rows lf)
    (grid id-info (caddr *id-info*) 0 :sticky "e" :padx 5 :pady 5)
    (grid id-label (caddr *id-info*) 1 :sticky "w" :padx 5 :pady 5)
    (grid id-content (caddr *id-info*) 2 :padx 5 :pady 5)
    (grid add-button *last-row* 1 :sticky "e" :padx 5 :pady 5)
    (grid button-frame *last-row* 2 :sticky "w" :padx 5 :pady 5)
    (pack clear-button :side :left :padx 5)
    (pack lf :padx 10 :pady 10)
    (pack scroll-frame :fill :both :expand t)
    ;; Remove horizontal scrollbar
    (grid-forget (hscroll scroll-frame))
    (set-geometry-wh win 700 (- (screen-height) 200))))
