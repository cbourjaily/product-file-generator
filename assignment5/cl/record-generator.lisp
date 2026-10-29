#|
Program name: record-generator.lisp
Author: Christopher Vote
Description: A GUI that creates a book records from data input by a user in text fields
and produces a CSV file for each record.
|#

#||| Startup Code |||#

;;; To allow file to run as a script from the terminal
(unless (find-package "QL")
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))

;;; Loads LTK Common Lisp binding to TK
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload "ltk"))

;;; Creates this program's package and gives it access to Common Lisp and LTK
(defpackage :record-generator
  (:use :common-lisp :ltk))

;;; Everything below belongs to this package 
(in-package :record-generator)     ; Also put this in REPL to use.

;;; Loads info.lisp from the same directory
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "data.lisp"
			 (or *compile-file-truename* *load-truename*))))


#||||| Program code |||||#

;;; Folder where CSV records are saved (created if missing)
(defparameter *records-dir*
  (merge-pathnames "records/" (user-homedir-pathname)))

;;; *current-id* : The unique ID for the current record.
(defvar *current-id* 0)

;;; *record-struct* : Holds listing ID and all user input
(defvar *record-struct*)

;;; *error-list* : collects errors discovered during *product-struct* verification.
(defvar *error-list)

;;; Check if directory exists or try to create
(ensure-directories-exist *records-dir*)

;;; *entry-log* : list of all entries standard entries in record-gui, useful for clear.
(defvar *entry-log* nil)

;;; *last-row* : constant for the final row of record-gui.
(defvar *last-row* 29)

#||| Functions |||#

;;; generate-id : creates a unique listing ID for a record of max 40 chars
;;; TEMP VERSION
(defun generate-id ()
  (setf *current-id* (1+ *current-id*))
  *current-id*)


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
	       (info-button (make-info-button parent (cadr data)))
	       (label (make-instance 'label
				     :master parent
				     :text (car data)))
	       (entry (make-instance 'entry
				     :master parent
				     :width 30)))
	  (grid info-button (caddr data) 0 :sticky "e" :padx 5 :pady 5)
	  (grid label (caddr data) 1 :sticky "w" :padx 5 :pady 5)
	  (grid entry (caddr data) 2 :padx 5 :pady 5)
	  ;; build associative list
	  (setf *entry-log* (cons (cadddr data) (cons entry *entry-log*))))
	(make-rows parent (cdr data-list)))))


#|
Code citation: error handling with handler-case in #'set-path function
referenced at:
https://lispcookbook.github.io/cl-cookbook/error_handling.html.
|#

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
		    (do-msg (format nil "~a is not a valid path name.

Retaining path: ~a" entry *records-dir*))
		    (destroy win))))))
       (unless (eq error-flag 'F)
	 (progn
	   (setf *records-dir* (truename proposed-path))
	   (do-msg (format nil "Path set to ~a" *records-dir*))
	   (destroy win)))))))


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
						  (destroy win)))))
    ;; Set initial text value of path-entry
    (setf (text path-entry) *records-dir*)
    (grid info-button 0 0 :sticky "e" :padx 5 :pady 5)
    (grid entry-frame 1 0 :sticky "w" :padx 5 :pady 5)
    (grid button-frame 2 0 :sticky "e" :padx 5 :pady 5)
    (pack confirm-button :side :left :padx 5)
    (pack cancel-button :side :left :padx 5)
    (pack path-label :side :left :padx 5)
    (pack path-entry :side :left :padx 5)
    (pack path-lf :padx 10 :pady 10)))


;;; do-clear : id-content (unique id), list of entries -> Does not return.
;;; id-content is passed because it's handled different from other rows.
;;; Empties every entry in the log, then gives id-content a new ID.
;;; entry log format: (assoc key, entry alternating)
(defun do-clear (id-content &optional (log *entry-log*))
  (cond
    ((null log)
     (setf (text id-content) (generate-id)))
    (T
     (setf (text (cadr log)) "")
     (do-clear id-content (cddr log)))))


;;; clear-gui : id-content (unique id code) -> Does not return.
;;; id-content is passed because it is handled seperately from rest.
;;; Clears entries in *entry-log* and seperately resets id-content.
;;; Triggers a warning to protect against accidental deletion of
;;; entries.
(defun clear-gui (id-content)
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
						   (do-clear id-content)
						   (destroy win)))))
    (grid clear-message 0 0 :sticky "e" :padx 5 :pady 5)
    (grid button-frame 1 0 :sticky "e" :padx 5 :pady 5)
    (pack cancel-button :side :left :padx 5)
    (pack confirm-button :side :left :padx 5)
    (pack clear-lf :padx 10 :pady 10)))


;;; build-struct : Uses globals *current-id* and *entry-log* -> does not return
;;; This function takes data from *current-id* and the entries in the associative
;;; list *entry-log*, creats a record struct, and stores it in *record-struct*.
(defun build-struct ()
  )


;;; add-record : Uses globals *current-id* and *entry-log* -> Does not return
;;; The function builds *record-struct* using the struct record from the GUI entries,
;;; accessing each by associative key. It then verifies the data and applies default
;;; behavior to empty entries. Any errors are collected in *error-list*. If errors
;;; are found, the user is shown the errors, and given the choice to edit the fields,
;;; or override and create the record with errors. If no errors are detected, a record
;;; is created directly. When a record is created, it is saved in a CSV file, entitled
;;; with the unique code stored in (text id-content) and saved at location *records-dir*.
(defun add-record ()
  ;; make the struct
  (build-struct id-content))

  ;; verify the struct

  ;; alert the user of errors and give them the choice to edit or override

  ;; if no errors, just add.

  

#|Code citation: For GUI construction, I referred to the LTK tutorials
and man pages at: https://www.peter-herth.de/ltk/ltkdoc/, along with the
TK man pages at: https://www.tcl-lang.org/man/tcl9.0.2/ and LTK the guide
at: https://en.wikibooks.org/wiki/Common_Lisp/External_libraries/Ltk.|#

;;; record-gui : collects book record data from user in a GUI interface.
;;; Includes buttons to edit file path, clear, and add record.
(defun record-gui ()
  (with-ltk ()
    (setf *entry-log* nil)
    (let* ((lf (make-instance 'labelframe :text "Add Record"))
	   ;; readme button
	   (readme-button (make-info-button lf *readme* "readme"))
	   ;; listing ID
	   (id-info (make-info-button lf (cadr *id-info*)))
	   (unique-id (generate-id)
		      
	   (id-label (make-instance 'label
				    :master lf
				    :text (car *id-info*)))
	   (id-content (make-instance 'label
				      :master lf
				      :text (generate-id)
				      :width 30))
	   (add-button (make-instance 'button
				      :master lf
				      :text "Add Record"
				      :command (lambda ()
						 (add-record id-content))))
	   (button-frame (make-instance 'frame :master lf))
	   (path-button (make-instance 'button
				       :master button-frame
				       :text "Edit Filepath"
				       :command (lambda ()
						  (edit-filepath))))
	   (clear-button (make-instance 'button
					:master button-frame
					:text "Clear"
					:command (lambda ()
						   (clear-gui id-content)))))
      ;; Additional rows are created by #'make-rows which extracts data from *row-info-list*
      (make-rows lf)
      (grid readme-button 0 2 :sticky "e" :padx 5 :pady 5)
      (grid id-info (caddr *id-info*) 0 :sticky "e" :padx 5 :pady 5)
      (grid id-label (caddr *id-info*) 1 :padx 5 :pady 5)
      (grid id-content (caddr *id-info*) 2 :padx 5 :pady 5)
      (grid add-button *last-row* 1 :sticky "e" :padx 5 :pady 5)
      (grid button-frame *last-row* 2 :sticky "w" :padx 5 :pady 5)
      (pack path-button :side :left :padx 5)
      (pack clear-button :side :left :padx 5)
      (pack lf :padx 10 :pady 10))))


;;; Sample GUI for testing and later deletion
(defun hello ()
  (setf *debug-tk* nil)
  (with-ltk ()
    (let ((b (make-instance
              'button
              :text "Hello World!"
              :command (lambda ()
                         (do-msg "Bye!" :title "Hello World!")
                         (setf *exit-mainloop* t)))))
      (pack b))))




#|
TODO:

Input verifications:

Check that required fields are filled.

Check that max chars are not exceeded.

Raise price if below minimum to $1.00.

Empty quantity becomes 1.

Enter book for blank product-type

Build ID generator
Build ID generator DB
Save pathname externally
Build CSV and save it
|#
