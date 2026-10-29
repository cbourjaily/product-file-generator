#|
Program name: record-generator.lisp
Author: Christopher Vote
Description: A GUI that creates a book records from data input by a user in text fields
and produces a CSV file for each record.
|#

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

;;; Folder where CSV records are saved (created if missing)
(defparameter *records-dir*
  (merge-pathnames "records/" (user-homedir-pathname)))

;;; Check if directory exists or try to create
(ensure-directories-exist *records-dir*)

;;; entry-log : list of all entries standard entries in record-gui, useful for clear.
(defvar *entry-log* nil)

;;; *last-row* : constant for the final row of record-gui.
(defvar *last-row* 29)

;;; Struct to hold product record data
(defstruct record
  listing-id                   ; 40 (max chars); auto-generated Listing ID; required
  title                        ; 750; required
  author                       ; 750
  illustrator                  ; 255
  price                        ; 10; required
  quantity                     ; 999 items
  product-type                 ; 30
  description                  ; 4000; required
  binding-text                 ; 40; required or "No binding" (for non-book)
  book-condition               ; 30; required
  publisher-name               ; 750
  place-published              ; 80
  year-published               ; 4 figures
  isbn                         ; 13
  seller-catalog1              ; 350
  seller-catalog2              ; 350
  seller-catalog3              ; 350
  key-words                    ; 2000
  jacket-condition             ; 30
  edition-text                 ; 50
  printing-text                ; 20
  signed-text                  ; 50
  volume                       ; 50
  size
  img-url                      ; 2000
  weight
  weight-unit
  shipping-template-id
  language                     ; IS0 639-3 code
  )

;;; TEMP VARIABLE
(defvar *current-id* 0)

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
;;; and returns the entry field.
(defun make-row (parent label-text info row)
  (let ((info-button (make-info-button parent info))
	(label (make-instance 'label
			      :master parent
			      :text label-text))
	(entry (make-instance 'entry
			      :master parent
			      :width 30)))
    (grid info-button row 0 :sticky "e" :padx 5 :pady 5)
    (grid label row 1 :sticky "w" :padx 5 :pady 5)
    (grid entry row 2 :padx 5 :pady 5)
    ;; log and return entry
    (progn
      (setf *entry-log* (cons entry *entry-log*))
      entry)))


#|Code citation: error handling with handler-case in the following set-path
function referenced at:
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


;;; do-clear : id-content, entry list -> Does not return.
;;; Empties every entry in the log, then gives id-content a new ID.
(defun do-clear (id-content &optional (log *entry-log*))
  (cond
    ((null log)
     (setf (text id-content) (generate-id)))
    (T
     (setf (text (car log)) "")
     (do-clear id-content (cdr log)))))

;;; clear-gui : id-content -> Does not return.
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

;;; add-record : add a record
(defun add-record (frame)
  (if frame
      (do-msg (format nil "~a" (text (cadr *entry-log*))))))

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
	   (id-label (make-instance 'label
				    :master lf
				    :text (car *id-info*)))
	   (id-content (make-instance 'label
				      :master lf
				      :text (generate-id)
				      :width 30))
	   ;; Additional rows; data list format: (car holds title, cadr holds info, caddr holds row)
	   (title-entry (apply #'make-row lf *title-info*))
	   (author-entry (apply #'make-row lf *author-info*))
	   (illustrator-entry (apply #'make-row lf *illustrator-info*))
	   (price-entry (apply #'make-row lf *price-info*))
	   (quantity-entry (apply #'make-row lf *quantity-info*))
	   (product-type-entry (apply #'make-row lf *product-type-info*))
	   (description-entry (apply #'make-row lf *description-info*))
	   (binding-entry (apply #'make-row lf *binding-info*))
	   (condition-entry (apply #'make-row lf *condition-info*))
	   (publisher-entry (apply #'make-row lf *publisher-info*))
	   (place-entry (apply #'make-row lf *place-info*))
	   (year-entry (apply #'make-row lf *year-info*))
	   (isbn-entry (apply #'make-row lf *isbn-info*))
	   (catalog1-entry (apply #'make-row lf *catalog1-info*))
	   (catalog2-entry (apply #'make-row lf *catalog2-info*))
	   (catalog3-entry (apply #'make-row lf *catalog3-info*))
	   (keywords-entry (apply #'make-row lf *keywords-info*))
	   (jacket-entry (apply #'make-row lf *jacket-info*))
	   (edition-entry (apply #'make-row lf *edition-info*))
	   (printing-entry (apply #'make-row lf *printing-info*))
	   (signed-entry (apply #'make-row lf *signed-info*))
	   (volume-entry (apply #'make-row lf *volume-info*))
	   (img-entry (apply #'make-row lf *img-info*))
	   (weight-entry (apply #'make-row lf *weight-info*))
	   (weight-unit-entry (apply #'make-row lf *weight-unit-info*))
	   (shipping-entry (apply #'make-row lf *shipping-info*))
	   (language-entry (apply #'make-row lf *language-info*))
	   ;; last row buttons
	   (add-button (make-instance 'button
				       :master lf
				       :text "Add Record"
				       :command (lambda ()
						  (add-record lf))))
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
      (grid readme-button 0 2 :sticky "e" :padx 5 :pady 5)
      (grid id-info (caddr *id-info*) 0 :sticky "e" :padx 5 :pady 5)
      (grid id-label (caddr *id-info*) 1 :padx 5 :pady 5)
      (grid id-content (caddr *id-info*) 2 :padx 5 :pady 5)
      (grid add-button *last-row* 1 :sticky "e" :padx 5 :pady 5)
      (grid button-frame *last-row* 2 :sticky "w" :padx 5 :pady 5)
      (pack path-button :side :left :padx 5)
      (pack clear-button :side :left :padx 5)
      (pack lf :padx 10 :pady 10))))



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
