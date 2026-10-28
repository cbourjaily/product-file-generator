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
  (load (merge-pathnames "info.lisp"
			 (or *compile-file-truename* *load-truename*))))

;;; Folder where CSV records are saved (created if missing)
(defparameter *records-dir*
  (merge-pathnames "records/" (user-homedir-pathname)))

(ensure-directories-exist *records-dir*)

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
;;; Creates a button that pops up info text. Default behavior creates a
;;; button labeled "?".
(defun make-info-button (parent info &optional (label "?"))
  (make-instance 'button
		 :master parent
		 :text label
		 :command (lambda ()
			    (do-msg info))))

;;; make-row : master widget, info string, row number, label string -> GUI row
;;; Takes a reference to a master container, text description of expected input,
;;; designated row, and label text. Creates a GUI row.

(defun make-row (parent label-text info row)
  (let ((info-button (make-info-button parent info))
	(label (make-instance 'label
			      :master parent
			      :text label-text))
	(entry (make-instance 'entry
			      :master parent
			      :width 30)))
    (grid info-button row 0 :sticky "e" :padx 5 :pady 5)
    (grid label row 1 :padx 5 :pady 5)
    (grid entry row 2 :padx 5 :pady 5)
    entry))


;;; record-gui : collects book record data from user
(defun record-gui ()
  (with-ltk ()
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
	   (author-entry (apply #'make-row lf *author-info*)))
      (grid readme-button 0 2 :sticky "e" :padx 5 :pady 5)
      (grid id-info (caddr *id-info*) 0 :sticky "e" :padx 5 :pady 5)
      (grid id-label (caddr *id-info*) 1 :padx 5 :pady 5)
      (grid id-content (caddr *id-info*) 2 :padx 5 :pady 5)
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
Input verifications:

Check that required fields are filled.

Check that max chars are not exceeded.

Raise price if below minimum to $1.00.

Empty quantity becomes 1.

Enter book for blank product-type
|#
