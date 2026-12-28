#|Program name: product-file-generator.lisp
Author: Christopher Vote
Description: A GUI that creates product files from book records.|#


;;;; Startup Code ========================================================

;;; To allow file to run as a script from the terminal
(unless (find-package "QL")
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))

;;; Loads libraries used across the program
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload '("ltk" "parse-float" "cl-csv")))

;;; Same package as the rest of the program (must match the other files)
(defpackage :product-file-generator
  (:use :common-lisp :ltk))

(in-package :product-file-generator)

;;; Loads record-generator.lisp (which in turn loads data.lisp)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "record-generator.lisp"
                         (or *compile-file-truename* *load-truename*))))


;;;; Functions ===========================================================

;;; confirm-exit : -> Does not return.
;;; Asks the user to confirm before quitting the application.
(defun confirm-exit ()
  (let* ((win (make-instance 'toplevel))
	 (exit-lf (make-instance 'labelframe
				 :master win
				 :text "Exit"))
	 (exit-message (make-instance 'message
				      :master exit-lf
				      :text "Are you sure you want to exit?"))
	 (button-frame (make-instance 'frame :master exit-lf))
	 (exit-button (make-instance 'button
				     :master button-frame
				     :text "Exit"
				     :command (lambda ()
						(setf *exit-mainloop* t))))
	 (cancel-button (make-instance 'button
				       :master button-frame
				       :text "Cancel"
				       :command (lambda ()
						  (destroy win)))))
    (grid exit-message 0 0 :padx 5 :pady 5)
    (grid button-frame 1 0 :sticky "e" :padx 5 :pady 5)
    (pack exit-button :side :left :padx 5)
    (pack cancel-button :side :left :padx 5)
    (pack exit-lf :padx 10 :pady 10)))


;;; product-filename : -> pathname
;;; Timestamped name, e.g. product-file-20261129-030512.csv
(defun product-filename ()
  (multiple-value-bind (sec min hour day month year) (get-decoded-time)
    (merge-pathnames
     (format nil "product-file-~4d~2,'0d~2,'0d-~2,'0d~2,'0d~2,'0d.csv"
             year month day hour min sec)
     *records-dir*)))

;;; generate-product-file : -> Does not return.
;;; Writes all pending records to a timestamped CSV file, with the
;;; AbeBooks headers as the first row, then clears the pending list.
(defun generate-product-file ()
  (if (null *record-list*)
      (do-msg "No records to generate. Add some records first.")
      (handler-case
          (let ((filename (product-filename))
                (count (length *record-list*)))
            (ensure-directories-exist filename)
            ;; Uses cl-csv library to build the CSV file.
            (cl-csv:write-csv (cons *record-headers*
                                    (mapcar #'record-values
                                            (reverse *record-list*)))
                              :stream filename)
            (setf *record-list* nil)
            (backup-pending)
            (do-msg (format nil "Product file with ~a record(s) saved at:~%~a"
                            count filename)))
        (error (e)
          (do-msg (format nil "Could not generate product file:~%~a" e))))))


;;; product-file-gui : main menu of the program. Opens the record form,
;;; edits the output path, generates product files, and exits.
(defun product-file-gui ()
  (with-ltk ()
    ;; Bring back any records added before the last exit
    (restore-pending)
    (let* ((lf (make-instance 'labelframe
			      :text "Product File Generator"))
	   ;; readme button
	   (readme-button (make-info-button lf *readme* "readme"))
	   (add-button (make-instance 'button
				      :master lf
				      :text "Add Records"
				      :command (lambda ()
						 (record-gui))))
	   (path-button (make-instance 'button
				       :master lf
				       :text "Edit File Path"
				       :command (lambda ()
						  (edit-filepath))))
	   (generate-button (make-instance 'button
					   :master lf
					   :text "Generate Product File"
					   :command (lambda ()
						      (generate-product-file))))
	   (exit-button (make-instance 'button
				       :master lf
				       :text "Exit"
				       :command (lambda ()
						  (confirm-exit)))))
      (pack readme-button :anchor "e" :padx 5 :pady 10)
      (pack add-button :fill :x :padx 5 :pady 5)
      (pack path-button :fill :x :padx 5 :pady 5)
      (pack generate-button :fill :x :padx 5 :pady 5)
      (pack exit-button :fill :x :padx 5 :pady 5)
      (pack lf :padx 10 :pady 10)
      ;; Let the user know if pending records were restored
      (when *record-list*
	(do-msg (format nil "Restored ~a pending record(s)."
			(length *record-list*)))))))

(product-file-gui)
