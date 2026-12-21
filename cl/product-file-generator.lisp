#|Program name: product-file-generator.lisp
Author: Christopher Vote
Description: A GUI that creates product files from book records.|#


;;;; Startup Code ========================================================

;;; To allow file to run as a script from the terminal
(unless (find-package "QL")
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))

;;; Loads libraries used across the program
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload '("ltk" "parse-float" "dexador" "com.inuoe.jzon")))
    
;;; Same package as the rest of the program (must match the other files)
(defpackage :product-file-generator
  (:use :common-lisp :ltk))

(in-package :product-file-generator)

;;; Loads record-generator.lisp (which in turn loads data.lisp)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (load (merge-pathnames "record-generator.lisp"
                         (or *compile-file-truename* *load-truename*))))


;;;;----------------------------------------------------------------------
;;;; Program code
;;;;----------------------------------------------------------------------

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


;;; local-stamp : -> string
;;; Timestamp from the system clock, used if the datetime service is down.
(defun local-stamp ()
  (multiple-value-bind (sec min hour day month year) (get-decoded-time)
    (format nil "~4d-~2,'0d-~2,'0dT~2,'0d-~2,'0d-~2,'0d"
            year month day hour min sec)))


;;; product-filename : -> pathname
;;; Timestamped name for a product file, using the datetime service.
;;; e.g. product-file-2026-11-29T04-51-00+08-00.csv
(defun product-filename ()
  (merge-pathnames (format nil "product-file-~a.csv" (get-stamp))
                   *records-dir*))


;;; generate-product-file : -> Does not return.
;;; Sends pending records to the CSV service, writes the returned CSV
;;; to a timestamped file, then clears the pending list.
(defun generate-product-file ()
  (if (null *record-list*)
      (do-msg "No records to generate. Add some records first.")
      (handler-case
          (let* ((csv-text (records->csv-text (reverse *record-list*)))
                 (filename (product-filename))
                 (count (length *record-list*)))
            (ensure-directories-exist filename)
            (with-open-file (out filename
                                 :direction :output
                                 :if-exists :supersede)
              (write-string csv-text out))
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
