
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
