(ql:quickload '("cl-csv"))

(defparameter *my-dir* (uiop:getcwd))

;;; Check if *my-dir* directory exists or try to create it if not.
(ensure-directories-exist *my-dir*)

(defparameter *my-headers*
  (list "Grain (lbs)" "Cows (head)" "Sheep (head)" "Hay (bails)"))

(defparameter *todays-counts*
  (list 25 12 20 33))

(defparameter *todays-date* "2026.10.2")

(defparameter *my-lol*
  (list *my-headers* *todays-counts*))

(defun my-filename ()
  (merge-pathnames (concatenate 'string *todays-date* ".csv")
   *my-dir*))

(defun make-file (lol pathname)
  (cl-csv:write-csv lol :stream pathname))
