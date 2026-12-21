#|
Program name: services.lisp
Author: Christopher Vote
Description: All microservice calls for Product File Generator, in one place.
Each service has its own section below, with the function the rest of the
program calls.

Services:
Text Stats          port 8000    character counts for length checks
JSON to CSV         port 8001    builds the product file's csv text
Backup and Restore  port 8002    saves pending records between sessions
Date Time           port 8003    timestamps product file names
|#


;;;; Startup Code ========================================================

;;; Loads Quicklisp if it isn't already loaded (needed when compiling this file)
(unless (find-package "QL")
  (load (merge-pathnames "quicklisp/setup.lisp" (user-homedir-pathname))))

;;; Loads libraries, which the package below uses
(eval-when (:compile-toplevel :load-toplevel :execute)
  (ql:quickload '("ltk" "parse-float" "dexador" "com.inuoe.jzon")))

;;; Creates this program's package
(defpackage :product-file-generator
  (:use :common-lisp :ltk))

;;; Everything below belongs to this package
(in-package :product-file-generator)


;;;; Endpoints ===========================================================

(defparameter *text-stats-url* "http://localhost:8000/text_stats")
(defparameter *csv-service-url* "http://localhost:8001/convert")
(defparameter *backup-url* "http://localhost:8002/backup/pending-records")
(defparameter *restore-url* "http://localhost:8002/restore/pending-records")
(defparameter *datetime-url* "http://localhost:8003/datetime")


;;;; HTTP Helpers ========================================================

;;; post-json : url, lisp data -> parsed JSON response (hash table)
;;; Signals an error if the service is down or returns an error status.
(defun post-json (url data)
  (com.inuoe.jzon:parse
   (dex:post url
	     :content (com.inuoe.jzon:stringify data)
	     :headers '(("Content-Type" . "application/json")))))


;;; get-json : url -> parsed JSON response (hash table)
;;; Signals an error if the service is down or returns an error status.
(defun get-json (url)
  (com.inuoe.jzon:parse (dex:get url)))


;;;; Records <-> JSON ====================================================

;;; record->object : record -> hash table
;;; Pairs each header with its value, for encoding a JSON object.
(defun record->object (rec)
  (let ((obj (make-hash-table :test #'equal)))
    (mapc (lambda (header value)
	    (setf (gethash header obj) value))
	  *record-headers* (record-values rec))
    obj))


;;; object->record : hash table -> record
;;; Rebuilds a record from a JSON object restored from the backup service.
(defun object->record (obj)
  (flet ((field (i) (gethash (nth i *record-headers*) obj "")))
    (make-record
     :listing-id (field 0) :title (field 1) :author (field 2)
     :illustrator (field 3) :price (field 4) :quantity (field 5)
     :product-type (field 6) :description (field 7) :binding (field 8)
     :condition (field 9) :publisher (field 10) :place (field 11)
     :year (field 12) :isbn (field 13) :catalog1 (field 14)
     :catalog2 (field 15) :catalog3 (field 16) :keywords (field 17)
     :jacket (field 18) :edition (field 19) :printing (field 20)
     :signed (field 21) :volume (field 22) :size (field 23)
     :img (field 24) :weight (field 25) :weight-unit (field 26)
     :shipping-id (field 27) :language (field 28))))


;;; records->json-array : list of records -> vector of hash tables
;;; A vector, because jzon writes an empty list as false but an empty
;;; vector as [].
(defun records->json-array (records)
  (coerce (mapcar #'record->object records) 'vector))


;;;; Service 1: Text Stats ===============================================

;;; char-count : string -> integer
;;; Gets the character count from the text stats service, falling back
;;; to a local count if the service is unavailable.
(defun char-count (s)
  (let ((request (make-hash-table :test #'equal)))
    (setf (gethash "text" request) s)
    (or (ignore-errors
	 (gethash "characters" (post-json *text-stats-url* request)))
	(length s))))


;;;; Service 2: JSON to CSV===============================================

;;; records->csv-text : list of records -> string
;;; Sends records to the CSV service and returns the CSV text. The header
;;; row comes from the JSON keys. Signals an error if the service fails.
(defun records->csv-text (records)
  (gethash "csv" (post-json *csv-service-url* (records->json-array records))))


;;;; Service 3: Backup and Restore =======================================

;;; backup-pending : -> does not return.
;;; sends pending records to the backup service. Failure is ignored so
;;; adding records still works if the service is down.
(defun backup-pending ()
  (ignore-errors
   (post-json *backup-url* (records->json-array *record-list*))))


;;; restore-pending : -> Does not return.
;;; Loads pending records from the backup service, if a backup exists.
;;; The service returns {"status": "success", "data": [...]}.
(defun restore-pending ()
  (let ((response (ignore-errors (get-json *restore-url*))))
    (when response
      (setf *record-list*
	    (mapcar #'object->record
		    (coerce (gethash "data" response) 'list))))))


;;;; Service 4: Date Time ======== =======================================


;;; get-stamp : -> string
;;; ISO timestamp from the datetime service, safe for file names (colons
;;; replaced with dashes). Falls back to the local clock.
;;; e.g. 2026-11-29T04-51-00+08-00
(defun get-stamp ()
  (substitute #\- #\:
	      (or (ignore-errors  (gethash "iso" (get-json *datetime-url*)))
		  (local-stamp))))
