#|
Program name: data.lisp
Author: Christopher Vote
Description: Includes supplementary user information for
user input fields in record-gui.
|#


;;;; Startup Code ========================================================

;;; Loads Quicklisp if it isn't already (needed when compiling this file
;;; on its own)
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


;;; Link to the info page on data structure requirements at Abe Books.
(defparameter *abe-link* "https://support.abebooks.com/selling/s/article/required-data-structure?language=en_US")


;;;;----------------------------------------------------------------------
;;;; Program code
;;;;----------------------------------------------------------------------

;;;; Global Variables ====================================================

;;; *record-list* : A list of records from which to generate product file.
(defparameter *record-list* nil)

;;; *current-id* : The unique ID for the current record.
(defparameter *current-id* "")

;;; *id-label* : the label widget displaying the current listing ID
(defparameter *id-label* nil)

;;; *error-report* : formatted string reporting errors discovered during
;;; *product-struct* verification.
(defparameter *error-report* "")

;;; *entry-log* : list of all standard entries in record-gui.
(defparameter *entry-log* nil)

;;; *record-struct* : Holds listing ID and all user input
(defparameter *record-struct* nil)


;;;; Structs =============================================================

;;; Struct to hold product record data
(defstruct record
  listing-id         ; 40 (max chars); auto-generated Listing ID; required
  title              ; 750; required
  author             ; 750
  illustrator        ; 255
  price              ; 10; required
  quantity           ; 999 items
  product-type       ; 30
  description        ; 4000; required
  binding            ; 40; required or "No binding" (for non-book)
  condition          ; 30; required
  publisher          ; 750
  place              ; 80
  year               ; 4 figures
  isbn               ; 13
  catalog1           ; 350
  catalog2           ; 350
  catalog3           ; 350
  keywords           ; 2000
  jacket             ; 30
  edition            ; 50
  printing           ; 20
  signed             ; 50
  volume             ; 50
  size
  img                ; 2000
  weight
  weight-unit
  shipping-id
  language)           ; IS0 639-3 code


;;; sentry : key -> associative value in *entry-log*
;;; macro for making struct entries.
;;; Example of resulting form: (text (getf *entry-log* :title))
(defmacro sentry (key)
  `(text (getf *entry-log* ,key)))


;;; build-struct : Uses globals *current-id* and *entry-log* -> does not return
;;; This function takes data from *current-id* and the entries in the associative
;;; list *entry-log*, creats a record struct, and stores it in *record-struct*.
;;; Access example: (record-title *record-struct*)
(defun build-struct ()
  (setf *record-struct*
	(make-record
	 :listing-id *current-id*
	 :title (sentry :title)
	 :author (sentry :author)
	 :illustrator (sentry :illustrator)
	 :price (sentry :price)
	 :quantity (sentry :quantity)
	 :product-type (sentry :product-type)
	 :description (sentry :description)
	 :binding (sentry :binding)
	 :condition (sentry :condition)
	 :publisher (sentry :publisher)
	 :place (sentry :place)
	 :year (sentry :year)
	 :isbn (sentry :isbn)
	 :catalog1 (sentry :catalog1)
	 :catalog2 (sentry :catalog2)
	 :catalog3 (sentry :catalog3)
	 :keywords (sentry :keywords)
	 :jacket (sentry :jacket)
	 :edition (sentry :edition)
	 :printing (sentry :printing)
	 :signed (sentry :signed)
	 :volume (sentry :volume)
	 :size (sentry :size)
	 :img (sentry :img)
	 :weight (sentry :weight)
	 :weight-unit (sentry :weight-unit)
	 :shipping-id (sentry :shipping-id)
	 :language (string-upcase (sentry :language)))))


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


;;;; Strings =============================================================

;;; Citation format for Abe Books info page.
(defparameter *source*
  (format nil
	  "(Source: ~a)" *abe-link*))


;;; Readme : Text entry for general app info.
(defparameter *readme*
  (format nil
	  "Product File Generator creates eCommerce product files from book records, entered through an interactive graphical user interface.

Add Records opens a form for entering one record at a time. Required fields are indicated with a \"(Required)\" label. Each field has an information button, labeled \"?\", which provides field-specific information, including character limits, format suggestions, and the default behavior of an empty field (where applicable).

When a record is added, it is checked for missing required fields, excess lengths, and invalid prices, years, and quantities. If problems are found, you may edit the entries or override the alerts. Each added record is placed on a pending list, which is backed up automatically and restored the next time the program starts.

Generate Product File collates all pending records into a single CSV product file, saved at the designated location, and then clears the pending list.

Edit File Path changes where product files are saved.

The current version utilizes the Abe Books specifications for product files.

Information on the Abe Books specification may be obtained from the following link:

~a" *abe-link*))


;;; edit-usage : Info button explaining the usage and functionality
;;; of edit-filepath frame.
(defparameter *edit-usage*
  (format nil
	  "Use the input field to change the filepath for the output file.

Absolute filepaths are recommended.

The program will attempt to resolve filepaths which are other than valid absolute filepaths, relative to the current directory.

If a directory does not exist, the program will attempt to create a directory at the specified location.

If this fails (which is most likely due to an invalid filepath), an alert is given."))


;;; clear-message : Text displayed in the clear popup frame to warn
;;; user that all GUI text entries will be reset if they proceed.
(defparameter *clear-text*
  (format nil "Warning:
This will clear the contents of all text entries.

Do you wish to proceed?"))

;;; Below are row information variables, in list format.
;;; Hold the following data:
;;; car: Title
;;; cadr: info
;;; caddr: row number

(defparameter *id-info*
  (list
   "Listing ID:"
   (format nil
	   "A unique identifier for each record. This code is autogenerated.")
   1))

;;; The following include an additional associative key, hence:
;;; car: Title
;;; cadr: info
;;; caddr: row number
;;; cadddr: associate key


(defparameter *title-info*
  (list
   "Title (Required):"  
   (format nil
	   "(Required)
Max 750 characters.

\"Title and subtitle.\"

~a" *source*)
   2 :title))


(defparameter *author-info*
  (list
   "Author:"
   (format nil    
	   "Max 750 characters.

\"Name of the author, artist, composer, etc.\"

\"Recommended format: Surname, First Name.\"

~a" *source*)
   3 :author))


(defparameter *illustrator-info*
  (list
   "Illustrator:"
   (format nil
	   "Max 255 characters.

\"Name of the illustrator.\"

\"Recommended format: Surname, First Name.\"

~a" *source*)
   4 :illustrator))


(defparameter *price-info*
  (list
   "Price (Required):"
   (format nil
	   "(Required)
Max 10 characters.

Price as a numeric value.

\"Enter the price in numeric format (without text or currency symbols). The minimum required price is US $1.00 or equivalent in other currencies. Any price below this minimum will be automatically updated.\"

~a" *source*)
   5 :price))


(defparameter *quantity-info*
  (list
   "Quantity:"
   (format nil
	   "Max 999 items.

Number of available items.

\"An empty field will be interpreted as a field with the quantity of 1.\"

~a" *source*)
   6 :quantity))


(defparameter *product-type-info*
  (list
   "Product Type:"
   (format nil
	   "Max 30 characters.

\"This field allows you to assign a listing to one of eight available product type search refinements. Any item without a designated product type will be listed under the default product type of 'book'. You can only assign each listing to a single product type and you must use one of the following keywords:\"

\"Books: Book, Buch, Libro, Livre, Libro.
Maps: Map, Karte, Mapa, Carte, Mappa.
Manuscripts & Paper Collectibles: Manuscript, Manuskript, Munuscrito, Manuscrit, Manoscritto.
Comics: Comic, Cómic, Bande dessinée, Fumetto.
Magazines & Periodicals: Magazine/Periodical, Zeitschrift/Periodikum, Revista / Publicación, Magazine / Périodique, Rivista/periodico.
Art, Prints & Posters: Fine Art Print, Druckgrafik, Grabado, Gravure, Opera d’arte stampata.
Sheet Music: Sheet Music, Noten, Partitura, Partition de musique, Spartito.
Photographs: Photo, Foto, Fotografía, Fotografia.\"

~a" *source*)
   7 :product-type))


(defparameter *description-info*
  (list
   "Description (Required):"
   (format nil
	   "(Required)

Max 4000 characters.

\"Include any information that could not be entered into other fields. (i.e. condition notes, provenance, binding, etc.) Information must be related to the specific item being listed.\"

~a" *source*)
   8 :description))


(defparameter *binding-info*
  (list
   "Binding Text (Required):"
   (format nil
	   "(Required)

Max 30 characters.

\"Binding of the item; Use 'No binding' for Non-Book items.\"

\"Terms to use: Hardcover/Hardback, Softcover/Paperback, No binding.\"

~a" *source*)
   9 :binding))


(defparameter *condition-info*
  (list
   "Book Condition (Required):"
   (format nil
	   "(Required)

Max 30 characters.

\"Condition of the item.\"

\"Terms to use: New, As New, Fine, Near Fine, Very Good, Good, Fair, Poor.\"

~a" *source*)
   10 :condition))


(defparameter *publisher-info*
  (list
   "Publisher Name:"
   (format nil
	   "Max 750 characters.

Name of publisher.

~a" *source*)
   11 :publisher))


(defparameter *place-info*
  (list
   "Place Published:"
   (format nil
	   "Max 80 characters.

\"Place where the item was published.\"

~a" *source*)
   12 :place))


(defparameter *year-info*
  (list
   "Year Published:"
   (format nil
	   "4 digits.

\"Year of publication or creation date.\"

\"This field should only contain the year in a 4 digit format (eg. 1989). Any other date format should be added to the description field.\"

~a" *source*)
   13 :year))


(defparameter *isbn-info*
  (list
   "ISBN:"
   (format nil
	   "Max 13 characters.

\"10 or 13 digit ISBN, without spaces or hyphens.\"

~a" *source*)
   14 :isbn))


(defparameter *catalog1-info*
  (list
   "Seller Catalog 1:"
   (format nil
	   "Max 350 characters.

\"Name of the catalog to which the item belongs.

Each listing may be associated with up to 3 catalogs and each catalog should be entered in its own unique field. The catalogs are visible on the bookseller Storefront and are mandatory for a listing to be considered for Collections.\"

~a" *source*)
   15 :catalog1))


(defparameter *catalog2-info*
  (list
   "Seller Catalog 2:"
   (format nil
	   "Max 350 characters.

\"Name of the catalog to which the item belongs.

Each listing may be associated with up to 3 catalogs and each catalog should be entered in its own unique field. The catalogs are visible on the bookseller Storefront and are mandatory for a listing to be considered for Collections.\"

~a" *source*)
   16 :catalog2))


(defparameter *catalog3-info*
  (list
   "Seller Catalog 3:"
   (format nil
	   "Max 350 characters.

\"Name of the catalog to which the item belongs.

Each listing may be associated with up to 3 catalogs and each catalog should be entered in its own unique field. The catalogs are visible on the bookseller Storefront and are mandatory for a listing to be considered for Collections.\"

~a" *source*)
   17 :catalog3))


(defparameter *keywords-info*
  (list
   "Keywords:"
   (format nil
	   "Max 2000 characters.

\"Keywords to help buyers to find the item.\"

\"Try to use words that are not already included in any of the other fields but which buyers may be using to search for the item.\"

~a" *source*)
   18 :keywords))


(defparameter *jacket-info*
  (list
   "Jacket Condition:"
   (format nil
	   "Max 30 characters.

\"Condition of the dustjacket. (Relevant for books only, leave empty for items without jacket).\"

\"Terms to use: New, As New, Fine, Near Fine, Very Good, Good, Fair, Poor.\"

~a" *source*)
   19 :jacket))


(defparameter *edition-info*
  (list
   "Edition:"
   (format nil
	   "Max 50 characters.

\"First edition, second edition, etc.\"

\"Terms to use: First Edition, 2nd Edition, 3rd Edition, 4th Edition, 5th or later printing.\"

~a" *source*)
   20 :edition))


(defparameter *printing-info*
  (list
   "Printing:"
   (format nil
	   "Max 20 characters.

\"Printing of the item.\"

\"Terms to use: 1st printing, 2nd printing, 3rd printing, 4th printing, 5th or later printing.\"

~a" *source*)
   21 :printing))


(defparameter *signed-info*
  (list
   "Signed:"
   (format nil
	   "Max 50 characters.

\"Signed book, inscription.\"

\"Terms to use: signed by author or artist, signed by authors or artists, signed and inscribed by author or artist, inscribed by author or artist, signed by illustrator, inscribed by illustrator.\"

~a" *source*)
   22 :signed))


(defparameter *volume-info*
  (list
   "Volume:"
   (format nil
	   "Max 50 characters.

\"The volume of the book, if applicable.\"

~a" *source*)
   23 :volume))

(defparameter *size*
  (list
   "Size:"
   (format nil
	   "\"The size of the book.\"

~a" *source*)
   24 :size))

(defparameter *img-info*
  (list
   "Image URL:"
   (format nil
	   "Max 2000 characters.

Image URL.

\"To include multiple image URLs for a single listing, you can add them into the imgurl field separated by a space character. There is a maximum limit of 20 images.

For example:

\"image1.jpg image2.jpg\".

If you attempt to upload more than 20 URLs, only the first 20 will be recognized and any additional URLs will be ignored. This will not break the file upload process.\"

~a" *source*)
   25 :img))


(defparameter *weight-info*
  (list
   "Weight:"
   (format nil
	   "\"Weight of the item (numerical value).\"

\"Both weight and weight unit should be included if you intend to use the weight-based shipping rates.\"

~a" *source*)
   26 :weight))


(defparameter *weight-unit-info*
  (list
   "Weight Unit:"
  (format nil
	  "\"Unit of measurement of item weight (accepted values include GRAMS, OUNCES, KILOGRAMS, POUNDS). This field is case-sensitive.\"

\"Both weight and weight unit should be included if you intend to use the weight-based shipping rates.\"

~a" *source*)
  27 :weight-unit))


(defparameter *shipping-info*
  (list
   "Shipping Template ID:"
  (format nil
	  "\"The Shipping Template ID you want to associate with the listing (alphanumeric value). All shipping templates will follow the format ST-XXXXX.\"

\"To associate your item with a custom shipping template, include the custom shipping template ID in line with your listing. All items that don't include a shipping template ID will be associated with your default shipping template.\"

~a" *source*)
  28 :shipping-id))


(defparameter *language-info*
  (list
   "Language:"
  (format nil
	  "Language.

\"Add the ISO3 code for language in line with the associated listing.\"

Refer to the following URL for the list of ISO3 codes:

https://www.abebooks.com/docs/iso3languagereturn

~a" *source*)
  29 :language))


;;; Rows following *id-info* (which is handled uniquely), in order in a single list.
(defparameter *row-info-list*
  (list
   *title-info*
   *author-info*
   *illustrator-info*
   *price-info*
   *quantity-info*
   *product-type-info*
   *description-info*
   *binding-info*
   *condition-info*
   *publisher-info*
   *place-info*
   *year-info*
   *isbn-info*
   *catalog1-info*
   *catalog2-info*
   *catalog3-info*
   *keywords-info*
   *jacket-info*
   *edition-info*
   *printing-info*
   *signed-info*
   *volume-info*
   *size*
   *img-info*
   *weight-info*
   *weight-unit-info*
   *shipping-info*
   *language-info*))

;;; max lengths for fields
(defparameter *title-len* 750)
(defparameter *author-len* 750)
(defparameter *illustrator-len* 255)
(defparameter *price-len* 10)
(defparameter *quantity-len* 999)
(defparameter *product-type-len* 30)
(defparameter *description-len* 4000)
(defparameter *binding-len* 40)
(defparameter *condition-len* 30)
(defparameter *publisher-len* 750)
(defparameter *place-len* 80)
(defparameter *year-len* 4)
(defparameter *isbn-len* 13)
(defparameter *catalog1-len* 350)
(defparameter *catalog2-len* 350)
(defparameter *catalog3-len* 350)
(defparameter *keywords-len* 2000)
(defparameter *jacket-len* 30)
(defparameter *edition-len* 50)
(defparameter *printing-len* 20)
(defparameter *signed-len* 50)
(defparameter *volume-len* 50)
(defparameter *img-len* 2000)
(defparameter *language-len* 3)


;;; List of lists storing parameters needed to check lengths of
;;; all applicable fields.
;;; Form: (accessor length title)
(defparameter *length-list*
  (list
   (list #'record-language *language-len* "Language")
   (list #'record-img *img-len* "Image URL")
   (list #'record-volume *volume-len* "Volume")
   (list #'record-signed *signed-len* "Signed")
   (list #'record-printing *printing-len* "Printing")
   (list #'record-edition *edition-len* "Edition")
   (list #'record-jacket *jacket-len* "Jacket Condition")
   (list #'record-keywords *keywords-len* "Keywords")
   (list #'record-catalog3 *catalog3-len* "Seller Catalog 3")
   (list #'record-catalog2 *catalog2-len* "Seller Catalog 2")
   (list #'record-catalog1 *catalog1-len* "Seller Catalog 1")
   (list #'record-isbn *isbn-len* "ISBN")
   (list #'record-year *year-len* "Year Published")
   (list #'record-place *place-len* "Place Published")
   (list #'record-publisher *publisher-len* "Publisher Name")
   (list #'record-condition *condition-len* "Book Condition")
   (list #'record-binding *binding-len* "Binding Text")
   (list #'record-description *description-len* "Description")
   (list #'record-product-type *product-type-len* "Product Type")
   (list #'record-quantity *quantity-len* "Quantity")
   (list #'record-price *price-len* "Price")
   (list #'record-illustrator *illustrator-len* "Illustrator")
   (list #'record-author *author-len* "Author")
   (list #'record-title *title-len* "Title")))

;;; req-list : list of lists of accessor:title pairs for required
;;; entries.
(defparameter *req-list*
  (list
   (list #'record-condition "Condition")
   (list #'record-binding "Binding Text")
   (list #'record-description "Description")
   (list #'record-price "Price")
   (list #'record-title "Title")))

;;; *error-pref*
;;; Prefix string for *error-report*
(defparameter *error-pref*
  "Caution: The following discrepancies were detected in the input fields.")

;;; *one-req-pref*
;;; Prefix string for a single requirement error
(defparameter *one-req-pref*
  "Missing required entry:")

;;; *mult-req-pref*
;;; Prefix string for multiple requirement errors
(defparameter *mult-req-pref*
  "Missing required entries:")

;;; *one-len-pref*
;;; Prefix string for single length error
(defparameter *one-len-pref*
  "The following entry exceeds the maximum length:")

;;; *mult-len-pref*
;;; Prefix string for multiple length errors
(defparameter *mult-len-pref*
  "The following entries exceed the maximum length:")

;;; *price-pref*
;;; Prefix string for reporting price error.
(defparameter *price-pref*
  (format nil "~a~%~a"
	  "Invalid Price:"
	  "Price must be a positive number, i.e.: 10.25, 19"))

;;; *year-pref*
;;; Prefix string for reporting year error.
(defparameter *year-pref*
  (format nil "~a~%~a"
	  "Invalid year:"
	  "Year must be 4 digits (example: 1989)."))

;;; *quantity-pref*
;;; Prefix string for reporting quantity error.
(defparameter *quantity-pref*
  (format nil "~d~%~d" "Invalid quantity:"
	  "Quantity must be an integer in range (0-999), i.e. 21."))

;;; *error-suffix*
;;; Suffix string at the end of *error-report*
(defparameter *error-suffix*
  "You may choose to edit your inputs to correct these discrepancies, or you may override these alerts and add the record as is.")

;;; *record-headers* : A list of CSV file headers, matching the abe-books
;;; format field headers and order, based on Field Names and Description
;;; template at:
;;; https://support.abebooks.com/selling/s/article/required-data-structure?language=en_US
(defparameter *record-headers*
  (list "listingid" "title" "author" "illustrator" "price" "quantity"
	"producttype" "description" "bindingtext" "bookcondition"
	"publishername" "placepublished" "yearpublished" "isbn"
	"sellercatalog1" "sellercatalog2" "sellercatalog3" "keywords"
	"jacketcondition" "editiontext" "printingtext" "signedtext"
	"volume" "size" "imgurl" "weight" "weightunit"
	"shippingtemplateid" "language"))
