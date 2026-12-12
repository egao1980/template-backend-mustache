(in-package #:template-backend-mustache)

;;; The Mustache front end (brief: "Roles and registration", milestone T3).
;;; MUSTACHE-SYNTAX carries the delimiters a parse starts with (Mustache's
;;; "{{" "}}" by default). PARSE-TEMPLATE is in parser.lisp, the runtime
;;; entries the IR calls in runtime.lisp.

(defclass mustache-syntax (template-syntax)
  ((open-delimiter :initarg :open-delimiter :initform "{{" :type string
                   :reader open-delimiter)
   (close-delimiter :initarg :close-delimiter :initform "}}" :type string
                    :reader close-delimiter))
  (:documentation "The Mustache front end (mustache/spec v1.4.3 with the optional
modules). Registered as :MUSTACHE, file extension \"mustache\". A parse starts
with OPEN-DELIMITER and CLOSE-DELIMITER; set-delimiter tags change them."))

(defvar *delimiter-syntaxes* (make-hash-table :test 'equal)
  "(open . close) -> the MUSTACHE-SYNTAX for those delimiters. One object per
pair, so (:render-source … :syntax X) hits the core's cache, which compares
syntaxes by identity. Unsynchronized: a race costs one extra instance (a
cache miss), nothing else.")

(defun delimiter-syntax (open close)
  "The shared MUSTACHE-SYNTAX that starts with the delimiters OPEN and CLOSE."
  (check-type open string)
  (check-type close string)
  (let ((key (cons open close)))
    (or (gethash key *delimiter-syntaxes*)
        (setf (gethash key *delimiter-syntaxes*)
              (make-instance 'mustache-syntax :open-delimiter open
                                              :close-delimiter close)))))

(register-syntax :mustache 'mustache-syntax :extensions '("mustache"))
