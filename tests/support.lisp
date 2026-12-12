(in-package #:template-backend-mustache/tests)

;;; Test support: IR helpers, the spec reader, rendering in both modes.
;;; Public API only (one exception: registration-test.lisp reads the syntax
;;; registry for the file extension, which template-protocol 0.2.4 cannot
;;; look up publicly).

;;; ---- C-style escapes ----

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun c (string)
    "STRING with the C escapes \\n, \\r, \\t and \\\\ turned into the characters
they name. CL string literals have no such escapes, so table rows that need
line breaks are written #.(c \"a\\\\n\")."
    (with-output-to-string (out)
      (let ((i 0)
            (n (length string)))
        (loop while (< i n)
              do (let ((ch (char string i)))
                   (cond ((and (char= ch #\\) (< (1+ i) n))
                          (let ((next (char string (1+ i))))
                            (write-char (case next
                                          (#\n #\Newline)
                                          (#\r #\Return)
                                          (#\t #\Tab)
                                          (t next))
                                        out))
                          (incf i 2))
                         (t
                          (write-char ch out)
                          (incf i)))))))))

;;; ---- core functions the contract needs ----

(defun core-function (name)
  "The function template-protocol exports as NAME (a string). Brief API
sketch functions that template-protocol 0.2.4 does not have yet (e.g.
MAKE-STRING-LOADER) are looked up here, so the tests still compile; a
missing one is an error naming the gap, to be fixed in template-protocol."
  (multiple-value-bind (symbol status) (find-symbol name '#:template-protocol)
    (if (and symbol (eq status :external) (fboundp symbol))
        (symbol-function symbol)
        (error "template-protocol does not export the function ~A (core gap: ~
                fix it in template-protocol)" name))))

(defun string-loader (alist)
  "(tp:make-string-loader ALIST): ALIST of (name . source) strings."
  (funcall (core-function "MAKE-STRING-LOADER") alist))

;;; ---- IR ----

(defun position-p (x)
  (and (consp x) (eq (car x) :at)
       (handler-case (= (length x) 3) (type-error () nil))
       (integerp (second x)) (integerp (third x))))

(defun proper-list-p (x)
  (and (listp x) (handler-case (list-length x) (type-error () nil))))

(defun strip-positions (x)
  "X without any (:at LINE COLUMN) element, at any depth."
  (if (and (consp x) (proper-list-p x))
      (mapcar #'strip-positions (remove-if #'position-p x))
      x))

(defun ir (source)
  "The IR of SOURCE (syntax :mustache, name \"t\")."
  (tp:parse-template :mustache source :name "t"))

(defun body (source)
  "The body ops of SOURCE's IR, positions removed."
  (cddr (strip-positions (ir source))))

(defun contains-p (x item)
  "Is ITEM (EQUAL) X or an element of X at any depth?"
  (or (equal x item)
      (and (consp x)
           (or (contains-p (car x) item)
               (contains-p (cdr x) item)))))

(defun heads (x)
  "Every keyword in the car of a list in X, at any depth."
  (let ((out '()))
    (labels ((walk (y)
               (when (consp y)
                 (when (keywordp (car y)) (pushnew (car y) out))
                 (loop for tail on y
                       do (walk (car tail))
                       while (consp (cdr tail))))))
      (walk x))
    out))

;;; ---- data ----

(defun ctx (&rest keys-and-values)
  "A context hash table from alternating names and values."
  (let ((h (make-hash-table :test 'equal)))
    (loop for (k val) on keys-and-values by #'cddr do (setf (gethash k h) val))
    h))

(defun read-text (path)
  "The file at PATH, UTF-8, exactly."
  (with-open-file (in path :external-format :utf-8)
    (let ((out (make-string (file-length in))))
      (subseq out 0 (read-sequence out in)))))

;;; ---- the spec ----

(defparameter *spec-directory*
  (asdf:system-relative-pathname "template-backend-mustache" "tests/spec/"))

(defparameter +spec-modules+
  '(("comments" 12) ("delimiters" 14) ("interpolation" 42) ("inverted" 22)
    ("partials" 12) ("sections" 34) ("~dynamic-names" 21) ("~inheritance" 27)
    ("~lambdas" 10))
  "mustache/spec v1.4.3 modules (tests/spec/*.json) and their case counts.")

(defun spec-path (module)
  ;; MAKE-PATHNAME, not a namestring: a leading ~ must stay a file name.
  (make-pathname :name module :type "json" :defaults *spec-directory*))

(defun spec-cases (module)
  "The cases of MODULE: a vector of decoded JSON objects (EQUAL hash tables)."
  (gethash "tests" (json:decode (read-text (spec-path module)))))

(defun field (case key &optional default)
  (multiple-value-bind (value found) (gethash key case)
    (if found value default)))

(defun spec-lambda (code)
  "The function the spec's \"lisp\" entry CODE evaluates to (fresh each call,
so a stateful lambda starts over in every render)."
  (let ((form (let ((*read-eval* nil)
                    (*package* (find-package '#:template-backend-mustache/tests)))
                (read-from-string code))))
    (eval form)))

(defun spec-data (x)
  "Decoded spec data -> the template data model, fresh: objects are EQUAL
hash tables in their order, arrays vectors, true T, false NIL, null :null
(json-protocol's mapping). A {\"__tag__\": \"code\"} object is a lambda: the
Lisp function of its \"lisp\" entry. Convention: a lambda is a Lisp FUNCTION
in the data; an interpolation calls it with no arguments, a section with
one, the section's raw text."
  (cond ((hash-table-p x)
         (if (equal (gethash "__tag__" x) "code")
             (spec-lambda (gethash "lisp" x))
             (let ((h (make-hash-table :test 'equal)))
               (maphash (lambda (k v) (setf (gethash k h) (spec-data v))) x)
               h)))
        ((and (vectorp x) (not (stringp x))) (map 'vector #'spec-data x))
        (t x)))

(defun spec-partials (case)
  "The case's partials as an alist (name . source), or NIL."
  (let ((h (field case "partials")) (out '()))
    (when (hash-table-p h)
      (maphash (lambda (k v) (push (cons k v) out)) h))
    (nreverse out)))

;;; ---- rendering ----

(defparameter +modes+ '(:compile :interpret))

(defun spec-environment (case profile)
  "An environment for CASE: syntax :mustache, PROFILE, no cache, a string
loader with the case's partials."
  (tp:make-template-environment :loader (string-loader (spec-partials case))
                                :syntax :mustache
                                :profile profile
                                :cache nil))

(defun render-spec-case (case mode profile)
  "Render CASE's template over its data in compile MODE under PROFILE."
  (let* ((tp:*template-compile-mode* mode)
         (env (spec-environment case profile)))
    (tp:render-template (tp:compile-template (field case "template")
                                             :syntax :mustache
                                             :env env
                                             :name (field case "name"))
                        (spec-data (field case "data"))
                        :env env)))

(defun outcome (thunk)
  "(:ok result) or (:error description)."
  (handler-case (list :ok (funcall thunk))
    (error (e)
      (list :error (format nil "~(~A~): ~A" (type-of e)
                           (handler-case (princ-to-string e)
                             (error () "(unprintable)")))))))
