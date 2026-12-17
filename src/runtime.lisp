(in-package #:template-backend-mustache)

;;; The runtime the IR calls (parser.lisp writes the calls). Registered
;;; globally at load time with :safe t, under names no Mustache tag reaches
;;; ("mustache." prefix; tags name data, never registry entries).
;;;
;;; THE CONTEXT STACK. Mustache resolves names through a stack of contexts.
;;; It lives in one template variable, +STACK-VARIABLE+, bound by the :for
;;; of each section, so :include and :render-source pass it on (the core's
;;; include SCOPE). At top level the variable is unbound; it is read as
;;; (:var +stack-variable+ :default :none) (template-protocol 0.4.0), so no
;;; :undefined mode (:strict included) sees it. Every entry takes that value
;;; and (:data), and starts from the stack (DATA) when the value is not a
;;; CONTEXT-STACK. Data cannot build a CONTEXT-STACK, so a data key of that
;;; name forges nothing.
;;;
;;; VALUES. A miss is an undefined (falsey, prints ""); false is NIL and
;;; prints "false", true "true" (VALUE-STRING, also the TEMPLATE-VALUE-STRING
;;; method of MUSTACHE-SYNTAX).
;;;
;;; Entries (S = (:var +stack-variable+ :default :none), D = (:data)):
;;;   global mustache.get    (S D name)        the value of NAME, or undefined
;;;   global mustache.frames (S D value)       a section's pushed stacks
;;;   global mustache.name   (S D name)        a dynamic partial's name
;;;   global mustache.call   (fn [text])       a lambda's result, a string
;;;   global mustache.syntax (open close)      the syntax for delimiters
;;;   test   mustache.falsey (value)           Mustache falsey
;;;   test   mustache.lambda (value)           a lambda (a Lisp FUNCTION)
;;;   filter mustache.escape (value)           string, & < > " escaped
;;;   filter mustache.string (value)           string, unescaped

(defparameter +stack-variable+ " mustache-stack"
  "The template variable holding the context stack. Mustache names are
trimmed, so no tag can name it; it is read only by the entries below.")

(defstruct (context-stack (:constructor %make-context-stack (frames))
                          (:copier nil))
  "Mustache's context stack: FRAMES, innermost first."
  (frames '() :type list :read-only t))

(defun stack-frames (variable data)
  "The frames of the stack in VARIABLE, or (DATA) when VARIABLE holds none."
  (if (context-stack-p variable)
      (context-stack-frames variable)
      (list data)))

(defun split-name (name)
  "The segments of the dotted NAME."
  (loop with start = 0
        for dot = (position #\. name :start start)
        collect (subseq name start dot)
        while dot
        do (setf start (1+ dot))))

(defun lookup (frames name)
  "The value of NAME in FRAMES (mustache/spec): \".\" is the innermost frame;
the first segment of a dotted name is looked up in each frame from the
innermost, the first frame that has it wins; the other segments are looked
up in that value only. A miss anywhere: an undefined (TEMPLATE-GET's miss
value), which is falsey and prints as \"\", unlike false (NIL)."
  (flet ((miss (value) (if (template-undefined-p value) value :null)))
    (if (string= name ".")
        (first frames)
        (destructuring-bind (head &rest tail) (split-name name)
          (let* ((missed :null)
                 (value (dolist (frame frames (return-from lookup missed))
                          (multiple-value-bind (value found) (template-get frame head)
                            (when found (return value))
                            (setf missed (miss value))))))
            (dolist (key tail value)
              (multiple-value-bind (next found) (template-get value key)
                (unless found (return-from lookup (miss next)))
                (setf value next))))))))

(defun falsey-p (value)
  "Mustache falsey: false (NIL), null, undefined, an empty list."
  (or (null value)
      (eq value :null)
      (eq value :false)
      (template-undefined-p value)
      (and (vectorp value) (not (stringp value)) (zerop (length value)))))

(defun list-value-p (value)
  "Does a section iterate VALUE (a non-string vector or a proper list)?"
  (or (and (vectorp value) (not (stringp value)))
      (and (consp value)
           (handler-case (list-length value) (type-error () nil))
           t)))

(defun section-frames (variable data value)
  "A section's iterations, a vector of stacks: one per element of a list
VALUE, none for a falsey VALUE, else one with VALUE pushed."
  (let ((frames (stack-frames variable data)))
    (flet ((push-frame (x) (%make-context-stack (cons x frames))))
      (cond ((falsey-p value) #())
            ((list-value-p value) (map 'vector #'push-frame value))
            (t (vector (push-frame value)))))))

(defun value-string (value)
  "VALUE as Mustache output (template-protocol#18): true \"true\", false
\"false\" (JS / Ruby Mustache), null and undefined (a miss) \"\", an
html-protocol safe value its string (0.3.0: what mustache.escape and
mustache.string return, and a capture's value under an HTML emitter),
anything else TEMPLATE-STRING."
  (cond ((or (eq value t) (eq value :true)) "true")
        ((or (null value) (eq value :false)) "false")
        ((or (eq value :null) (template-undefined-p value)) "")
        ((typep value '(or html:safe-html html:safe-attribute html:safe-url))
         (html:safe-value-string value))
        (t (template-string value))))

(defmethod template-value-string ((syntax mustache-syntax) value)
  "Mustache's (:value ...) output: VALUE-STRING."
  (value-string value))

(defun escape-html (string)
  "STRING with & < > \" ' replaced by their HTML entities (mustache/spec;
0.3.0, #6: ' as &#39;, as mustache.js, so a single-quoted attribute value
stays closed)."
  (if (notany (lambda (c) (find c "&<>\"'")) string)
      string
      (with-output-to-string (out)
        (loop for c across string
              do (case c
                   (#\& (write-string "&amp;" out))
                   (#\< (write-string "&lt;" out))
                   (#\> (write-string "&gt;" out))
                   (#\" (write-string "&quot;" out))
                   (#\' (write-string "&#39;" out))
                   (t (write-char c out)))))))

(defun call-lambda (function &optional (text nil text-p))
  "FUNCTION's result as a template source: an interpolation calls it with no
argument, a section with its raw TEXT."
  (value-string (if text-p (funcall function text) (funcall function))))

(defun partial-name (variable data name)
  "The partial a dynamic name {{>*NAME}} names: NAME's value if it is a
string, else NIL (names nothing). One dereference only."
  (let ((value (lookup (stack-frames variable data) name)))
    (and (stringp value) value)))

(register-template-global "mustache.get"
                          (lambda (variable data name)
                            (lookup (stack-frames variable data) name))
                          :safe t)
(register-template-global "mustache.frames" #'section-frames :safe t)
(register-template-global "mustache.name" #'partial-name :safe t)
(register-template-global "mustache.call" #'call-lambda :safe t)
(register-template-global "mustache.syntax" #'delimiter-syntax :safe t)
(register-template-test "mustache.falsey" #'falsey-p :safe t)
(register-template-test "mustache.lambda" #'functionp :safe t)
;;; 0.3.0 (#6): both return html-protocol safe values, so an escaping
;;; emitter (template-backend-html's :html-markup) writes them as is: {{x}}
;;; escaped once (SAFE-MARKUP: & < > " ' escaped), {{{x}}} raw (SAFE-HTML).
;;; The text emitter writes their string (VALUE-STRING), as before.
(register-template-filter "mustache.escape"
                          (lambda (value) (html:safe-markup (escape-html (value-string value))))
                          :safe t)
(register-template-filter "mustache.string"
                          (lambda (value) (html:safe-html (value-string value)))
                          :safe t)
