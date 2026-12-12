(in-package #:template-backend-mustache/tests)

;;; Syntax errors: TEMPLATE-SYNTAX-ERROR with the template's name, the line
;;; and a message, from PARSE-TEMPLATE and from COMPILE-TEMPLATE in both
;;; modes.

(defparameter +syntax-errors+
  '(;; source                                line  what
    ("{{#a}}x"                                1    "unclosed section")
    (#.(c "a\\n{{#s}}\\nx")                   2    "unclosed section, line of its open tag")
    ("{{^s}}x"                                1    "unclosed inverted section")
    (#.(c "{{#a}}\\n{{/b}}")                  2    "mismatched close tag")
    (#.(c "x\\n\\n{{/a}}")                    3    "close tag without a section")
    (#.(c "a\\nb {{name")                     2    "unclosed tag")
    ("{{{name}}"                              1    "unclosed triple mustache")
    (#.(c "{{=<% %>=}}\\n<%name")              2    "unclosed tag after set delimiter")
    ("{{= | =}}"                              1    "set delimiter with one delimiter")
    ("{{=<% %>}}"                             1    "set delimiter without the closing =")
    (#.(c "x\\n{{=a b c=}}")                  2    "set delimiter with three parts")
    ("{{<parent}}x"                           1    "unclosed parent")
    ("{{<p}}{{$b}}x{{/p}}"                    1    "block closed by its parent's tag")
    ("{{$b}}x"                                1    "unclosed block")))

(defun syntax-error-of (thunk)
  "The condition THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (error (e) e)))

(defun check-syntax-error (condition line what)
  (ok (typep condition 'tp:template-syntax-error)
      (format nil "~A: template-syntax-error (got ~S)" what
              (and condition (type-of condition))))
  (when (typep condition 'tp:template-syntax-error)
    (ok (eql (tp:template-error-line condition) line)
        (format nil "~A: line ~D (got ~S)" what line (tp:template-error-line condition)))
    (ok (equal (tp:template-error-name condition) "t") (format nil "~A: name" what))
    (ok (stringp (tp:template-error-message condition)) (format nil "~A: message" what))))

(deftest syntax-errors-from-parse-template
  (loop for (source line what) in +syntax-errors+
        do (check-syntax-error (syntax-error-of (lambda () (ir source))) line what)))

(deftest syntax-errors-from-compile-template
  (dolist (mode +modes+)
    (let ((tp:*template-compile-mode* mode))
      (loop for (source line what) in +syntax-errors+
            do (check-syntax-error
                (syntax-error-of
                 (lambda ()
                   (tp:compile-template source :syntax :mustache :name "t"
                                               :env (tp:make-template-environment
                                                     :cache nil))))
                line (format nil "~A (~(~A~))" what mode))))))

(deftest valid-edge-cases
  (testing "what looks odd but parses"
    (dolist (src '("{{=<% %>=}}<%#a%>x<%/a%>" "}}{{!x}}" "{{! {{#a}} }}" "x {{ name }} y"))
      (ok (null (syntax-error-of (lambda () (ir src)))) src))))
