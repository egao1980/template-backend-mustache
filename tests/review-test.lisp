(in-package #:template-backend-mustache/tests)

;;; 0.3.0: the 2026-12-17 review (cl-stack#892) and its follow-up.
;;; #6 ' is escaped, and an escaping emitter (template-backend-html's
;;; :html-markup) writes {{x}} once and {{{x}}} as is; #7 section nesting
;;; is bounded by template-protocol's *template-nesting-limit* in the parser.

(defun render-with (source data &key (emitter :text) (mode :compile))
  (let ((tp:*template-compile-mode* mode))
    (tp:render-template (tp:compile-template source :syntax :mustache :emitter emitter) data)))

(defun data-x (x)
  (let ((h (make-hash-table :test 'equal)))
    (setf (gethash "x" h) x)
    h))

(deftest apostrophe-escaped
  (dolist (mode +modes+)
    (ok (equal "<a title='a &amp; &lt;b&gt; &quot;q&quot; &#39;q&#39;'>"
               (render-with "<a title='{{x}}'>" (data-x "a & <b> \"q\" 'q'") :mode mode))
        (format nil "~(~A~)" mode))))

(deftest escaping-emitter-escapes-once
  (dolist (mode +modes+)
    (ok (equal "a &amp; &lt;b&gt; &#39;q&#39;|a & <b> 'q'|a & <b> 'q'"
               (render-with "{{x}}|{{{x}}}|{{& x}}" (data-x "a & <b> 'q'")
                            :emitter :html-markup :mode mode))
        (format nil "~(~A~)" mode))))

(defun render-spec-case-with (case mode emitter)
  (let* ((tp:*template-compile-mode* mode)
         (env (spec-environment case :trusted)))
    (tp:render-template (tp:compile-template (field case "template")
                                             :syntax :mustache :env env :emitter emitter
                                             :name (field case "name"))
                        (spec-data (field case "data"))
                        :env env)))

(deftest spec-through-html-markup
  (let ((agree 0) (total 0))
    (dolist (entry +spec-modules+)
      (loop for case across (spec-cases (first entry))
            do (dolist (mode +modes+)
                 (let ((expected (field case "expected"))
                       (got (outcome (lambda () (render-spec-case-with case mode :html-markup)))))
                   (incf total)
                   (when (equal got (list :ok expected)) (incf agree))
                   (ok (equal got (list :ok expected))
                       (format nil "~A: ~A (~(~A~))~%  expected ~S~%  got      ~S"
                               (first entry) (field case "name") mode expected got))))))
    (ok (= agree total) (format nil "~D of ~D spec renders through :html-markup" agree total))))

(defun nested-sections (n)
  (with-output-to-string (s)
    (dotimes (i n) (write-string "{{#a}}" s))
    (write-string "x" s)
    (dotimes (i n) (write-string "{{/a}}" s))))

(deftest section-nesting-limit
  (let ((c (syntax-error-of (lambda () (tp:parse-template (tp:find-syntax :mustache)
                                                          (nested-sections 20000) :name "t")))))
    (ok (typep c 'tp:template-syntax-error) "20000 levels: template-syntax-error from the parser")
    (ok (and (typep c 'tp:template-syntax-error) (eql 1 (tp:template-error-line c)))))
  (ok (typep (syntax-error-of (lambda () (tp:compile-template (nested-sections 20000) :syntax :mustache)))
             'tp:template-syntax-error)
      "compile-template too")
  (ok (tp:compile-template (nested-sections 100) :syntax :mustache) "100 levels compile")
  (let ((tp:*template-nesting-limit* 10))
    (let ((c (syntax-error-of (lambda () (tp:parse-template (tp:find-syntax :mustache)
                                                            (nested-sections 11) :name "t")))))
      (ok (typep c 'tp:template-syntax-error) "the limit is read when parsing")
      (ok (and (typep c 'tp:template-syntax-error) (eql 61 (tp:template-error-column c)))
          "at the open tag past the limit"))
    (ok (tp:parse-template (tp:find-syntax :mustache) (nested-sections 10)) "10 levels parse")))
