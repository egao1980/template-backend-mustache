(in-package #:template-backend-mustache/tests)

;;; Registration and the IR: loading the system registers :mustache (file
;;; extension "mustache"); the front end writes positioned IR made of
;;; :text, :value and control ops only.

(deftest syntax-registered
  (testing ":mustache is a mustache-syntax"
    (let ((s (tp:find-syntax :mustache)))
      (ok (typep s 'm:mustache-syntax))
      (ok (typep s 'tp:template-syntax))))
  (testing "the file extension \"mustache\""
    ;; template-protocol 0.2.4 has no public lookup by extension: read its
    ;; registry, (keyword class . extensions).
    (let ((entry (assoc :mustache tp::*syntaxes*)))
      (ok entry)
      (ok (eq (second entry) 'm:mustache-syntax))
      (ok (member "mustache" (cddr entry) :test #'equal)))))

(deftest ir-shape
  (testing "header and plain text"
    (let ((x (ir "Hello")))
      (ok (eq (first x) :template))
      (ok (eq (getf (second x) :syntax) :mustache))
      (ok (equal (body "Hello") '((:text "Hello"))))))
  (testing "positions are (:at line column), 1-based"
    (let* ((x (ir "Hello, {{name}}!"))
           (value (find :value (cddr x) :key (lambda (op) (and (consp op) (car op))))))
      (ok value "{{name}} is a :value op")
      (ok (contains-p value '(:at 1 8)) "{{name}} at 1:8"))
    (let* ((x (ir #.(c "a\\n  {{#items}}x{{/items}}")))
           (control (find-if (lambda (op)
                               (and (consp op) (not (member (car op) '(:text :value)))))
                             (cddr x))))
      (ok control "a section is a control op")
      (ok (contains-p control '(:at 2 3)) "{{#items}} at 2:3"))))

(defparameter +sources+
  (list "Hello, {{name}}!"
        "{{{raw}}} {{&raw}} {{a.b.c}} {{.}}"
        "{{#list}}<{{.}}>{{/list}}"
        "{{^empty}}none{{/empty}}"
        (c "x\\n{{! comment }}\\ny")
        "{{=<% %>=}}<% name %><%={{ }}=%>{{name}}"
        (c "{{#a}}\\n  {{b}}\\n{{/a}}\\n")
        "{{>partial}}"
        "{{>*dynamic}}"
        "{{<parent}}{{$block}}x{{/block}}{{/parent}}"
        "{{$block}}default{{/block}}")
  "Sources covering every tag kind.")

(defparameter +partial-free-sources+ (subseq +sources+ 0 7))

(deftest ir-plain-text-front-end
  (testing "no :element, :attr or :lisp anywhere; text only"
    (dolist (src +sources+)
      (let ((x (ir src)))
        (ok (null (intersection (heads x) '(:element :attr :lisp))) src)
        (ok (tp:template-text-only-p x) src))))
  (testing "top-level ops are :text, :value or control ops"
    (dolist (src +sources+)
      (ok (every (lambda (op)
                   (and (consp op) (keywordp (car op))
                        (not (member (car op) '(:element :attr :lisp)))))
                 (cddr (ir src)))
          src)))
  (testing "IR without partials passes the :untrusted profile"
    (dolist (src +partial-free-sources+)
      (let ((x (ir src)))
        (ok (equal (tp:validate-template x :profile :untrusted) x) src))))
  (testing "front ends never intern template names"
    (ok (ir "{{zz_never_seen_name}}"))
    (ok (null (find-symbol "ZZ_NEVER_SEEN_NAME" :keyword)))
    (ok (null (find-symbol "zz_never_seen_name" :keyword)))))

(deftest render-entry-points
  (testing "render-string with :mustache"
    (ok (equal (tp:render-string :mustache "Hello, {{name}}!" (ctx "name" "world"))
               "Hello, world!")))
  (testing "Mustache escaping (& < > \"), done by the front end with the core text emitter"
    (ok (equal (tp:render-string :mustache "{{a}}|{{{a}}}|{{&a}}" (ctx "a" "<&>\"'"))
               "&lt;&amp;&gt;&quot;'|<&>\"'|<&>\"'")))
  (testing "compile-template :syntax :mustache, both modes, :untrusted"
    (dolist (mode +modes+)
      (let ((tp:*template-compile-mode* mode))
        (ok (equal (tp:render-template
                    (tp:compile-template "{{#xs}}{{.}},{{/xs}}" :syntax :mustache
                                         :env (tp:make-template-environment
                                               :profile :untrusted :cache nil))
                    (ctx "xs" (vector 1 2 3)))
                   "1,2,3,")
            (string-downcase mode)))))
  (testing "an environment's syntax is used for string sources"
    (ok (equal (tp:render-template
                (tp:compile-template "{{x}}" :env (tp:make-template-environment
                                                   :syntax :mustache :cache nil))
                (ctx "x" "y"))
               "y"))))
