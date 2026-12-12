(in-package #:template-backend-mustache/tests)

;;; Issue #2: Lisp data follows the template-protocol data model. A proper
;;; list (alists and plists included) is a sequence, so a section iterates
;;; it. Mappings push as one context: hash tables, TP:TEMPLATE-DICT,
;;; TP:TEMPLATE-NAMESPACE and any object with a TP:TEMPLATE-GET method.

(defclass point ()
  ((x :initarg :x)
   (y :initarg :y))
  (:documentation "A CLOS object that answers TEMPLATE-GET for x and y."))

(defmethod tp:template-get ((object point) key)
  (cond ((equal key "x") (values (slot-value object 'x) t))
        ((equal key "y") (values (slot-value object 'y) t))
        (t (call-next-method))))

(defparameter +alist+ '(("a" . 1) ("b" . 2)))

(defun render-both (source data)
  "SOURCE over DATA in both compile modes: the outputs, which should agree."
  (mapcar (lambda (mode) (render-in :lenient mode source data)) +modes+))

(defun renders-as (source data expected)
  (ok (every (lambda (got) (equal got expected)) (render-both source data))
      (format nil "~S -> ~S (got ~S)" source expected (render-both source data))))

(deftest lists-iterate
  (testing "a plain alist is a list: one iteration per entry"
    (renders-as "{{#x}}*{{/x}}" (ctx "x" +alist+) "**")
    (renders-as "{{#x}}[{{a}}]{{/x}}" (ctx "x" +alist+) "[][]"))
  (testing "a plain plist is a list too"
    (renders-as "{{#x}}*{{/x}}" (ctx "x" '(:a 1 :b 2)) "****"))
  (testing "a list of mappings iterates with each pushed"
    (renders-as "{{#x}}{{n}},{{/x}}"
                (ctx "x" (list (ctx "n" 1) (tp:template-dict '(("n" . 2)))))
                "1,2,")))

(deftest mappings-push-as-one-context
  (testing "(tp:template-dict alist)"
    (renders-as "{{#x}}{{a}}-{{b}}{{/x}}" (ctx "x" (tp:template-dict +alist+)) "1-2")
    (renders-as "{{x.a}}" (ctx "x" (tp:template-dict +alist+)) "1"))
  (testing "(tp:template-dict plist), keyword keys"
    (renders-as "{{#x}}{{a}}-{{b}}{{/x}}" (ctx "x" (tp:template-dict '(:a 1 :b 2))) "1-2"))
  (testing "a template-dict as the render data"
    (renders-as "{{a}}{{#b}}!{{/b}}" (tp:template-dict +alist+) "1!"))
  (testing "a namespace"
    (let ((ns (tp:make-template-namespace (ctx "a" 1 "b" 2))))
      (renders-as "{{#x}}{{a}}-{{b}}{{/x}}" (ctx "x" ns) "1-2")
      (renders-as "{{x.b}}" (ctx "x" ns) "2"))
    (renders-as "{{#x}}once{{/x}}" (ctx "x" (tp:make-template-namespace)) "once"))
  (testing "an object with a template-get method"
    (let ((p (make-instance 'point :x 3 :y 4)))
      (renders-as "{{#p}}({{x}},{{y}}){{/p}}" (ctx "p" p) "(3,4)")
      (renders-as "{{p.x}}{{p.z}}" (ctx "p" p) "3")
      (renders-as "{{#p}}{{z}}{{/p}}" (ctx "p" p "z" "outer") "outer")))
  (testing "a hash table"
    (renders-as "{{#x}}{{a}}{{/x}}" (ctx "x" (ctx "a" 1)) "1")))
