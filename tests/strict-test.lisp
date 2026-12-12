(in-package #:template-backend-mustache/tests)

;;; template-protocol#17: the hidden context stack is read as
;;; (:var " mustache-stack" :default :none), so an environment with
;;; :undefined :strict renders Mustache without TEMPLATE-UNDEFINED-ERROR.
;;; A missing Mustache name is a Mustache miss (""), never a core
;;; undefined error, in every :undefined mode and both compile modes.

(defparameter +undefined-modes+ '(:lenient :strict))

(defun stack-var-forms (x)
  "Every (:var \" mustache-stack\" ...) form in X, at any depth."
  (let ((out '()))
    (labels ((walk (y)
               (when (consp y)
                 (when (and (eq (car y) :var) (consp (cdr y))
                            (equal (second y) " mustache-stack"))
                   (push y out))
                 (loop for tail on y
                       do (walk (car tail))
                       while (consp (cdr tail))))))
      (walk x))
    out))

(deftest stack-variable-has-a-default
  (testing "every read of the stack is (:var \" mustache-stack\" :default :none)"
    (dolist (src +sources+)
      (let ((forms (stack-var-forms (strip-positions (ir src)))))
        (ok (every (lambda (f) (equal f '(:var " mustache-stack" :default :none))) forms)
            src)))))

(defun undefined-environment (undefined &key partials)
  (tp:make-template-environment :loader (string-loader partials)
                                :syntax :mustache
                                :undefined undefined
                                :cache nil))

(defun render-in (undefined mode source data &key partials)
  (let ((tp:*template-compile-mode* mode)
        (env (undefined-environment undefined :partials partials)))
    (tp:render-template (tp:compile-template source :syntax :mustache :env env :name "t")
                        data :env env)))

(defun render-spec-case-strict (case mode)
  (let* ((tp:*template-compile-mode* mode)
         (env (tp:make-template-environment :loader (string-loader (spec-partials case))
                                            :syntax :mustache
                                            :undefined :strict
                                            :cache nil)))
    (tp:render-template (tp:compile-template (field case "template")
                                             :syntax :mustache
                                             :env env
                                             :name (field case "name"))
                        (spec-data (field case "data"))
                        :env env)))

(deftest spec-under-strict-undefined
  (testing "every mustache/spec case renders as expected with :undefined :strict"
    (dolist (entry +spec-modules+)
      (let ((module (first entry)))
        (loop for case across (spec-cases module)
              do (dolist (mode +modes+)
                   (let ((got (outcome (lambda () (render-spec-case-strict case mode)))))
                     (ok (equal got (list :ok (field case "expected")))
                         (format nil "~A: ~A (~(~A~), strict) got ~S"
                                 module (field case "name") mode got)))))))))

(defparameter +miss-cases+
  '(("[{{missing}}]" "[]")
    ("[{{{missing}}}]" "[]")
    ("[{{&missing}}]" "[]")
    ("[{{a.missing}}]" "[]")
    ("[{{missing.b.c}}]" "[]")
    ("[{{#missing}}x{{/missing}}]" "[]")
    ("[{{^missing}}x{{/missing}}]" "[x]")
    ("[{{#a}}{{missing}}{{/a}}]" "[]")
    ("[{{>missing}}]" "[]")
    ("[{{>*missing}}]" "[]"))
  "Sources with a missing name and their output over {\"a\": {\"b\": 1}}.")

(deftest missing-names-render-empty
  (dolist (undefined +undefined-modes+)
    (dolist (mode +modes+)
      (loop for (source expected) in +miss-cases+
            do (let ((got (outcome (lambda ()
                                     (render-in undefined mode source
                                                (ctx "a" (ctx "b" 1)))))))
                 (ok (equal got (list :ok expected))
                     (format nil "~S (~(~A~), ~(~A~)) got ~S" source undefined mode got)))))))

(deftest strict-through-partials-and-parents
  (dolist (mode +modes+)
    (ok (equal (render-in :strict mode "{{>p}}|{{<q}}{{$b}}B{{/b}}{{/q}}"
                          (ctx "x" "X")
                          :partials '(("p" . "<{{x}}{{y}}>")
                                      ("q" . "({{$b}}d{{/b}}{{x}})")))
               "<X>|(BX)")
        (string-downcase mode))))
