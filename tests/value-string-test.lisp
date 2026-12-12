(in-package #:template-backend-mustache/tests)

;;; template-protocol#18: Mustache prints booleans the JS/Ruby way. True
;;; (T) is "true", false (NIL) "false"; null (:null) and a missing name
;;; are "". Through TP:TEMPLATE-VALUE-STRING on MUSTACHE-SYNTAX, in every
;;; :undefined mode, both compile modes, and inside partials.

(deftest template-value-string-method
  (let ((s (tp:find-syntax :mustache)))
    (testing "booleans, null and undefined"
      (ok (equal (tp:template-value-string s t) "true"))
      (ok (equal (tp:template-value-string s nil) "false"))
      (ok (equal (tp:template-value-string s :null) ""))
      (ok (equal (tp:template-value-string s (nth-value 0 (tp:template-get (ctx) "x"))) "")))
    (testing "other values as the core prints them"
      (ok (equal (tp:template-value-string s "a<b") "a<b"))
      (ok (equal (tp:template-value-string s 42) "42"))
      (ok (equal (tp:template-value-string s 1.5) (tp:template-string 1.5))))
    (testing "other syntaxes keep the core rule"
      (ok (equal (tp:template-value-string nil t) "True")))))

(defparameter +boolean-cases+
  '(("{{t}}|{{f}}" "true|false")
    ("{{{t}}}|{{{f}}}" "true|false")
    ("{{&t}}|{{&f}}" "true|false")
    ("{{n}}|{{missing}}|{{{n}}}|{{{missing}}}" "|||")
    ("{{o.t}}|{{o.f}}|{{o.n}}|{{o.missing}}" "true|false||")
    ("{{#o}}{{t}}-{{f}}{{/o}}" "true-false")
    ("{{#t}}yes{{/t}}{{#f}}no{{/f}}{{^f}}not{{/f}}" "yesnot")
    ("{{#xs}}{{.}},{{/xs}}" "true,false,,")
    ("{{>p}}" "[true false ]"))
  "Sources over T-DATA and their output.")

(defun t-data ()
  (ctx "t" t "f" nil "n" :null
       "o" (ctx "t" t "f" nil "n" :null)
       "xs" (vector t nil :null)))

(deftest booleans-render-as-true-false
  (dolist (undefined +undefined-modes+)
    (dolist (mode +modes+)
      (loop for (source expected) in +boolean-cases+
            do (let ((got (outcome (lambda ()
                                     (render-in undefined mode source (t-data)
                                                :partials '(("p" . "[{{t}} {{f}} {{n}}]")))))))
                 (ok (equal got (list :ok expected))
                     (format nil "~S (~(~A~), ~(~A~)) got ~S" source undefined mode got)))))))

(deftest booleans-through-a-parent
  (dolist (mode +modes+)
    (ok (equal (render-in :strict mode "{{<q}}{{$b}}{{f}}{{/b}}{{/q}}" (t-data)
                          :partials '(("q" . "{{t}}/{{$b}}{{/b}}")))
               "true/false")
        (string-downcase mode))))
