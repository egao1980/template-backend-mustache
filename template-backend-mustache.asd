(defsystem "template-backend-mustache"
  :version "0.3.1"
  :description "Mustache front end for template-protocol: Mustache source to the template IR, mustache/spec with the optional modules (T3)"
  :author "Nikolai Matiushev"
  :license "MIT"
  ;; template-protocol: the IR, registries, conditions, loaders and emitters.
  :depends-on ((:version "template-protocol" "0.13.0")
               ;; html-protocol: {{x}} / {{{x}}} values are safe-markup / safe-html (#6).
               (:version "html-protocol" "0.6.0"))
  :pathname "src"
  :serial t
  :components ((:file "package")
               (:file "syntax")
               (:file "runtime")
               (:file "scanner")
               (:file "parser"))
  :in-order-to ((test-op (test-op "template-backend-mustache/tests"))))

(defsystem "template-backend-mustache/tests"
  :description "Sealed T3 contract: registration and IR, syntax errors, mustache/spec v1.4.3 (all modules) compiled and interpreted"
  ;; json-protocol + json-backend-jzon: read the vendored spec files.
  :depends-on ("template-backend-mustache"
               (:version "json-protocol" "0.3.0")
               (:version "json-backend-jzon" "0.3.0")
               (:version "rove" "0.11.1")
               ;; 0.3.0 (#6): an escaping emitter (:html-markup) over Mustache IR.
               (:version "template-backend-html" "0.7.0"))
  :pathname "tests"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "registration-test")
               (:file "error-test")
               (:file "spec-test")
               (:file "strict-test")
               (:file "value-string-test")
               (:file "data-model-test")
               (:file "review-test"))
  :perform (test-op (o c)
                    (unless (symbol-call :rove :run c)
                      (error "tests failed for ~A" (component-name c)))))
