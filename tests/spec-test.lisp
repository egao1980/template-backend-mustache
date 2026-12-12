(in-package #:template-backend-mustache/tests)

;;; mustache/spec v1.4.3 (tests/spec/*.json, unchanged). Every case of every
;;; module, compiled and interpreted, renders to the case's "expected"
;;; exactly. Partials come from the case's "partials" through the
;;; environment's string loader. Every module runs under the :trusted
;;; profile; the modules without lambdas also under :untrusted (lambdas are
;;; Lisp functions in the data, which :untrusted need not call).

(defun check-spec-case (module case mode profile)
  (let ((expected (field case "expected"))
        (got (outcome (lambda () (render-spec-case case mode profile)))))
    (ok (equal got (list :ok expected))
        (format nil "~A: ~A (~(~A~), ~(~A~))~%  template ~S~%  expected ~S~%  got      ~S"
                module (field case "name") mode profile
                (field case "template") expected got))))

(defun run-spec-module (module &key (profiles '(:trusted :untrusted)))
  (let ((cases (spec-cases module))
        (count (second (assoc module +spec-modules+ :test #'string=))))
    (ok (= (length cases) count) (format nil "~A has ~D cases" module count))
    (loop for case across cases
          do (dolist (profile profiles)
               (dolist (mode +modes+)
                 (check-spec-case module case mode profile))))))

(deftest spec-files
  (testing "the nine modules, vendored"
    (dolist (entry +spec-modules+)
      (ok (probe-file (spec-path (first entry))) (first entry)))
    (ok (= (length (directory (merge-pathnames "*.json" *spec-directory*))) 9)
        "nine JSON files"))
  (testing "every ~lambdas case carries a Lisp lambda"
    (loop for case across (spec-cases "~lambdas")
          do (let ((code (gethash "lambda" (field case "data"))))
               (ok (and (hash-table-p code)
                        (functionp (spec-lambda (gethash "lisp" code))))
                   (field case "name"))))))

(deftest spec-comments (run-spec-module "comments"))
(deftest spec-delimiters (run-spec-module "delimiters"))
(deftest spec-interpolation (run-spec-module "interpolation"))
(deftest spec-inverted (run-spec-module "inverted"))
(deftest spec-partials (run-spec-module "partials"))
(deftest spec-sections (run-spec-module "sections"))
(deftest spec-dynamic-names (run-spec-module "~dynamic-names"))
(deftest spec-inheritance (run-spec-module "~inheritance"))
(deftest spec-lambdas (run-spec-module "~lambdas" :profiles '(:trusted)))
