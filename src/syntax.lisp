(in-package #:template-backend-mustache)

;;; The Mustache front end (brief: "Roles and registration", milestone T3).
;;; STUB: nothing is implemented yet. The contract is tests/ and
;;; .team-solve/task.md.
;;;
;;; To provide:
;;;   MUSTACHE-SYNTAX   a template-protocol TEMPLATE-SYNTAX subclass
;;;   PARSE-TEMPLATE    method on it: Mustache source -> IR with (:at line col)
;;;                     positions; only :text, :value and control ops
;;;   registration      (register-syntax :mustache 'mustache-syntax
;;;                                      :extensions '("mustache"))
;;;   runtime           whatever the IR needs to give mustache/spec's output
;;;                     (context stack lookup, sections, partials through the
;;;                     environment's loader, lambdas, Mustache escaping of
;;;                     & < > \")
;;; Syntax errors: TEMPLATE-SYNTAX-ERROR naming the line.
