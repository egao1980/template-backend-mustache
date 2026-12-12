(defpackage #:template-backend-mustache
  (:use #:cl)
  (:nicknames #:stack-template-mustache)
  (:import-from #:template-protocol
                #:template-syntax #:parse-template #:register-syntax
                #:template-syntax-error)
  (:export
   ;; front end (syntax.lisp): the TEMPLATE-SYNTAX subclass registered as
   ;; :mustache
   #:mustache-syntax))

(in-package #:template-backend-mustache)
