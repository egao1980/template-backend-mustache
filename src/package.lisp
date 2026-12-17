(defpackage #:template-backend-mustache
  (:use #:cl)
  (:nicknames #:stack-template-mustache)
  (:local-nicknames (#:html #:html-protocol))
  (:import-from #:template-protocol
                #:template-syntax #:parse-template #:register-syntax
                #:template-syntax-error
                #:template-get #:template-string #:template-undefined-p
                #:template-value-string
                #:register-template-global #:register-template-filter
                #:register-template-test)
  (:export
   ;; front end (syntax.lisp): the TEMPLATE-SYNTAX subclass registered as
   ;; :mustache
   #:mustache-syntax))

(in-package #:template-backend-mustache)
