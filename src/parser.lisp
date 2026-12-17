(in-package #:template-backend-mustache)

;;; Parser: tokens -> tree -> template-protocol IR.
;;;
;;; TREE. Sections, inverted sections, parents and blocks hold their
;;; children (TOKEN-CHILDREN). A parent keeps only its blocks ("Text inside
;;; parent"). Comments and set-delimiter tags vanish.
;;;
;;; BLOCK INDENTATION (~inheritance). A block's indentation I is the
;;; leading blanks of the line after its open tag when that tag is
;;; standalone; or, when the whole block sits on one line at a site (not
;;; inside a parent) after nothing but blanks, those blanks (taken out of
;;; the text); else "". Every block strips I from the starts of its body's
;;; lines (text, nested tag indentation and nested blocks' I) at parse time;
;;; a block at a site renders inside (:indent I ...). So an override takes
;;; the indentation of the block it replaces, not its own.
;;;
;;; IR. (:template (:syntax :mustache) . OPS), every op with (:at LINE
;;; COLUMN). S below is (:var +stack-variable+ :default :none) (:data)
;;; (runtime.lisp), G a name's value (:global "mustache.get" S NAME):
;;;   text          (:text STRING)
;;;   {{x}} {{{x}}} (:value (:filter "mustache.escape"|"mustache.string"
;;;                   (:cond (:test "mustache.lambda" G)
;;;                          (:capture (:render-source (:global "mustache.call" G)
;;;                                                    :syntax :mustache))
;;;                          G))
;;;                 :as :raw)
;;;   {{#x}}B{{/x}} (:if (:test "mustache.lambda" G)
;;;                      ((:render-source (:global "mustache.call" G RAW)
;;;                                       :syntax CURRENT-DELIMITERS))
;;;                      ((:for (+stack-variable+ (:global "mustache.frames" S G))
;;;                         B)))
;;;   {{^x}}B{{/x}} (:if (:test "mustache.falsey" G) B)
;;;   {{>p}}        (:include "p" :ignore-missing t), {{>*n}} names it with
;;;                 (:global "mustache.name" S "n"); standalone with blanks:
;;;                 inside (:indent BLANKS ...)
;;;   {{<p}}..{{/p}} (:include "p" :ignore-missing t :blocks ((NAME . OPS)...))
;;;   {{$b}}D{{/b}} (:block "b" . D), inside (:indent I ...) when I is not ""
;;; Names stay strings: nothing is READ or interned.

(defun open-name (token)
  "The name a close tag must repeat to close TOKEN."
  (if (token-dynamic token)
      (concatenate 'string "*" (token-text token))
      (token-text token)))

(defun sigil (token)
  (ecase (token-kind token)
    (:section "#") (:inverted "^") (:parent "<") (:block "$")))

(defun next-line-indent (source offset)
  "The leading blanks of the line after the one holding OFFSET, or NIL."
  (let ((newline (position #\Newline source :start offset)))
    (when newline
      (let ((start (1+ newline)))
        (subseq source start (or (position-if-not #'blank-char-p source :start start)
                                 (length source)))))))

(defun build-tree (tokens source name)
  "The tree of TOKENS. Unclosed sections, parents and blocks:
TEMPLATE-SYNTAX-ERROR at the open tag's line; a close tag that closes
nothing or the wrong tag: at the close tag's line."
  (let ((stack (list (cons nil '()))))  ; (open-token . reversed children)
    (flet ((add (node) (push node (cdr (first stack)))))
      (dolist (token tokens)
        (case (token-kind token)
          ((:comment :delimiters))
          ((:section :inverted :parent :block)
           (when (eq (token-kind token) :block)
             (let ((previous (first (cdr (first stack)))))
               (setf (token-block-indent token)
                     (if (token-standalone token)
                         (or (next-line-indent source (token-end token))
                             (token-indent token))
                         "")
                     (token-candidate token)
                     (and (not (token-standalone token))
                          previous
                          (eq (token-kind previous) :text)
                          (= (token-column previous) 1)
                          (= (token-line previous) (token-line token))
                          (blank-p (token-text previous))
                          previous))))
           ;; 0.3.0 (#7): the nesting bound the IR validator applies, here too, so
           ;; the recursive passes below never see more (control stack).
           (when (> (length stack) template-protocol:*template-nesting-limit*)
             (mustache-syntax-error name (token-line token) (token-column token)
                                    "{{~A~A}} nested deeper than ~D levels (*template-nesting-limit*)"
                                    (sigil token) (open-name token)
                                    template-protocol:*template-nesting-limit*))
           (push (cons token '()) stack))
          (:close
           (let ((open (car (first stack))))
             (cond ((null open)
                    (mustache-syntax-error name (token-line token) (token-column token)
                                           "close tag {{/~A}} without an open section"
                                           (token-text token)))
                   ((string/= (token-text token) (open-name open))
                    (mustache-syntax-error name (token-line token) (token-column token)
                                           "close tag {{/~A}} does not match {{~A~A}} (line ~D)"
                                           (token-text token) (sigil open) (open-name open)
                                           (token-line open))))
             (let ((children (nreverse (cdr (pop stack)))))
               (case (token-kind open)
                 (:parent
                  (setf children (remove :block children :key #'token-kind :test-not #'eq)))
                 ((:section :inverted)
                  (setf (token-raw open) (subseq source (token-end open) (token-start token))))
                 (:block
                  (let ((candidate (token-candidate open))
                        (container (car (first stack))))
                    (when (and candidate
                               (= (token-line token) (token-line open))
                               (not (and container (eq (token-kind container) :parent))))
                      (setf (token-block-indent open) (token-text candidate)
                            (cdr (first stack)) (remove candidate (cdr (first stack))))))))
               (setf (token-children open) children)
               (add open))))
          (t (add token))))
      (when (rest stack)
        (let ((open (car (first stack))))
          (mustache-syntax-error name (token-line open) (token-column open)
                                 "unclosed {{~A~A}}" (sigil open) (open-name open))))
      (nreverse (cdr (first stack))))))

;;; ---- block indentation ----

(defun strip-prefix (string prefix)
  "STRING without the part of PREFIX it starts with."
  (subseq string (or (mismatch string prefix)
                     (min (length string) (length prefix)))))

(defun dedent (nodes prefix)
  "Strip PREFIX from the line starts in NODES, at any depth."
  (unless (zerop (length prefix))
    (dolist (node nodes)
      (case (token-kind node)
        (:text (when (= (token-column node) 1)
                 (setf (token-text node) (strip-prefix (token-text node) prefix))))
        ((:partial :parent)
         (setf (token-indent node) (strip-prefix (token-indent node) prefix)))
        (:block
         (setf (token-block-indent node) (strip-prefix (token-block-indent node) prefix))))
      (dedent (token-children node) prefix))))

(defun reindent-blocks (nodes)
  "Strip each block's indentation from its body, outer blocks first."
  (dolist (node nodes)
    (when (eq (token-kind node) :block)
      (dedent (token-children node) (token-block-indent node)))
    (reindent-blocks (token-children node))))

;;; ---- lowering ----

(defun at (token)
  (list :at (token-line token) (token-column token)))

(defun stack-arguments ()
  "S: the stack variable, read with a default so it is never undefined
(template-protocol 0.4.0, (:var NAME :default EXPR)), and the render data."
  (list (list :var +stack-variable+ :default :none) (list :data)))

(defun value-form (name)
  "The expression for the value of NAME."
  (list* :global "mustache.get" (append (stack-arguments) (list name))))

(defun syntax-form (open close)
  "The :render-source syntax for the delimiters OPEN and CLOSE."
  (if (and (string= open "{{") (string= close "}}"))
      :mustache
      (list :global "mustache.syntax" open close)))

(defun template-name-form (token)
  (if (token-dynamic token)
      (list* :global "mustache.name" (append (stack-arguments) (list (token-text token))))
      (token-text token)))

(defun indented (token prefix op)
  "OP, inside (:indent PREFIX ...) unless PREFIX is empty."
  (if (zerop (length prefix))
      op
      (list :indent prefix op (at token))))

(defun lower-node (node)
  "The IR op for the tag NODE."
  (let ((name (token-text node)))
    (ecase (token-kind node)
      ((:var :raw)
       (let ((g (value-form name)))
         `(:value (:filter ,(if (eq (token-kind node) :raw) "mustache.string" "mustache.escape")
                           (:cond (:test "mustache.lambda" ,g)
                                  (:capture (:render-source (:global "mustache.call" ,g)
                                                            :syntax :mustache))
                                  ,g))
                  :as :raw ,(at node))))
      (:section
       (let ((g (value-form name)))
         `(:if (:test "mustache.lambda" ,g)
               ((:render-source (:global "mustache.call" ,g ,(token-raw node))
                                :syntax ,(syntax-form (token-open node) (token-close node))))
               ((:for (,+stack-variable+ (:global "mustache.frames" ,@(stack-arguments) ,g))
                      ,(lower-nodes (token-children node))))
               ,(at node))))
      (:inverted
       `(:if (:test "mustache.falsey" ,(value-form name))
             ,(lower-nodes (token-children node))
             ,(at node)))
      (:partial
       (indented node (if (token-standalone node) (token-indent node) "")
                 `(:include ,(template-name-form node) :ignore-missing t ,(at node))))
      (:parent
       (let ((blocks (mapcar (lambda (block)
                               (cons (token-text block) (lower-nodes (token-children block))))
                             (token-children node))))
         (indented node (if (token-standalone node) (token-indent node) "")
                   `(:include ,(template-name-form node) :ignore-missing t
                              ,@(and blocks (list :blocks blocks))
                              ,(at node)))))
      (:block
       (indented node (token-block-indent node)
                 `(:block ,name ,@(lower-nodes (token-children node)) ,(at node)))))))

(defun lower-nodes (nodes)
  "The IR ops for NODES; adjacent text merges into one :text op."
  (let ((ops '())
        (text nil)
        (first-text nil))
    (flet ((flush ()
             (when (and text (plusp (length text)))
               (push (list :text text (at first-text)) ops))
             (setf text nil first-text nil)))
      (dolist (node nodes)
        (if (eq (token-kind node) :text)
            (if text
                (setf text (concatenate 'string text (token-text node)))
                (setf text (token-text node) first-text node))
            (progn (flush) (push (lower-node node) ops))))
      (flush))
    (nreverse ops)))

(defmethod parse-template ((syntax mustache-syntax) source &key name)
  "Mustache SOURCE -> IR (file header). Not a string, or a Mustache syntax
error: TEMPLATE-SYNTAX-ERROR naming NAME and the line."
  (unless (stringp source)
    (error 'template-syntax-error
           :name name
           :message (format nil "Mustache takes a string source, not ~S" (type-of source))))
  (let ((tree (build-tree (strip-standalone (scan source name
                                                  :open (open-delimiter syntax)
                                                  :close (close-delimiter syntax)))
                          source name)))
    (reindent-blocks tree)
    (list* :template (list :syntax :mustache) (lower-nodes tree))))
