(in-package #:template-backend-mustache)

;;; Scanner: Mustache source -> tokens, then the standalone-line pass.
;;;
;;; Text is cut after every newline, so a text token holds at most one
;;; newline, at its end, and starts a line iff its column is 1. Tags carry
;;; their kind, trimmed name, position and source offsets (lambda sections
;;; need their raw text).
;;;
;;; STANDALONE LINES (mustache/spec): a line holding only blanks and
;;; standalone-capable tags, at most one of which counts (parent open and
;;; close tags count as blanks, ~inheritance), loses its blanks and its
;;; line ending (\n or \r\n). The tags remember the leading blanks
;;; (TOKEN-INDENT): a standalone partial or parent indents by them.

(defstruct (token (:constructor %make-token))
  "A text run or a tag; the parser also uses tokens as tree nodes."
  (kind :text :type keyword)     ; :text :var :raw :section :inverted :close
                                 ; :comment :delimiters :partial :parent :block
  (text "" :type string)         ; text: the characters; tag: the name
  (line 1 :type fixnum)
  (column 1 :type fixnum)
  (start 0 :type fixnum)         ; source offsets of the whole tag
  (end 0 :type fixnum)
  (dynamic nil)                  ; {{>*name}} / {{<*name}}
  (open "{{" :type string)       ; delimiters at the tag (:delimiters: the new ones)
  (close "}}" :type string)
  (standalone nil)
  (indent "" :type string)       ; blanks removed before a standalone tag
  (closes-parent nil)
  ;; parser
  (children '() :type list)
  (raw "" :type string)          ; a section's raw text
  (block-indent "" :type string)
  (candidate nil))               ; blank text an inline block may take as indent

(defun blank-char-p (char)
  (or (char= char #\Space) (char= char #\Tab)))

(defun whitespace-char-p (char)
  (member char '(#\Space #\Tab #\Newline #\Return #\Page)))

(defun trim (string)
  (string-trim '(#\Space #\Tab #\Newline #\Return #\Page) string))

(defun blank-p (string)
  (every #'blank-char-p string))

(defun split-whitespace (string)
  "The non-whitespace runs of STRING."
  (loop with start = 0
        for begin = (position-if-not #'whitespace-char-p string :start start)
        while begin
        collect (let ((end (or (position-if #'whitespace-char-p string :start begin)
                               (length string))))
                  (prog1 (subseq string begin end) (setf start end)))))

(defun mustache-syntax-error (name line column format-control &rest arguments)
  "Signal TEMPLATE-SYNTAX-ERROR for the template NAME at LINE, COLUMN."
  (error 'template-syntax-error
         :name name :line line :column column
         :message (apply #'format nil format-control arguments)))

(defun line-starts (source)
  "A vector of the offsets at which SOURCE's lines start."
  (let ((starts (list 0)))
    (loop for i from 0 below (length source)
          when (char= (char source i) #\Newline)
            do (push (1+ i) starts))
    (coerce (nreverse starts) 'simple-vector)))

(defun line-column (starts offset)
  "(values line column), 1-based, of OFFSET."
  (let ((low 0) (high (1- (length starts))))
    (loop while (< low high)
          do (let ((mid (ceiling (+ low high) 2)))
               (if (<= (svref starts mid) offset)
                   (setf low mid)
                   (setf high (1- mid)))))
    (values (1+ low) (1+ (- offset (svref starts low))))))

(defun text-tokens (source start end starts)
  "Text tokens for SOURCE from START to END, cut after each newline."
  (loop with i = start
        while (< i end)
        collect (let* ((newline (position #\Newline source :start i :end end))
                       (next (if newline (1+ newline) end)))
                  (multiple-value-bind (line column) (line-column starts i)
                    (prog1 (%make-token :kind :text :text (subseq source i next)
                                        :line line :column column :start i :end next)
                      (setf i next))))))

(defun make-tag (content triple open close name line column)
  "The tag token for CONTENT (the text between the delimiters)."
  (flet ((tag (kind text &optional dynamic)
           (%make-token :kind kind :text text :dynamic dynamic :open open :close close
                        :line line :column column))
         (rest-of (string) (trim (subseq string 1))))
    (let ((c (trim content)))
      (cond (triple (tag :raw c))
            ((zerop (length c)) (tag :var ""))
            (t
             (case (char c 0)
               (#\! (tag :comment ""))
               (#\= (let* ((n (length c))
                          (parts (and (>= n 2) (char= (char c (1- n)) #\=)
                                      (split-whitespace (subseq c 1 (1- n))))))
                     (unless (and (>= n 2) (char= (char c (1- n)) #\=))
                       (mustache-syntax-error name line column
                                              "set delimiter tag without its closing ="))
                     (unless (and (= (length parts) 2)
                                  (notany (lambda (part) (find #\= part)) parts))
                       (mustache-syntax-error name line column
                                              "set delimiter tag needs two delimiters, got ~D"
                                              (length parts)))
                     (let ((token (tag :delimiters "")))
                       (setf (token-open token) (first parts)
                             (token-close token) (second parts))
                       token)))
               (#\& (tag :raw (rest-of c)))
               (#\{ (let ((n (length c)))
                     (if (and (> n 1) (char= (char c (1- n)) #\}))
                         (tag :raw (trim (subseq c 1 (1- n))))
                         (tag :var c))))
               (#\# (tag :section (rest-of c)))
               (#\^ (tag :inverted (rest-of c)))
               (#\/ (tag :close (let ((r (rest-of c)))
                                  (if (and (plusp (length r)) (char= (char r 0) #\*))
                                      (concatenate 'string "*" (rest-of r))
                                      r))))
               (#\$ (tag :block (rest-of c)))
               ((#\> #\<)
                (let ((kind (if (char= (char c 0) #\>) :partial :parent))
                      (r (rest-of c)))
                  (if (and (plusp (length r)) (char= (char r 0) #\*))
                      (tag kind (rest-of r) t)
                      (tag kind r))))
               (t (tag :var c))))))))

(defun scan (source name &key (open "{{") (close "}}"))
  "SOURCE's tokens, starting with the delimiters OPEN and CLOSE. Unclosed
tags and bad set-delimiter tags: TEMPLATE-SYNTAX-ERROR at the tag's line."
  (let ((starts (line-starts source))
        (n (length source))
        (pos 0)
        (tokens '()))
    (loop
      (let ((tag (search open source :start2 pos)))
        (setf tokens (revappend (text-tokens source pos (or tag n) starts) tokens))
        (unless tag (return))
        (multiple-value-bind (line column) (line-column starts tag)
          (let* ((after (+ tag (length open)))
                 (triple (and (string= open "{{") (string= close "}}")
                              (< after n) (char= (char source after) #\{)))
                 (closer (if triple "}}}" close))
                 (content-start (if triple (1+ after) after))
                 (stop (search closer source :start2 content-start)))
            (unless stop
              (mustache-syntax-error name line column "unclosed tag ~S"
                                     (subseq source tag (min n (+ tag 24)))))
            (let ((token (make-tag (subseq source content-start stop) triple
                                   open close name line column)))
              (setf (token-start token) tag
                    (token-end token) (+ stop (length closer)))
              (when (eq (token-kind token) :delimiters)
                (setf open (token-open token)
                      close (token-close token)))
              (push token tokens)
              (setf pos (token-end token)))))))
    (nreverse tokens)))

;;; ---- standalone lines ----

(defparameter +standalone-kinds+
  '(:section :inverted :close :comment :delimiters :partial :parent :block)
  "Tags that may stand alone on a line.")

(defun mark-parent-closes (tokens)
  "Set TOKEN-CLOSES-PARENT on close tags that close a parent."
  (let ((stack '()))
    (dolist (token tokens)
      (case (token-kind token)
        ((:section :inverted :parent :block) (push token stack))
        (:close (let ((open (pop stack)))
                  (when (and open (eq (token-kind open) :parent))
                    (setf (token-closes-parent token) t))))))))

(defun line-end-blank-p (string)
  "Is STRING blanks, then perhaps a line ending?"
  (let ((end (length string)))
    (when (and (plusp end) (char= (char string (1- end)) #\Newline))
      (decf end)
      (when (and (plusp end) (char= (char string (1- end)) #\Return))
        (decf end)))
    (every #'blank-char-p (subseq string 0 end))))

(defun standalone-line-p (line)
  "Is LINE (its tokens) a standalone line?"
  (let ((tags (remove :text line :key #'token-kind)))
    (and tags
         (every (lambda (tag) (member (token-kind tag) +standalone-kinds+)) tags)
         (<= (count-if-not (lambda (tag) (or (eq (token-kind tag) :parent)
                                              (token-closes-parent tag)))
                           tags)
             1)
         (every (lambda (token) (or (not (eq (token-kind token) :text))
                                    (line-end-blank-p (token-text token))))
                line))))

(defun strip-standalone (tokens)
  "TOKENS without the blanks and line endings of standalone lines."
  (mark-parent-closes tokens)
  (let ((out '())
        (line '()))
    (flet ((flush ()
             (let ((line (reverse line)))
               (if (standalone-line-p line)
                   (let ((indent (if (eq (token-kind (first line)) :text)
                                     (token-text (first line))
                                     "")))
                     (dolist (token line)
                       (unless (eq (token-kind token) :text)
                         (setf (token-standalone token) t
                               (token-indent token) indent)
                         (push token out))))
                   (dolist (token line) (push token out))))))
      (dolist (token tokens)
        (push token line)
        (when (and (eq (token-kind token) :text)
                   (let ((text (token-text token)))
                     (and (plusp (length text))
                          (char= (char text (1- (length text))) #\Newline))))
          (flush)
          (setf line '())))
      (flush))
    (nreverse out)))
