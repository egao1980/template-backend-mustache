# template-backend-mustache

Mustache front end for [template-protocol](https://github.com/egao1980/template-protocol)
(milestone T3 of the cl-stack template brief).

Status: 0.1.0, T3 done. [mustache/spec](https://github.com/mustache/spec) v1.4.3
is green, optional modules included (`~dynamic-names`, `~inheritance`,
`~lambdas`), compiled and interpreted, trusted and untrusted profiles.

- Loading the system registers the syntax `:mustache` (file extension `mustache`).
- Mustache source becomes template-protocol IR: `:text`, `:value` and control
  ops only. No HTML knowledge.
- `{{x}}` escapes `& < > "` (Mustache's own rule); `{{{x}}}` and `{{& x}}` do not.
- Data: hash tables, vectors, `T` / `NIL`, the usual template-protocol model.
- Lambdas are Lisp functions in the data. `{{f}}` calls it with no arguments;
  `{{#f}}…{{/f}}` calls it with the section's raw text. The result is
  rendered as Mustache with the current delimiters.
- Partials (`{{> name}}`) and parents (`{{< name}}`) come through the
  environment's loader, e.g. `make-string-loader`.

```lisp
(asdf:load-system "template-backend-mustache")

(let ((ctx (make-hash-table :test 'equal)))
  (setf (gethash "name" ctx) "Ann & Bob"
        (gethash "wrap" ctx) (lambda (text) (format nil "<i>~A</i>" text)))
  (template-protocol:render-string :mustache "Hello, {{name}}!" ctx)
  ;; => "Hello, Ann &amp; Bob!"
  (let ((template-protocol:*template-environment*
          (template-protocol:make-template-environment
           :loader (template-protocol:make-string-loader
                    '(("user" . "<b>{{name}}</b>"))))))
    (template-protocol:render-string
     :mustache "{{> user}} {{#wrap}}hi {{name}}{{/wrap}}" ctx)))
;; => "<b>Ann &amp; Bob</b> <i>hi Ann &amp; Bob</i>"
```

## Tests

```sh
./check-feature.sh        # cl-repo test --system template-backend-mustache
```

## Licence

MIT. Test data from mustache/spec: see NOTICE.
