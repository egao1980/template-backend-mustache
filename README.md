# template-backend-mustache

Mustache front end for [template-protocol](https://github.com/egao1980/template-protocol)
(milestone T3 of the cl-stack template brief).

Status: 0.3.1 (template-protocol 0.13.0, html-protocol 0.6.0), T3 done. [mustache/spec](https://github.com/mustache/spec) v1.4.3
is green, optional modules included (`~dynamic-names`, `~inheritance`,
`~lambdas`), compiled and interpreted, trusted and untrusted profiles.

- Loading the system registers the syntax `:mustache` (file extension `mustache`).
- Mustache source becomes template-protocol IR: `:text`, `:value` and control
  ops only. No HTML structure.
- `{{x}}` escapes `& < > " '` (Mustache's rule, plus `'` as `&#39;` like
  mustache.js, 0.3.0); `{{{x}}}` and `{{& x}}` do not. The values are
  html-protocol `safe-markup` / `safe-html`, so an escaping emitter
  (template-backend-html's `:html-markup`) writes them once, as is; the text
  emitter writes their string.
- Sections, inverted sections, parents and blocks nest at most
  `template-protocol:*template-nesting-limit*` deep: deeper is a
  `template-syntax-error` from the parser (0.3.0).
- Data: the template-protocol model. Mappings push as one context in a
  section: hash tables, `template-dict`, `template-namespace`, any object
  with a `template-get` method. Lists and vectors iterate. A plain alist or
  plist is a list, so `{{#x}}` loops over its entries; wrap it with
  `(template-dict alist)` to use it as a mapping.
- Output: true (`T`) prints `true`, false (`NIL`) `false`, as in JS / Ruby
  Mustache; null (`:null`) and a missing name print nothing
  (`template-value-string` on `mustache-syntax`).
- Works in any `:undefined` mode, `:strict` included: a missing Mustache
  name is a Mustache miss (`""`), never `template-undefined-error`.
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

## Changes

### 0.3.1

- template-protocol 0.13.0 (operator generics take the syntax first, template-protocol#50); tests on template-backend-html 0.7.0. No change in output.

### 0.3.0

- `'` is escaped as `&#39;` (#6).
- `{{x}}` / `{{{x}}}` values are `safe-markup` / `safe-html`: no double escaping under `:html-markup` (#6). Needs html-protocol 0.6.0.
- Section nesting is bounded in the parser by `*template-nesting-limit*`: deep nesting is a `template-syntax-error`, not a control stack exhaustion (#7). Needs template-protocol 0.11.0.

## Tests

```sh
./check-feature.sh        # cl-repo test --system template-backend-mustache
```

## Licence

MIT. Test data from mustache/spec: see NOTICE.
