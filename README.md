# template-backend-mustache

Mustache front end for [template-protocol](https://github.com/egao1980/template-protocol)
(milestone T3 of the cl-stack template brief).

Status: contract only. `tests/` holds the sealed test suite; `src/` is a stub.

- Loading the system registers the syntax `:mustache` (file extension `mustache`).
- Mustache source becomes template-protocol IR: `:text`, `:value` and control
  ops only. No HTML knowledge; Mustache's own escaping (`& < > "`).
- Goal: [mustache/spec](https://github.com/mustache/spec) v1.4.3 green, optional
  modules included (`~dynamic-names`, `~inheritance`, `~lambdas`), compiled and
  interpreted. Partials come through the environment's loader.

```lisp
(asdf:load-system "template-backend-mustache")
(template-protocol:render-string :mustache "Hello, {{name}}!"
                                 (let ((h (make-hash-table :test 'equal)))
                                   (setf (gethash "name" h) "world")
                                   h))
;; => "Hello, world!"
```

## Tests

```sh
./check-feature.sh        # cl-repo test --system template-backend-mustache
```

## Licence

MIT. Test data from mustache/spec: see NOTICE.
