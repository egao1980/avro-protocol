# avro-protocol

CLOS **Avro** binary encode/decode for [cl-stack](https://github.com/egao1980/cl-stack). Writer schema is required; reader schema is optional (resolution + defaults). Implements [`serdes-protocol`](https://github.com/egao1980/serdes-protocol) `:avro`.

`schema-protocol-avro` implements [`schema-protocol`](https://github.com/egao1980/schema-protocol) `:avro` (`defschema` ↔ Avro JSON schema tree).

OCI **0.2.0** — `ghcr.io/egao1980/cl-systems/avro-protocol:0.2.0` · `schema-protocol-avro:0.1.4` (needs avro-protocol 0.2.0). No own avro-protocol 0.1.1/0.1.2: those tags hold old schema-protocol-avro images.

**0.2.0:** schema JSON is read with [`json-protocol`](https://github.com/egao1980/json-protocol) (default backend `json-backend-jzon` ≥ 0.3.2), so `\uXXXX` surrogate pairs in docs and defaults join to one code point. Bad schema JSON signals `avro-schema-error`. Field defaults follow the Avro spec: a `bytes` / `fixed` default is a string whose code points 0–255 are the bytes, a `float` / `double` default may be any JSON number, a union default matches its first branch. Tests compare 16 cases against frozen fastavro output (`tools/gen-avro-reference.py`).

```lisp
(asdf:load-system "avro-protocol")   ; nick stack-avro; registers :avro

(let ((schema "{\"type\":\"record\",\"name\":\"User\",\"fields\":[
                 {\"name\":\"id\",\"type\":\"long\"},
                 {\"name\":\"name\",\"type\":\"string\"}]}"))
  (avro-protocol:encode '(:id 1 :name "ada") :schema schema))

(let ((avro-protocol:*avro-schema* "\"string\""))
  (serdes-protocol:encode "hi" :format :avro))

(asdf:load-system "schema-protocol-avro")
(schema-protocol:emit-schema 'user :format :avro)
(schema-protocol:avro-schema 'user)   ; same
(schema-protocol:parse-schema avro-json :format :avro)  ; → schema-class
```

Same Lisp mapping as json-protocol (`:null`, string-key hash-tables, vectors). Unions pick the first matching branch.

## License

MIT — see [LICENSE](LICENSE).
