# avro-protocol

CLOS **Avro** binary encode/decode for [cl-stack](https://github.com/egao1980/cl-stack). Writer schema is required; reader schema is optional (resolution + defaults). Implements [`serdes-protocol`](https://github.com/egao1980/serdes-protocol) `:avro`.

`schema-protocol-avro` implements [`schema-protocol`](https://github.com/egao1980/schema-protocol) `:avro` (`defschema` ↔ Avro JSON schema tree).

OCI **0.3.3** — `ghcr.io/egao1980/cl-systems/avro-protocol:0.3.3` · `schema-protocol-avro:0.1.4` (needs avro-protocol 0.2.0). No own avro-protocol 0.1.1/0.1.2: those tags hold old schema-protocol-avro images.

**0.3.3:** text goes through [`encoding-protocol`](https://github.com/egao1980/encoding-protocol), so ABCL reads and writes code points past U+FFFF (#22). Ill-formed UTF-8 signals `avro-decode-error`, half a surrogate pair `avro-encode-error`; before, Babel's errors came through and the half pair was written.

**0.3.2:** `float` and `double` work on CCL and ABCL too (#18), NaN payloads included. A number too large for the type signals `avro-encode-error`; before, SBCL let the `floating-point-overflow` through.

**0.3.0:** fixes from the 2026-12-17 review.
- Union branches are matched by name: a union of two records decodes each record (#11).
- A record field that is present with `false` / NIL, `0`, `""` or an empty array is written as is; the default only fills an absent key (#12).
- `int` / `long` out of 32 / 64 bits signal `avro-encode-error`; a bad enum index, a negative length, a varint past 64 bits signal `avro-decode-error` (#13).
- Schema resolution follows the spec: promotion table, record / enum / fixed names and aliases, field aliases, an error for a reader field with no value and no default, for an enum symbol the reader lacks (no default), and for a type that does not resolve (#13).
- Block counts are checked against the input left before items are read; items that take no bytes are capped per decode by `*avro-max-zero-size-items*` (default 1,000,000) (#14).
- Nesting deeper than `*avro-max-depth*` (default 1000) signals `avro-decode-error` (#15). NIL turns either limit off.
- Tests compare 32 cases with frozen fastavro output, 5 of them resolution errors.

**0.2.0:** schema JSON is read with [`json-protocol`](https://github.com/egao1980/json-protocol), so `\uXXXX` surrogate pairs in docs and defaults join to one code point. Bad schema JSON signals `avro-schema-error`. Field defaults follow the Avro spec: a `bytes` / `fixed` default is a string whose code points 0–255 are the bytes, a `float` / `double` default may be any JSON number, a union default matches its first branch. Tests compare 16 cases against frozen fastavro output (`tools/gen-avro-reference.py`).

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
