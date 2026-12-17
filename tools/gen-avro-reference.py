"""Freeze fastavro reference output for avro-protocol tests.

    uv run --with fastavro python tools/gen-avro-reference.py > tests/fixtures/avro-reference.json

fastavro, not the Apache `avro` package: avro 1.12 writes bytes/fixed
defaults as UTF-8 and rejects an int default for a double field; the spec
says ISO-8859-1 code points and any JSON number.

Each case: writer schema (JSON text, escapes kept as written), optional
reader schema, datum (JSON), and
  hex          = datum written with the writer schema
  resolved_hex = that read back with the reader schema (defaults filled in),
                 written again with the reader schema
  error        = instead of resolved_hex: fastavro's resolution error name
"""

import io
import json
import sys

import fastavro

CASES = [
    # Astral-plane strings: \uXXXX surrogate pairs in defaults and docs.
    ("string-default-surrogate-pair",
     r'{"type":"record","name":"U","fields":[{"name":"id","type":"int"}]}',
     r'{"type":"record","name":"U","fields":[{"name":"id","type":"int"},'
     r'{"name":"nick","type":"string","default":"😀"}]}',
     {"id": 3}),
    ("string-default-escaped-pair",
     r'{"type":"record","name":"V","fields":[]}',
     r'{"type":"record","name":"V","doc":"\ud83d\ude00","fields":'
     r'[{"name":"s","type":"string","default":"\ud83d\ude00 \ud834\udd1e"}]}',
     {}),
    ("doc-surrogate-pair",
     r'{"type":"record","name":"D","doc":"smile 😀","fields":'
     r'[{"name":"s","type":"string","doc":"clef 𝄞"}]}',
     None,
     {"s": "aé中\U0001F600\U0001D11E"}),
    ("map-default-astral",
     r'{"type":"record","name":"M","fields":[]}',
     r'{"type":"record","name":"M","fields":[{"name":"m","type":'
     r'{"type":"map","values":"string"},"default":{"k":"𝄞 x"}}]}',
     {}),
    ("array-default-astral",
     r'{"type":"record","name":"A","fields":[]}',
     r'{"type":"record","name":"A","fields":[{"name":"a","type":'
     r'{"type":"array","items":"string"},"default":["😀","é",""]}]}',
     {}),
    ("string-default-escapes",
     r'{"type":"record","name":"E","fields":[]}',
     r'{"type":"record","name":"E","fields":[{"name":"e","type":"string",'
     r'"default":"q\" b\\ s\/ \b\f\n\r\t \u0000 ÿ ￿"}]}',
     {}),
    # bytes / fixed defaults: JSON strings, code points 0-255 are the bytes.
    ("bytes-default-latin1",
     r'{"type":"record","name":"B","fields":[]}',
     r'{"type":"record","name":"B","fields":[{"name":"b","type":"bytes",'
     r'"default":"ÿ\u0000a\u0080"}]}',
     {}),
    ("fixed-default-latin1",
     r'{"type":"record","name":"F","fields":[]}',
     r'{"type":"record","name":"F","fields":[{"name":"f","type":'
     r'{"type":"fixed","name":"F2","size":3},"default":"«Íz"}]}',
     {}),
    # Numbers: exact big longs, ints as double defaults, float defaults.
    ("long-default-past-double",
     r'{"type":"record","name":"L","fields":[]}',
     r'{"type":"record","name":"L","fields":[{"name":"l","type":"long",'
     r'"default":9007199254740993}]}',
     {}),
    ("long-datum-extremes",
     r'{"type":"array","items":"long"}',
     None,
     [9223372036854775807, -9223372036854775808, 0, -1]),
    ("double-default-from-int",
     r'{"type":"record","name":"N","fields":[]}',
     r'{"type":"record","name":"N","fields":[{"name":"d","type":"double","default":1},'
     r'{"name":"f","type":"float","default":2.5},'
     r'{"name":"g","type":"double","default":-1.5e-3}]}',
     {}),
    # Unions, enums, nested records.
    ("union-null-default",
     r'{"type":"record","name":"O","fields":[]}',
     r'{"type":"record","name":"O","fields":[{"name":"o","type":["null","string"],"default":null}]}',
     {}),
    ("enum-default",
     r'{"type":"record","name":"C","fields":[]}',
     r'{"type":"record","name":"C","fields":[{"name":"c","type":'
     r'{"type":"enum","name":"Col","symbols":["RED","GREEN"]},"default":"GREEN"}]}',
     {}),
    ("record-default",
     r'{"type":"record","name":"R","fields":[]}',
     r'{"type":"record","name":"R","fields":[{"name":"p","type":{"type":"record",'
     r'"name":"P","fields":[{"name":"x","type":"int"},{"name":"t","type":"string"}]},'
     r'"default":{"x":7,"t":"😀"}}]}',
     {}),
    ("duplicate-key-last-wins",
     r'{"type":"record","name":"K","fields":[]}',
     r'{"type":"record","name":"K","fields":[{"name":"k","type":"string",'
     r'"default":"first","default":"last"}]}',
     {}),
    ("whitespace-and-nesting",
     ' { "type" : "array" ,\n\t"items" : { "type" : "map" , "values" : [ "null" , "double" ] } } ',
     None,
     [{"a": 1.5, "b": None}, {}]),
    # Unions with two record branches, picked and resolved by name.
    ("union-two-records-first",
     r'[{"type":"record","name":"A","fields":[{"name":"x","type":"int"}]},'
     r'{"type":"record","name":"B","fields":[{"name":"y","type":"string"}]}]',
     None,
     {"x": 7}),
    ("union-two-records-second",
     r'[{"type":"record","name":"A","fields":[{"name":"x","type":"int"}]},'
     r'{"type":"record","name":"B","fields":[{"name":"y","type":"string"}]}]',
     None,
     {"y": "hi"}),
    ("union-two-records-reader-first",
     r'[{"type":"record","name":"A","fields":[{"name":"x","type":"int"}]},'
     r'{"type":"record","name":"B","fields":[{"name":"y","type":"string"}]}]',
     r'[{"type":"record","name":"B","fields":[{"name":"y","type":"string"},'
     r'{"name":"z","type":"int","default":5}]},'
     r'{"type":"record","name":"A","fields":[{"name":"x","type":"long"}]}]',
     {"x": 7}),
    ("union-two-records-reader-second",
     r'[{"type":"record","name":"A","fields":[{"name":"x","type":"int"}]},'
     r'{"type":"record","name":"B","fields":[{"name":"y","type":"string"}]}]',
     r'[{"type":"record","name":"B","fields":[{"name":"y","type":"string"},'
     r'{"name":"z","type":"int","default":5}]},'
     r'{"type":"record","name":"A","fields":[{"name":"x","type":"long"}]}]',
     {"y": "hi"}),
    ("writer-union-reader-plain", r'["null","int"]', r'"long"', 3),
    ("plain-writer-reader-union", r'"int"', r'["null","string","long"]', 3),
    # False-y values in fields that have other defaults.
    ("false-values-with-defaults",
     r'{"type":"record","name":"Z","fields":[{"name":"active","type":"boolean","default":true},'
     r'{"name":"n","type":"int","default":4},{"name":"s","type":"string","default":"d"},'
     r'{"name":"l","type":{"type":"array","items":"int"},"default":[1]}]}',
     None,
     {"active": False, "n": 0, "s": "", "l": []}),
    # Schema resolution: promotion, aliases, and the errors the spec asks for.
    ("promote-int-to-double", r'"int"', r'"double"', 5),
    ("field-alias",
     r'{"type":"record","name":"R","fields":[{"name":"a","type":"int"}]}',
     r'{"type":"record","name":"R","fields":[{"name":"b","type":"int","aliases":["a"]}]}',
     {"a": 1}),
    ("record-alias",
     r'{"type":"record","name":"R","fields":[{"name":"a","type":"int"}]}',
     r'{"type":"record","name":"Q","aliases":["R"],"fields":[{"name":"a","type":"int"}]}',
     {"a": 1}),
    ("enum-missing-symbol-default",
     r'{"type":"enum","name":"E","symbols":["A","B"]}',
     r'{"type":"enum","name":"E","symbols":["A","C"],"default":"C"}',
     "B"),
    ("error-string-as-int", r'"string"', r'"int"', "abc"),
    ("error-long-as-int", r'"long"', r'"int"', 5),
    ("error-reader-field-no-default",
     r'{"type":"record","name":"R","fields":[{"name":"a","type":"int"}]}',
     r'{"type":"record","name":"R","fields":[{"name":"b","type":"int"}]}',
     {"a": 1}),
    ("error-enum-missing-symbol",
     r'{"type":"enum","name":"E","symbols":["A","B"]}',
     r'{"type":"enum","name":"E","symbols":["A"]}',
     "B"),
    ("error-record-name-mismatch",
     r'{"type":"record","name":"R","fields":[{"name":"a","type":"int"}]}',
     r'{"type":"record","name":"Q","fields":[{"name":"a","type":"int"}]}',
     {"a": 1}),
]


def parse(text):
    # json.loads joins surrogate pairs; a duplicate key keeps the last value.
    return fastavro.parse_schema(json.loads(text), _write_hint=False)


def write(schema, datum):
    buf = io.BytesIO()
    fastavro.schemaless_writer(buf, schema, datum)
    return buf.getvalue()


def main():
    out = []
    for name, writer_text, reader_text, datum in CASES:
        writer = parse(writer_text)
        reader = parse(reader_text) if reader_text else writer
        octets = write(writer, datum)
        case = {"name": name, "writer": writer_text, "reader": reader_text,
                "datum": datum, "hex": octets.hex()}
        try:
            decoded = fastavro.schemaless_reader(io.BytesIO(octets), writer, reader)
            case["resolved_hex"] = write(reader, decoded).hex()
        except fastavro.read.SchemaResolutionError as e:
            case["error"] = type(e).__name__
        out.append(case)
    json.dump({"generator": "tools/gen-avro-reference.py",
               "reference": "fastavro " + fastavro.__version__,
               "cases": out},
              sys.stdout, indent=1, ensure_ascii=True)
    sys.stdout.write("\n")


if __name__ == "__main__":
    main()
