"""Export pinned upstream lexer results; not needed when running MoonBit tests."""
import json
from pathlib import Path
import subprocess
import tempfile

HERE = Path(__file__).resolve().parent
UPSTREAM = HERE.parents[3] / 'ideas'
REVISION = 'fc73534c6cffa6e3092fb5c37329477b26b0562f'


def modern_ast_schema(value):
    """Apply only the source AST schema removals documented in MIGRATION.md."""
    if isinstance(value, list):
        return [modern_ast_schema(item) for item in value]
    if not isinstance(value, dict):
        return value
    kind = value.get('kind')
    children = value.get('children')
    if isinstance(children, dict):
        fields = {
            'FunDecl': ['has_error'], 'Func::Lambda': ['has_error'],
            'TraitMethodDecl': ['has_error'], 'Impl::TopImpl': ['has_error'],
            'TypeDecl': ['deriving'], 'TypeDesc::ExtensibleEnum': ['value'],
            'Expr::Try': ['catch_all'], 'Expr::TryOperator': ['kind'],
            'Expr::TemplateWriting': ['is_conditional'],
        }
        for field in fields.get(kind, []):
            children.pop(field, None)
    return {key: modern_ast_schema(item) for key, item in value.items()}


def sources():
    # The examples in upstream lib/xml/lex/test/lex_test.ml, unchanged.
    yield from [
        'a\r\n// c\r\n#|x\r\nb', '// a\rb\u2028c\nd', 'x\ry\u2029z',
        '"s\u2028t"\n#|u\rv\n#attr(w\u2028)', "'\u2028' b'\r'", 'p\r\r\nq',
        "b'\n'\nb'xy\nr", '"\\{1\r+2}"', '"\\{"x\u2028y"}"', "b'a\rb'",
    ]
    for sep in ['\n', '\r\n', '\r', '\u2028', '\u2029', '\r\r\n']:
        yield 'x' + sep + 'y'
        for prefix in ['// ', '/// ', '#attr(', '#attr.name(', '#|', '$|']:
            yield prefix + '😀' + sep + 'tail\nlet after = 1'
        for prefix in ['', 'b', 're', 'reb']:
            yield prefix + '"😀' + sep + 'tail"\nlet after = 1'
        for atom in ['1', '{1', '"😀', 'b"😀', 're"😀', 'reb"😀', "'", "b'", '"\\{1']:
            yield '"\\{' + atom + sep + '+2}"\nlet after = 1'
        yield "'" + sep + "'"
        yield "b'" + sep + "'"
        yield "b'😀" + sep + "tail'\nlet after = 1"
        # First-pass scans of line-oriented text inside interpolation.
        for prefix in ['// ', '#attr(', '#|', '$|']:
            yield '"\\{' + prefix + '😀' + sep + 'tail}\nlet after = 1'
    for prefix in ['', 'b', 're', 'reb']:
        for content in ['', 'abc', '\\n\\r\\u2028\\u{2029}\\x00\\o377', 'a\\"b\\\\c']:
            yield prefix + '"' + content + '"'
        yield prefix + '"'
        yield prefix + '"😀'
        yield prefix + '"\\{'
        yield prefix + '"\\{{1'
    yield from ["b'", "b'xy", "b'😀'", "b'\\n'", "'\\r'", "b'\\r'", '"\\{b"\\{"}"}"}"']


def main():
    # The build may contain later unrelated upstream changes, but all code used
    # for these exports must still match the selected revision.
    for directory in ['lib/xml/lex', 'lib/xml/token_serde']:
        subprocess.run(['git', '-C', str(UPSTREAM), 'diff', '--exit-code', REVISION, '--', directory], check=True)
    root = UPSTREAM / '_build/default/lib'
    libraries = [
        'thirdparty/moon_sexp_conv/moon_sexp_conv', 'wexp/wexp', 'basic/basic_common',
        'basic/native/basic_utf8_decode_native', 'basic/basic', 'xml/computil/xml_computil',
        'xml/lex/xml_lexing', 'xml/token_serde/xml_token_serde',
    ]
    with tempfile.TemporaryDirectory(prefix='parser-line-break-export-') as temp:
        temp = Path(temp)
        includes = []
        for library in libraries:
            p = root / library
            includes += ['-I', str(p.parent)]
            for kind in ['byte', 'native']:
                obj = p.parent / ('.' + p.name + '.objs') / kind
                if obj.exists():
                    includes += ['-I', str(obj)]
        oracle = temp / 'export.ml'
        oracle.write_bytes((HERE / 'export.ml').read_bytes())
        exe = temp / 'export'
        subprocess.run(['ocamlfind', 'ocamlopt', '-linkpkg', '-package', 'num,yojson,unix'] +
                       includes + [str(root / (p + '.cmxa')) for p in libraries] +
                       [str(oracle), '-o', str(exe)], check=True)
        cases = list(dict.fromkeys(sources()))
        # Re-export the previous reb differential corpus when supplied. Its
        # checked-in cases are also retained on subsequent exports.
        previous = HERE / 'previous_cases.json'
        if previous.exists():
            cases += [s for s in json.loads(previous.read_text()) if s not in cases]
        rows = []
        valid = []
        for source in cases:
            path = temp / 'case.mbt'
            path.write_bytes(source.encode())
            row = json.loads(subprocess.check_output([str(exe), str(path)], text=True))
            row['errors'].sort(key=lambda r: (r['loc'], r['msg']))
            rows.append(row)
            if previous.exists() and source in json.loads(previous.read_text()) and not row['errors']:
                ast = json.loads(subprocess.check_output([
                    str(UPSTREAM / '_build/default/bin/moon_objinfo.exe'), '-dump-ast', str(path)
                ], text=True))
                if not ast['has_parse_error'] and not ast['has_deprecated_syntax']:
                    formatted = subprocess.check_output([
                        str(UPSTREAM / '_build/default/bin/moonfmt_main.exe'), str(path)
                    ], text=True)
                    valid.append({'source': source, 'impls': modern_ast_schema(ast['impls']), 'formatted': formatted})
        (HERE / 'expected.json').write_text('[\n' + ',\n'.join(json.dumps(r, ensure_ascii=True) for r in rows) + '\n]\n')
        (HERE / 'previous_valid.json').write_text('[\n' + ',\n'.join(json.dumps(r, ensure_ascii=True) for r in valid) + '\n]\n')
        print(f'Exported {len(rows)} lexer cases and {len(valid)} valid AST/format cases from {REVISION}')


if __name__ == '__main__':
    main()
