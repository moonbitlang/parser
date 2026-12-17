# Repository corpus tests

These tests parse every `.mbt` file in a repository with Handrolled, MoonYacc,
and untyped CST (including lowering). For valid sources, all parsers must
produce no diagnostics and equivalent ASTs, including source locations.
The corpus includes test and generated sources, excluding `.git`, `.mooncakes`,
`_build`, `target`, and `node_modules` directories.

Before parsing, the test splits each file at lines starting with `///|` in
column one. Each marker stays with the following block. Text before the first
marker is parsed separately, and files without markers are parsed whole.
The three parsers process one block at a time. This limits peak memory but
leaves interactions across block boundaries, such as semicolon insertion and
docstring attachment, outside the scope of this test.

Within a block, the test compares declarations in source order, building JSON
for one declaration at a time. Diagnostics use original file coordinates.
AST mismatch reports include the block's starting line and Unicode scalar
offset in the file. JSON locations and declaration numbers are relative to
the block, starting at 1.

External corpus tests are skipped by default. From the parser repository root,
run one checkout with:

```bash
REPO_ROOT=/path/to/core REPO_NAME=moonbitlang/core \
  moon test test/repo_test --target native --release --include-skipped
```

`REPO_ROOT` is required and must contain at least one `.mbt` file. `REPO_NAME` is
an optional label for logs; it defaults to `REPO_ROOT`. Check out submodules
recursively when preparing a corpus.

Stable and nightly CI each check the default branch of every repository below
and log the actual commit and submodule revisions.

| Owner | Repositories |
| --- | --- |
| `moonbitlang` | `openseek`, `core`, `x`, `typst.mbt`, `office.mbt`, `async`, `moonyacc`, `moonhub`, `mooncakes.io`, `hol-light.mbt` |
| `moonbit-community` | `proton`, `mermaid.mbt` |

Proton's [query directory fixture](https://github.com/moonbit-community/proton/blob/f0eab63966102a6bf051874d14ecdb518758d94d/scripts/fixtures/query_directory/main.mbt#L30-L35)
uses commas between two match arms. For that exact snippet at that path, the
test checks the diagnostic messages and spans. MoonYacc stops at the first
comma, while Handrolled and CST report both. Once upstream fixes the snippet,
the block automatically returns to the normal AST comparison.
