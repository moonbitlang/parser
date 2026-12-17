///|
fn join_path(dir : String, entry : String) -> String {
  if dir.has_suffix("/") {
    dir + entry
  } else {
    dir + "/" + entry
  }
}

///|
fn collect_mbt_files(dir : String, files : Array[String]) -> Unit raise Error {
  let entries = @fs.read_dir(dir) catch {
    err => fail("failed to read directory \{dir}: \{Repr(err)}")
  }
  for entry in entries {
    if entry != ".git" &&
      entry != ".mooncakes" &&
      entry != "_build" &&
      entry != "target" &&
      entry != "node_modules" {
      let path = join_path(dir, entry)
      if !@fs.path_exists(path) {
        if entry.has_suffix(".mbt") {
          files.push(path)
        }
        continue
      }
      let is_dir = @fs.is_dir(path) catch {
        err => fail("failed to inspect \{path}: \{Repr(err)}")
      }
      if !is_dir && entry.has_suffix(".mbt") {
        files.push(path)
      } else if is_dir {
        collect_mbt_files(path, files)
      }
    }
  }
}

///|
// Keep the marker with the following block. String slices use UTF-16 offsets,
// while lexer positions count Unicode scalars.
fn each_source_block(
  source : String,
  visit : (StringView, Int32, Int32) -> Unit raise?,
) -> Unit raise? {
  let view = source[:]
  let mut start = 0
  let mut line = 1
  let mut start_line = 1
  let mut start_offset = 0
  let mut offset = 0
  for i in 0..<view.length() {
    if !view[i].is_trailing_surrogate() {
      offset += 1
    }
    if view[i] == '\n' {
      line += 1
      if view[i + 1:].has_prefix("///|") {
        visit(view[start:i + 1], start_line, start_offset)
        start = i + 1
        start_line = line
        start_offset = offset
      }
    }
  }
  visit(view[start:], start_line, start_offset)
}

///|
fn record_diagnostics(
  failures : Array[String],
  path : String,
  parser : String,
  reports : ArrayView[@basic.Report],
  line : Int32,
  offset : Int32,
) -> Unit {
  if reports.is_empty() {
    return
  }
  fn absolute(pos : @basic.Position) -> @basic.Position {
    {
      ..pos,
      lnum: pos.lnum + line - 1,
      bol: pos.bol + offset,
      cnum: pos.cnum + offset,
    }
  }
  let adjusted : Array[@basic.Report] = reports.map(report => {
    let loc = report.loc
    { ..report, loc: { start: absolute(loc.start), end: absolute(loc.end), }, }
  })
  let rendered = @basic.show_loc.protect(String, fn() {
    Json(adjusted).stringify(indent=2)
  })
  failures.push("\{path}\nparser: \{parser}\ndiagnostics:\n\{rendered}")
}

///|
fn compare_impls(
  failures : Array[String],
  path : String,
  handrolled : @syntax.Impls,
  moonyacc : @syntax.Impls,
  cst : @syntax.Impls,
) -> Unit {
  // Keep only one declaration's JSON alive at a time, even for large files.
  @basic.show_loc.protect(String, fn() {
    for hand = handrolled, yacc = moonyacc, tree = cst, index = 1 {
      match (hand, yacc, tree) {
        (Empty, Empty, Empty) => break
        (More(h, tail=hs), More(y, tail=ys), More(c, tail=cs)) => {
          let expected = h.json_repr()
          let mut mismatch = false
          for (parser, impl_) in [("MoonYacc", y), ("untyped CST", c)] {
            let actual = impl_.json_repr()
            if expected != actual {
              failures.push(
                "\{path}\nAST mismatch at declaration #\{index}: Handrolled vs \{parser}\nHandrolled:\n\{expected.stringify(indent=2)}\n\{parser}:\n\{actual.stringify(indent=2)}",
              )
              mismatch = true
            }
          }
          if mismatch {
            break
          }
          continue hs, ys, cs, index + 1
        }
        _ => {
          failures.push(
            "\{path}\ndeclaration count mismatch: Handrolled=\{handrolled.length()}, MoonYacc=\{moonyacc.length()}, untyped CST=\{cst.length()}",
          )
          break
        }
      }
    }
  })
}

///|
test "repository comparison checks declaration counts and locations after a common prefix" {
  let (one, _) = @parser.parse_string("let x = 1")
  let (two, _) = @parser.parse_string("let x = 1\nlet y = 2")
  let (shifted, _) = @parser.parse_string("let x = 1\n\nlet y = 2")
  let failures = []
  compare_impls(failures, "test.mbt", two, two, two)
  assert_true(failures.is_empty())
  compare_impls(failures, "test.mbt", two, one, two)
  assert_eq(failures.length(), 1)
  assert_true(failures[0].contains("declaration count mismatch"))
  compare_impls(failures, "test.mbt", two, two, shifted)
  assert_eq(failures.length(), 2)
  assert_true(failures[1].contains("declaration #2: Handrolled vs untyped CST"))
}

///|
// Proton f0eab63 separates two match arms with commas. MoonYacc stops
// at the first comma, while the recovering parsers report both.
fn check_proton_commas(
  reports : ArrayView[@basic.Report],
  parser : String,
  yacc~ : Bool = false,
) -> Unit raise {
  let lines = if yacc { [31] } else { [31, 33] }
  let message = if yacc {
    "Unexpected `COMMA`."
  } else {
    "Expecting a newline or `;` here, but encountered `,`."
  }
  assert_eq(reports.length(), lines.length(), msg=parser)
  for i, report in reports {
    assert_eq(report.msg, message, msg=parser)
    assert_eq(report.loc.start.lnum, lines[i], msg=parser)
    assert_eq(report.loc.start.column(), 88, msg=parser)
    assert_eq(report.loc.end.lnum, lines[i], msg=parser)
    assert_eq(report.loc.end.column(), 89, msg=parser)
  }
}

///|
fn check_block(
  failures : Array[String],
  path : String,
  source : String,
  line : Int32,
  offset : Int32,
  proton_fixture : Bool,
) -> Bool raise {
  let (handrolled_impls, handrolled_reports) = @parser.parse_string(
    source,
    name=path,
    parser=Handrolled,
  )
  let (moonyacc_impls, moonyacc_reports) = @parser.parse_string(
    source,
    name=path,
    parser=MoonYacc,
  )
  let cst = @untyped_cst.parse_structure(source, name=path)
  let (cst_impls, lowering_reports) = cst.to_impls()
  if proton_fixture &&
    line == 1 &&
    source.contains(
      (
        #|@query.Loading(input~, ..) => @html.p(class="query-status", "Loading " + input),
        #|        @query.Failed(input~, error~, ..) =>
        #|          @html.p(class="query-error", "Cannot read " + input + ": " + error.message()),
      ),
    ) {
    check_proton_commas(handrolled_reports[:], "Handrolled")
    check_proton_commas(moonyacc_reports[:], "MoonYacc", yacc=true)
    check_proton_commas(cst.diagnostics_view(), "untyped CST")
    check_proton_commas(lowering_reports[:], "untyped CST to_impls")
    println("verified expected match arm diagnostics in \{path}")
    return false
  }
  fn record(parser : String, reports : ArrayView[@basic.Report]) -> Unit {
    record_diagnostics(failures, path, parser, reports, line, offset)
  }
  let previous = failures.length()
  record("Handrolled", handrolled_reports[:])
  record("MoonYacc", moonyacc_reports[:])
  record("untyped CST", cst.diagnostics_view())
  record("untyped CST to_impls", lowering_reports[:])
  if failures.length() == previous {
    compare_impls(
      failures,
      "\{path}:\{line} (block offset \{offset})",
      handrolled_impls,
      moonyacc_impls,
      cst_impls,
    )
  }
  true
}

///|
test "source blocks preserve markers, preambles and Unicode positions" {
  let source = "// 😀\r\n///| first\r\n  ///| nested\n///|\n///| last"
  let blocks = []
  each_source_block(source, (block, line, offset) => {
    blocks.push((block.to_owned(), line, offset))
  })
  assert_eq(blocks, [
    ("// 😀\r\n", 1, 0),
    ("///| first\r\n  ///| nested\n", 2, 6),
    ("///|\n", 4, 32),
    ("///| last", 5, 37),
  ])
}

///|
test "unmarked sources and multiple declarations in a block" {
  for source in ["", "let x = 0\nlet y = 1", "///|\nlet x = 0\nlet y = 1"] {
    let mut count = 0
    let failures = []
    each_source_block(source, (block, line, offset) => {
      count += 1
      assert_eq(block.to_owned(), source)
      assert_true(
        check_block(failures, "test.mbt", block.to_owned(), line, offset, false),
      )
    })
    assert_eq(count, 1)
    assert_true(failures.is_empty())
  }
}

///|
test "diagnostics in later blocks use original file lines" {
  let failures = []
  each_source_block("// 😀\r\n///|\r\nlet x = ,", (block, line, offset) => {
    ignore(
      check_block(failures, "bad.mbt", block.to_owned(), line, offset, false),
    )
  })
  assert_eq(failures.length(), 4)
  for failure in failures {
    assert_true(failure.contains("3:9-3:10"), msg=failure)
  }
}

///|
#skip("requires an external repository checkout")
test "repository MoonBit sources agree across all three parsers" {
  let root = @env.get_env_var("REPO_ROOT").unwrap_or_else(() => {
    fail("REPO_ROOT must point to a repository checkout")
  })
  if root.is_empty() {
    fail("REPO_ROOT must not be empty")
  }
  let name = @env.get_env_var("REPO_NAME").unwrap_or(root)
  let root_is_dir = @fs.is_dir(root) catch {
    err => fail("failed to inspect REPO_ROOT \{root}: \{Repr(err)}")
  }
  if !root_is_dir {
    fail("REPO_ROOT is not a directory: \{root}")
  }
  let files : Array[String] = []
  collect_mbt_files(root, files)
  files.sort()
  if files.is_empty() {
    fail("no .mbt files found under REPO_ROOT: \{root}")
  }
  let failures : Array[String] = []
  let mut blocks = 0
  let mut rejected = 0
  for path in files {
    let source = @fs.read_file_to_string(path) catch {
      err => fail("failed to read \{path}: \{Repr(err)}")
    }
    let proton_fixture = path ==
      join_path(root, "scripts/fixtures/query_directory/main.mbt")
    each_source_block(source, (block, line, offset) => {
      blocks += 1
      if !check_block(
          failures,
          path,
          block.to_owned(),
          line,
          offset,
          proton_fixture,
        ) {
        rejected += 1
      }
    })
  }
  if !failures.is_empty() {
    fail(
      "\{name} corpus validation failed for \{failures.length()} checks:\n\n" +
      failures.join("\n\n"),
    )
  }
  println(
    "checked \{files.length()} \{name} .mbt files: \{blocks - rejected} blocks with equivalent ASTs, \{rejected} with expected diagnostics",
  )
}
