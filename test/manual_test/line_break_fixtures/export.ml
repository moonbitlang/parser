let read_all path =
  let ic = open_in_bin path in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic; s

let () =
  let source = read_all Sys.argv.(1) in
  let local = Local_diagnostics.make () in
  let tokens = Lex_unicode_lex.tokens_of_string ~name:"case.mbt"
      ~diagnostics:local ~keep_comment_and_newline:true source in
  let global = Diagnostics.make () in
  let pos : Lexing.position = { pos_fname = "case.mbt"; pos_lnum = 0; pos_column = 0 } in
  Local_diagnostics.add_to_global ~base:(Loc.to_base_pos ~pkg:"" pos) local global ~warn_list:None;
  let errors = ref [] in
  Diagnostics.iter_reports global (fun ~is_error ~is_overlapping:_ report ->
    if is_error then errors := `Assoc ["loc", `String (Loc.loc_range_string_no_filename report.loc);
                                      "msg", `String (let prefix = "Lexing error: " in let n = String.length prefix in if String.starts_with ~prefix report.message then String.sub report.message n (String.length report.message - n) else report.message)] :: !errors);
  let json = `Assoc ["source", `String source;
                     "tokens", Yojson.Safe.from_string (Token2json.triples2json tokens);
                     "errors", `List (List.rev !errors)] in
  print_endline (Yojson.Safe.to_string json)
