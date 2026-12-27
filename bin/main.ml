open Rostfri

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> Ok text
  | exception Sys_error why -> Error why

let () =
  if Sys.getenv_opt "FORMAT" <> None then
    List.iter (fun path ->
      match Format.format (Result.get_ok (read path)) with
      | Ok text -> print_string text
      | Error _ -> print_endline "error") (List.tl (Array.to_list Sys.argv))
  else
  List.iter
    (fun path ->
      let show sources errors = List.iter (fun e -> print_string (Diagnostic.render sources e)) errors in
      match Program.read ~read path with
      | sources, Ok program ->
          let c, roots = Checker.everything program in
          let errors = Report.all c roots in
          show sources errors;
          if Sys.getenv_opt "TYPES" <> None then
            let file = List.nth program.order (List.length program.order - 1) in
            print_string
              (Shown.write ~mark:(fun t -> "«" ^ t ^ "»") ~paint:Diagnostic.plain sources.(file) file (Shown.inserts c file))
          else if errors = [] then print_endline ("ok " ^ path)
      | sources, Error errors -> show sources errors)
    (List.tl (Array.to_list Sys.argv))
