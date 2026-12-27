open Rostfri

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> Ok text
  | exception Sys_error why -> Error why

let () =
  List.iter
    (fun path ->
      let show sources errors = List.iter (fun e -> print_string (Diagnostic.render sources e)) errors in
      match Program.read ~read path with
      | sources, Ok program ->
          let c, roots = Checker.everything program in
          let errors = Report.all c roots in
          show sources errors;
          if errors = [] then print_endline ("ok " ^ path)
      | sources, Error errors -> show sources errors)
    (List.tl (Array.to_list Sys.argv))
