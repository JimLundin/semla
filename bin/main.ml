open Rostfri

let () =
  let files = List.tl (Array.to_list Sys.argv) in
  List.iteri
    (fun file name ->
      let text = In_channel.with_open_bin name In_channel.input_all in
      match Parser.read ~file ~ids:(ref 0) text with
      | Ok p -> if Sys.getenv_opt "TREE" <> None then List.iter (fun i -> print_endline (Tree.item i)) p.items else Printf.printf "ok %s\n" name
      | Error errors ->
          List.iter
            (fun (e : Diagnostic.t) ->
              let line, column = Source.position text e.place.start in
              Printf.printf "%s:%d:%d %s (%s)\n" name line column e.message (Option.value e.help ~default:""))
            errors)
    files
