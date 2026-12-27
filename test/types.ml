(* Shows programs with all types that were worked out. *)

open Rostfri

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> Ok text
  | exception Sys_error _ -> Error "no such file"

let shown path =
  match Program.read ~read path with
  | sources, Error errors -> String.concat "" (List.map (Diagnostic.render sources) errors)
  | sources, Ok program ->
      let checker, roots = Checker.everything program in
      let file = Must.last program.order ~why:"a program has a file" in
      let mark text = "«" ^ text ^ "»" in
      Shown.write ~mark ~paint:Diagnostic.plain sources.(file) file (Shown.inserts checker file)
      ^ String.concat "" (List.map (Diagnostic.render sources) (Report.all checker roots))

let () =
  let one path = Printf.printf "--- %s\n%s\n" (Filename.basename path) (shown path) in
  List.iter one (List.drop 1 (Array.to_list Sys.argv))
