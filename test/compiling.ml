(* Makes wasm of every program, and shows how large it is and what it needs, or why it can't be made. *)

open Rostfri

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> Ok text
  | exception Sys_error _ -> Error "there is no such file"

let feature : Wasm.feature -> string = function
  | Garbage_collection -> "garbage collection"
  | Tail_calls -> "tail calls"
  | Exceptions -> "exceptions"
  | Stack_switching -> "stack switching"
  | Text_functions -> "texts"

let made path =
  let show sources errors = String.concat "" (List.map (Diagnostic.render sources) errors) in
  match Program.read ~read path with
  | sources, Error errors -> show sources errors
  | sources, Ok program -> (
      let checker, roots = Checker.everything program in
      match (Report.all checker roots, To_wasm.program checker) with
      | (_ :: _ as errors), _ -> show sources errors
      | [], Error error -> show sources [ error ]
      | [], Ok made ->
          let bytes, _ = Wasm.bytes made in
          let features = List.map feature (Wasm.features made) in
          Printf.sprintf "%s\n" (String.concat ", " (Printf.sprintf "%d bytes" (String.length bytes) :: features)))

let () =
  let one path = Printf.printf "--- %s\n%s\n" path (made path) in
  List.iter one (List.drop 1 (Array.to_list Sys.argv))
