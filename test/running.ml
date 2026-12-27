(* Checks every program, runs those with a [main], and prints what each of them prints in the made-up world. *)

open Rostfri

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> Ok text
  | exception Sys_error _ -> Error "there is no such file"

let show_all sources errors = String.concat "" (List.map (Diagnostic.render sources) errors)

(* A test that goes well says nothing. *)
let failed_tests sources program =
  let world, _ = Made_up.world () in
  match Interpreter.test program world with
  | Error error -> show_all sources [ error ]
  | Ok results ->
      let one (name, outcome) =
        match outcome with
        | Ok () -> ""
        | Error error -> Printf.sprintf "%s failed\n%s" name (show_all sources [ error ])
      in
      String.concat "" (List.map one results)

let mistakes program =
  let checker, roots = Checker.everything program in
  Report.all checker roots

let output_of path =
  match Program.read ~read path with
  | sources, Error errors -> show_all sources errors
  | sources, Ok program when mistakes program <> [] -> show_all sources (mistakes program)
  | sources, Ok program when Program.Names.mem "main" (Program.main_file program).top ->
      let world, output = Made_up.world () in
      let outcome = Interpreter.run program world in
      Buffer.contents output
      ^ (match outcome with Ok () -> "" | Error error -> show_all sources [ error ])
      ^ failed_tests sources program
  | sources, Ok program -> failed_tests sources program

let () =
  let one path = Printf.printf "--- %s\n%s\n" path (output_of path) in
  List.iter one (List.drop 1 (Array.to_list Sys.argv))
