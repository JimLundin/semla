open! Rostfri

let usage =
  {|How to use rostfri:
    rostfri run FILE                run a program
    rostfri test FILES              run the functions whose name starts with `test_`
    rostfri check FILES             say what is wrong, without running anything
    rostfri types FILES             show a file with all types that were worked out
    rostfri format [--check] FILES  put files in the standard layout, or only name those that aren't
    rostfri tree FILES              show how a file is read
    rostfri wasm FILE               make a wasm file of a program, next to it, and say what is in it|}

(** What is wrong, in these files. *)
exception Mistakes of Source.t array * Diagnostic.t list

let mistakes files errors = raise (Mistakes (files, errors))

let paint_for channel =
  if Color.wanted ~is_terminal:(Unix.isatty (Unix.descr_of_out_channel channel)) then Some (Color.paint ()) else None

let show ?paint files errors = String.concat "\n" (List.map (Diagnostic.render ?paint files) errors)

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text when String.is_valid_utf_8 text -> Ok text
  | _ -> Error "this is not a text"
  | exception Sys_error why -> Error (Outside.reason_of path why)

let checked ?only_main path =
  match Program.read ~read path with
  | files, Error errors -> mistakes files errors
  | files, Ok program ->
      let checker, roots = Checker.everything ?only_main program in
      (files, program, checker, Report.all checker roots)

let without_mistakes path =
  match checked path with files, program, _, [] -> (files, program) | files, _, _, errors -> mistakes files errors

(* Each command gives whether all is as it should be. *)

let check path =
  let (_ : Source.t array * Program.t) = without_mistakes path in
  true

let run path =
  let files, program = without_mistakes path in
  match Interpreter.run program (Outside.world ()) with Ok () -> true | Error error -> mistakes files [ error ]

let test path =
  let files, program = without_mistakes path in
  let one (name, outcome) =
    let is_good = Result.is_ok outcome in
    Printf.printf "%s %s: %s\n" path name (if is_good then "ok" else "failed");
    Result.iter_error (fun error -> print_string (show ?paint:(paint_for stdout) files [ error ])) outcome;
    is_good
  in
  match Interpreter.test program (Outside.world ()) with
  | Ok outcomes -> List.for_all Fun.id (List.map one outcomes)
  | Error error -> mistakes files [ error ]

(** Shows the types also when there are mistakes, since they help to find them. *)
let types path =
  let files, program, checker, errors = checked path in
  let file = Must.last program.order ~why:"a program has a file" in
  let paint = paint_for stdout in
  let mark text = if paint = None then "«" ^ text ^ "»" else "\027[2;3m" ^ text ^ "\027[22;23m" in
  let paint = Option.value paint ~default:Diagnostic.plain in
  print_string (Shown.write ~mark ~paint files.(file) file (Shown.inserts checker file));
  if errors <> [] then mistakes files errors;
  true

(** One file by itself, without those that it imports. *)
let read_alone path =
  match read path with
  | Ok text -> text
  | Error why ->
      let place : Source.place = { file = 0; start = 0; stop = 0 } in
      mistakes [| { name = path; text = "" } |] [ Diagnostic.make place ("this file can't be read: " ^ why) ]

let format ~only_check path =
  let text = read_alone path in
  match Format.format text with
  | Error errors -> mistakes [| { name = path; text } |] errors
  | Ok formatted when formatted = text -> true
  | Ok formatted -> (
      match if only_check then Ok () else Outside.write_file path formatted with
      | Ok () ->
          print_endline path;
          not only_check
      | Error why ->
          prerr_endline (Printf.sprintf "error: can't write %s: %s" path why);
          false)

let tree path =
  let text = read_alone path in
  match Parser.read ~file:0 ~ids:(ref 0) text with
  | Ok { items; _ } ->
      print_endline (Tree.show items);
      true
  | Error errors -> mistakes [| { name = path; text } |] errors

let feature : Wasm.feature -> string = function
  | Garbage_collection -> "garbage collection"
  | Tail_calls -> "tail calls"
  | Exceptions -> "exceptions"
  | Stack_switching -> "stack switching (experimental)"
  | Texts -> "stringref"

let wasm path =
  let files, _, checker, errors = checked ~only_main:true path in
  if errors <> [] then mistakes files errors;
  match To_wasm.program checker with
  | Error error -> mistakes files [ error ]
  | Ok made -> (
      let bytes, parts = Wasm.bytes made in
      let goal = Filename.remove_extension path ^ ".wasm" in
      match Outside.write_file goal bytes with
      | Ok () ->
          Printf.printf "%s: %d bytes\n" goal (String.length bytes);
          List.iter (fun (part, size) -> Printf.printf "  %4d  %s\n" size part) parts;
          let features = List.map feature (Wasm.features made) in
          if features <> [] then Printf.printf "It needs %s.\n" (String.concat ", " features);
          true
      | Error why ->
          prerr_endline (Printf.sprintf "error: can't write %s: %s" goal why);
          false)

(* The only place where the program ends by itself. *)
let[@alert "-banned"] () =
  let command =
    match List.drop 1 (Array.to_list Sys.argv) with
    | [ "run"; file ] -> Some (run, [ file ])
    | "test" :: files -> Some (test, files)
    | "check" :: files -> Some (check, files)
    | "types" :: files -> Some (types, files)
    | "format" :: "--check" :: files -> Some (format ~only_check:true, files)
    | "format" :: files -> Some (format ~only_check:false, files)
    | "tree" :: files -> Some (tree, files)
    | [ "wasm"; file ] -> Some (wasm, [ file ])
    | _ -> None
  in
  match command with
  | None | Some (_, []) ->
      prerr_endline usage;
      exit 2
  | Some (act, files) ->
      let one file =
        try act file
        with Mistakes (files, errors) ->
          flush stdout;
          prerr_string (show ?paint:(paint_for stderr) files errors);
          false
      in
      if not (List.for_all Fun.id (List.map one files)) then exit 1
