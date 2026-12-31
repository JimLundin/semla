(* Goes through a file with small programs, and prints it as it should be: under each program what comes out now.
   That is the mistakes in it, how it is formatted, how it is read, which colors it has, or what it prints. *)

open! Semla

let split_at line lines =
  let rec go before = function
    | [] -> (List.rev before, [])
    | l :: rest when line l -> (List.rev before, l :: rest)
    | l :: rest -> go (l :: before) rest
  in
  go [] lines

let rec programs = function
  | [] -> []
  | name :: rest ->
      let this, rest = split_at (String.starts_with ~prefix:"--- ") rest in
      (name, fst (split_at (( = ) ">>>") this)) :: programs rest

let rec without_end = function "" :: rest -> without_end rest | lines -> lines
let trim lines = List.rev (without_end (List.rev lines))
let is_there path = Sys.file_exists path && not (Sys.is_directory path)

(* More files stand below the first one, each after a line such as [=== stock.semla]. *)
let files lines =
  let starts_file = String.starts_with ~prefix:"=== " in
  let rec go name lines =
    let this, rest = split_at starts_file lines in
    let has text = List.exists (fun line -> Built_in.find line text 0 <> None) this in
    let prints = has "Print!(" && not (has "Print!:" || has "terminal") in
    (* At the end, so that the lines keep their numbers. *)
    let text = String.concat "\n" (if prints then this @ [ "from terminal import Print!" ] else this) ^ "\n" in
    (name, text) :: (match rest with next :: rest -> go (String.sub next 4 (String.length next - 4)) rest | [] -> [])
  in
  go "main.semla" lines

let read files path =
  let program = Filename.concat "programs" path in
  match List.assoc_opt path files with
  | Some text -> Ok text
  | None when is_there program -> Ok (In_channel.with_open_bin program In_channel.input_all)
  | None -> Error "no such file"

let checked lines =
  match Program.read ~read:(read (files lines)) "main.semla" with
  | sources, Error errors -> (sources, Error errors)
  | sources, Ok program -> (
      let checker, roots = Checker.everything program in
      match Report.all checker roots with [] -> (sources, Ok program) | errors -> (sources, Error errors))

let say sources = List.concat_map (Diagnostic.in_lines ~file:"main.semla" sources)
let mistakes lines = match checked lines with _, Ok _ -> [] | sources, Error errors -> say sources errors

(* What it prints, also up to a mistake that only shows when it runs. *)
let printed lines =
  match checked lines with
  | sources, Error errors -> "It has mistakes:" :: say sources errors
  | sources, Ok program ->
      let world, output = Made_up.world () in
      let outcome = Interpreter.run program world in
      let stopped = match outcome with Ok () -> [] | Error error -> "It stops:" :: say sources [ error ] in
      trim (String.split_on_char '\n' (Buffer.contents output)) @ stopped

(* Every piece with a color stands in [< >], after the first letters of the color. *)
let colored lines =
  let text = String.concat "\n" lines in
  let named : Color.t -> string = function
    | Comment -> "com"
    | Keyword -> "key"
    | Type -> "typ"
    | Function -> "fun"
    | Text -> "txt"
    | Number -> "num"
  in
  let piece (at, pieces) ((place : Source.place), color) =
    let between = String.sub text at (place.start - at) in
    (place.stop, Printf.sprintf "<%s %s>" (named color) (Source.slice text place) :: between :: pieces)
  in
  let at, pieces = List.fold_left piece (0, []) (Color.all text) in
  String.concat "" (List.rev pieces) ^ String.sub text at (String.length text - at) |> String.split_on_char '\n'

let in_lines text errors =
  List.concat_map (Diagnostic.in_lines ~file:"main.semla" [| { Source.name = "main.semla"; text } |]) errors

let formatted lines =
  let text = String.concat "\n" lines ^ "\n" in
  match Format.format text with
  | Ok text -> trim (String.split_on_char '\n' text)
  | Error errors -> in_lines text errors

(* Here every line is a program of its own. *)
let trees lines =
  let one line =
    let text = "x = " ^ line in
    match Parser.read ~file:0 ~ids:(ref 0) text with
    | Ok { items = [ { item = Value (_, value); _ } ]; _ } -> [ Tree.expr value ]
    | Ok { items; _ } -> [ Tree.show items ]
    | Error errors -> in_lines text errors
  in
  List.concat_map (fun line -> line :: List.map (( ^ ) "    ") (one line)) lines

let () =
  let file = Sys.argv.(1) in
  let result =
    match Filename.basename file with
    | "mistakes.txt" -> mistakes
    | "layout.txt" -> formatted
    | "trees.txt" -> trees
    | "colors.txt" -> colored
    | _ -> printed
  in
  let start, rest =
    In_channel.with_open_bin file In_channel.input_all
    |> String.split_on_char '\n'
    |> split_at (String.starts_with ~prefix:"--- ")
  in
  let show (name, lines) =
    let lines = trim lines in
    String.concat "\n" ((name :: lines) @ (">>>" :: result lines))
  in
  print_endline (String.concat "\n\n" (String.concat "\n" (trim start) :: List.map show (programs rest)))
