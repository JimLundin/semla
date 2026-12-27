(* Goes through a file with small programs, and prints it as it should be: under each program what comes out now.
   That is the mistakes in it, how it is formatted, or how it is read. *)

open Rostfri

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

let contains text part =
  let n = String.length part in
  let rec go i = i + n <= String.length text && (String.sub text i n = part || go (i + 1)) in
  go 0

let prints lines = List.exists (fun line -> contains line "terminal.") lines

let mistakes lines =
  let text = String.concat "\n" (if prints lines then lines @ [ "import terminal" ] else lines) ^ "\n" in
  let read path =
    if path = "main.fri" then Ok text
    else
      let path = Filename.concat "programs" path in
      if Sys.file_exists path then Ok (In_channel.with_open_bin path In_channel.input_all)
      else Error "there is no such file"
  in
  let sources, result = Program.read ~read "main.fri" in
  let errors =
    match result with
    | Error errors -> errors
    | Ok program ->
        let checker, roots = Checker.everything program in
        Report.all checker roots
  in
  List.concat_map (Diagnostic.in_lines ~file:"main.fri" sources) errors

let in_lines text errors =
  List.concat_map (Diagnostic.in_lines ~file:"main.fri" [| { Source.name = "main.fri"; text } |]) errors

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
  let result = match Filename.basename file with "mistakes.txt" -> mistakes | "layout.txt" -> formatted | _ -> trees in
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
