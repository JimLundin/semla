(* Runs the checker on the small programs in mistakes.txt, and prints the file as it should be:
   every program with the mistakes that are found in it now. *)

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

let () =
  let start, rest =
    In_channel.with_open_bin "mistakes.txt" In_channel.input_all
    |> String.split_on_char '\n'
    |> split_at (String.starts_with ~prefix:"--- ")
  in
  let show (name, lines) =
    let lines = trim lines in
    String.concat "\n" ((name :: lines) @ (">>>" :: mistakes lines))
  in
  print_endline (String.concat "\n\n" (String.concat "\n" (trim start) :: List.map show (programs rest)))
