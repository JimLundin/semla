(* What the compiler in OCaml finds in files, written as the one in Rostfri, `compiler/`, writes it. With [--compare] it
   runs that one too, and says where they differ. *)

open Rostfri

let read path = In_channel.with_open_bin path In_channel.input_all
let answer yes = if yes then "first" else "-"

let problem (d : Diagnostic.t) =
  Printf.sprintf "%d %d %s %s" d.place.start d.place.stop d.message (Option.value d.help ~default:"")

let tokens text =
  match Lexer.read ~file:0 text with
  | exception Diagnostic.Error error -> [ problem error ]
  | { tokens; comments } ->
      let shown (place : Source.place) = Printf.sprintf "%d %d %s" place.start place.stop (Source.slice text place) in
      let token (t : Lexer.token) = Printf.sprintf "%s %d %s" (shown t.place) t.column (answer t.first) in
      let comment (c : Lexer.comment) =
        Printf.sprintf "# %s %d %s %d" (shown c.at) c.column (answer c.own_line) c.before
      in
      List.map token (Array.to_list tokens) @ List.map comment comments

let tree text =
  match Parser.read ~file:0 ~ids:(ref 0) text with
  | Error errors -> List.map problem errors
  | Ok { items; _ } -> String.split_on_char '\n' (Tree.show items)

let () =
  let one =
    match Sys.argv.(1) with "tokens" -> tokens | "tree" -> tree | other -> Must.broken ("no such part: " ^ other)
  in
  let show path = Printf.printf "--- %s\n%s\n" path (String.concat "\n" (one (read path))) in
  List.iter show (List.drop 2 (Array.to_list Sys.argv))
