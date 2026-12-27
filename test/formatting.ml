(* Every program is in the standard layout. When its spaces, line breaks and comments are changed at random, the
   formatter keeps what it means, and what it writes stays the same when it is formatted again. *)

open! Rostfri

let failures = ref 0

let fail name what source formatted =
  incr failures;
  if !failures < 4 then Printf.printf "%s: %s\n%s\n----\n%s\n\n" name what source formatted

let tree source =
  match Parser.read ~file:0 ~ids:(ref 0) source with Ok parsed -> Some (Tree.show parsed.items) | Error _ -> None

let count_of part text = List.length (String.split_on_char part text) - 1

(* Formats, and checks all that must hold for any program that can be read. *)
let format name source =
  match (Format.format source, tree source) with
  | Ok formatted, Some before ->
      if tree formatted <> Some before then fail name "this means something else" source formatted;
      (* `#` only stands in the comments that this test adds, or in raw texts, which never change *)
      if count_of '#' formatted <> count_of '#' source then fail name "a comment got lost" source formatted;
      (match Format.format formatted with
      | Ok again when again = formatted -> ()
      | Ok again -> fail name "formatting twice gives something else" formatted again
      | Error _ -> fail name "this can't be read any more" source formatted);
      Some formatted
  | _ -> None

let places sign text = List.filter (fun at -> text.[at] = sign) (List.init (String.length text) Fun.id)
let pick all = Must.at all (Random.int (List.length all)) ~why:"there is something to pick from"
let replace text start stop by = String.sub text 0 start ^ by ^ String.sub text stop (String.length text - stop)

let disturb text =
  if places ' ' text = [] || places '\n' text = [] then text
  else
    let rec after_spaces at =
      if at < String.length text && (text.[at] = ' ' || text.[at] = '\n') then after_spaces (at + 1) else at
    in
    match Random.int 5 with
    | 0 | 1 ->
        let at = pick (places ' ' text) in
        replace text at (at + 1) ("\n" ^ String.make (8 + Random.int 40) ' ')
    | 2 ->
        let at = pick (places '\n' text) in
        replace text at (after_spaces at) " "
    | 3 ->
        let at = pick (places '\n' text) in
        replace text at at " // #"
    | _ ->
        let at = pick (places '\n' text) in
        replace text at at "\n    // #"

let rec times n f x = if n = 0 then x else times (n - 1) f (f x)

let indented_by width text =
  let line text =
    let bare = Source.without_margin text in
    String.make ((String.length text - String.length bare) / 4 * width) ' ' ^ bare
  in
  String.concat "\n" (List.map line (String.split_on_char '\n' text))

let[@alert "-banned"] () =
  Random.init 20261227;
  let read = ref 0 in
  let one path =
    let source = In_channel.with_open_bin path In_channel.input_all in
    let same what text =
      if format path text <> Some source then fail path what text (Option.value (format path text) ~default:"")
    in
    same "this isn't in the standard layout" source;
    List.iter (fun width -> same "the indentation isn't put right" (indented_by width source)) [ 1; 2; 7 ];
    for _ = 1 to 60 do
      if format path (times (1 + Random.int 4) disturb source) <> None then incr read
    done
  in
  let files = List.drop 1 (Array.to_list Sys.argv) in
  List.iter one files;
  if !read < 10 * List.length files then (
    Printf.printf "only %d of the changed programs could be read\n" !read;
    exit 1);
  if !failures > 0 then exit 1
