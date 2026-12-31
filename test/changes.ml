(* Changes one word at a time in the programs, and compares the type checker with what happens when the changed
   program runs. A change that the checker accepts, but that goes wrong when it runs, is a hole in the rules or in
   the checker.

   This takes a while, and what it finds has to be read by a person, so it only runs when asked:

     cd test && SEED=1 COUNT=2000 dune exec ./changes.exe programs/*.semla *)

open Semla

let from_env name otherwise = Option.fold (Sys.getenv_opt name) ~none:otherwise ~some:int_of_string

(* Words that can take each other's place. The marks [?] and [!] are taken away instead. *)
let group : Lexer.kind -> _ = function
  | Name _ | Capital _ | Number _ | Text -> Some `Word
  | Plus | Minus | Star | Slash | Double_slash | Percent | Less | Greater | Equal -> Some `Operator
  | Question | Bang -> Some `Mark
  | _ -> None

exception Too_long

let read path =
  match In_channel.with_open_bin path In_channel.input_all with
  | text -> Ok text
  | exception Sys_error _ -> Error "no such file"

let first sources errors = Diagnostic.render sources (Must.first errors ~why:"something went wrong")

let compare_both path text =
  let read asked = if asked = path then Ok text else read asked in
  match Program.read ~read path with
  | _, Error _ -> ("not a program", None)
  | sources, Ok program -> (
      let checker, roots = Checker.everything program in
      match Report.all checker roots with
      | _ :: _ -> ("found", None)
      | [] when not (Program.Names.mem "main" (Program.main_file program).top) -> ("accepted", None)
      | [] -> (
          let world () = fst (Made_up.world ()) in
          let tests () = Result.map (List.map snd) (Interpreter.test program (world ())) in
          let wrong =
            match (Interpreter.run program (world ()), tests ()) with
            | Error error, _ | _, Error error -> Some error
            | Ok (), Ok all -> List.find_map (function Error error -> Some error | Ok () -> None) all
          in
          match wrong with
          | None -> ("accepted, runs", None)
          | Some error -> ("ACCEPTED, GOES WRONG", Some (first sources [ error ]))))

let pick all = Must.at all (Random.int (List.length all)) ~why:"there is something to pick from"

(* Something else in place of one word: where it stands, and the new text. *)
let rec change text =
  let { Lexer.tokens; _ } = Lexer.read ~file:0 text in
  let words =
    List.filter_map (fun (t : Lexer.token) -> Option.map (fun g -> (g, t.place)) (group t.kind)) (Array.to_list tokens)
  in
  let kind, place = pick words in
  let old = Source.slice text place in
  let others =
    if kind = `Mark then [ "" ]
    else
      List.filter_map
        (fun (k, at) -> if k = kind && Source.slice text at <> old then Some (Source.slice text at) else None)
        words
  in
  if others = [] then change text
  else
    let instead = pick others in
    let before = String.sub text 0 place.start in
    let changed = before ^ instead ^ String.sub text place.stop (String.length text - place.stop) in
    (fst (Source.position text place.start), old ^ " becomes " ^ instead, changed)

let () =
  Random.init (from_env "SEED" 1);
  Sys.set_signal Sys.sigalrm (Signal_handle (fun _ -> raise Too_long));
  let programs =
    List.map
      (fun path -> (path, In_channel.with_open_bin path In_channel.input_all))
      (List.drop 1 (Array.to_list Sys.argv))
  in
  let counts = Hashtbl.create 8 in
  for _ = 1 to from_env "COUNT" 1000 do
    let path, text = pick programs in
    let line, what, changed = change text in
    let kind, shown =
      let (_ : int) = Unix.alarm 4 in
      match compare_both path changed with
      | result -> result
      | exception Too_long -> ("no end", Some "")
      | exception error -> ("CRASH", Some (Printexc.to_string error))
    in
    let (_ : int) = Unix.alarm 0 in
    Hashtbl.replace counts kind (1 + Option.value (Hashtbl.find_opt counts kind) ~default:0);
    Option.iter (Printf.printf "== %s: %s:%d  %s\n%s\n%!" kind (Filename.basename path) line what) shown
  done;
  Hashtbl.iter (Printf.printf "%s: %d\n") counts
