(* Every file has an interface, so that the compiler finds what nothing uses. *)

(* These are mostly types, and an interface would only say all of them again. *)
let without = [ "syntax.ml"; "types.ml"; "state.ml"; "value.ml" ]

let[@alert "-banned"] () =
  let files = List.drop 1 (Array.to_list Sys.argv) in
  let is_missing file =
    Filename.check_suffix file ".ml"
    && (not (List.mem (Filename.basename file) without))
    && not (List.mem (file ^ "i") files)
  in
  match List.filter is_missing files with
  | [] -> ()
  | missing ->
      List.iter (Printf.printf "%s has no interface\n") missing;
      exit 1
