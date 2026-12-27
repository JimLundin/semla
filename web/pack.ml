(* Puts the example programs in one JSON file: the name and the text of each. *)

let quoted text =
  let sign = function
    | '"' -> "\\\""
    | '\\' -> "\\\\"
    | c when c < ' ' -> Printf.sprintf "\\u%04x" (Char.code c)
    | c -> String.make 1 c
  in
  "\"" ^ String.concat "" (List.map sign (List.of_seq (String.to_seq text))) ^ "\""

let () =
  let one path =
    let text = In_channel.with_open_bin path In_channel.input_all in
    quoted (Filename.basename path) ^ ": " ^ quoted text
  in
  print_endline ("{" ^ String.concat ",\n" (List.map one (List.drop 1 (Array.to_list Sys.argv))) ^ "}")
