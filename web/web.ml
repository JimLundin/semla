(** Rostfri inside a web page. [worker.js] calls the functions at the end, and the page never waits for them. *)

open! Rostfri
open Js_of_ocaml

(* What a function here tells the page: [on "print" text] and so on. *)
let on : (Js.js_string Js.t -> Js.js_string Js.t -> unit) ref = ref (fun _ _ -> ())
let tell what text = !on (Js.string what) (Js.string text)

(** The files of a program, which only the page has. They come as name, text, name, text. *)
let files_of given =
  let files = Hashtbl.create 8 in
  let rec add = function
    | name :: text :: rest ->
        Hashtbl.replace files name text;
        add rest
    | _ -> files
  in
  add (List.map Js.to_string (Array.to_list (Js.to_array given)))

let read files name = Option.to_result (Hashtbl.find_opt files name) ~none:"no such file"

(* --- the world of a program *)

(** The program waits for a line. The page has to be left alone until it is there, so this is an effect too. *)
type _ Effect.t += Line : (string, string) result Effect.t

(** The page can't show output without end. *)
exception Too_much

let most_output = 200_000

let world files : World.t =
  let left = ref most_output in
  let print text =
    left := !left - String.length text - 1;
    if !left < 0 then raise Too_much;
    tell "print" text
  in
  let write_file name text =
    Hashtbl.replace files name text;
    tell "write" (name ^ "\n" ^ text);
    Ok ()
  in
  {
    print;
    read_line = (fun () -> Effect.perform Line);
    read_file = read files;
    write_file;
    get = (fun _ -> Error "this page can't reach the network");
    next_request = (fun _ -> Error "a server can't run on this page");
    answer = (fun _ ~status:_ _ -> ());
  }

(* --- calls that wait for each other *)

(** So many calls have room on one stack, whatever is in them. *)
let on_one_stack = 200

(** More than this only happens when a program never ends. [worker.js] sets it, since the two builds differ: with
    native effects, the garbage collector of the browser goes through all stacks again and again. *)
let most_calls = ref 100_000

(** A browser gives a program one small stack. What a handler of effects does gets a stack of its own, so a handler
    that answers nothing makes room for more calls. *)
let wait () : Interpreter.wait =
  let calls = ref 0 in
  fun go ->
    if !calls >= !most_calls then raise Stack_overflow;
    incr calls;
    let on_new_stack () = Effect.Deep.match_with go () { retc = Fun.id; exnc = raise; effc = (fun _ -> None) } in
    match if !calls mod on_one_stack = 0 then on_new_stack () else go () with
    | value ->
        decr calls;
        value
    | exception error ->
        decr calls;
        raise error

(* --- running *)

let waiting : ((string, string) result, unit) Effect.Deep.continuation option ref = ref None
let show files errors = String.concat "\n" (List.map (Diagnostic.render ~paint:(Color.paint ()) files) errors)

let checked files main =
  match Program.read ~read:(read files) main with
  | sources, Error errors -> (sources, None, errors)
  | sources, Ok program ->
      let checker, roots = Checker.everything program in
      (sources, Some (program, checker), Report.all checker roots)

(** Does something that ends with whether all went well, and may wait for lines on the way. *)
let start go =
  match go () with
  | is_good -> tell "end" (if is_good then "good" else "bad")
  | effect Line, k ->
      waiting := Some k;
      tell "line" ""
  | exception Too_much ->
      tell "wrong" "The program was stopped, because it prints more than this page shows.\n";
      tell "end" "bad"

let run given main =
  let files = files_of given in
  start (fun () ->
      let sources, errors =
        match checked files (Js.to_string main) with
        | sources, Some (program, _), [] -> (
            match Interpreter.run ~wait:(wait ()) program (world files) with
            | Ok () -> (sources, [])
            | Error error -> (sources, [ error ]))
        | sources, _, errors -> (sources, errors)
      in
      if errors <> [] then tell "wrong" (show sources errors);
      errors = [])

(** The line that the program waits for, or nothing if there are no more. *)
let line given =
  match !waiting with
  | None -> ()
  | Some k ->
      waiting := None;
      Effect.Deep.continue k (Option.to_result (Js.Opt.to_option (Js.Opt.map given Js.to_string)) ~none:"end")

(* --- what the page shows beside the program *)

(** The program with its colors, as a terminal gets them. *)
let color text =
  let text = Js.to_string text in
  let file : Source.t = { name = ""; text } in
  Js.string (Color.paint () file { file = 0; start = 0; stop = String.length text })

(** Tells about each mistake, and then about the program with all of its types. *)
let check given main =
  let main = Js.to_string main in
  let sources, found, errors = checked (files_of given) main in
  let one (error : Diagnostic.t) =
    let file = sources.(error.place.file) in
    let line, column = Source.position file.text error.place.start in
    tell "mistake" (Printf.sprintf "%d:%d:%s\n%s" line column file.name (show sources [ error ]))
  in
  List.iter one errors;
  Option.iter
    (fun ((program : Program.t), checker) ->
      let file = Must.last program.order ~why:"a program has a file" in
      let mark text = "\027[2m" ^ text ^ "\027[22m" in
      tell "types" (Shown.write ~mark ~paint:(Color.paint ()) sources.(file) file (Shown.inserts checker file)))
    found

(** The program in the standard layout, or nothing if it has mistakes. *)
let format text =
  match Format.format (Js.to_string text) with Ok text -> Js.some (Js.string text) | Error _ -> Js.null

let listen most tell =
  most_calls := most;
  on := fun what text -> Js.Unsafe.fun_call tell [| Js.Unsafe.inject what; Js.Unsafe.inject text |]

let () =
  let f = Js.Unsafe.inject in
  let functions =
    Js.Unsafe.obj
      [|
        ("listen", f (Js.wrap_callback listen));
        ("run", f (Js.wrap_callback run));
        ("line", f (Js.wrap_callback line));
        ("check", f (Js.wrap_callback check));
        ("color", f (Js.wrap_callback color));
        ("format", f (Js.wrap_callback format));
      |]
  in
  (* Starting takes a moment, so [worker.js] is told when everything is there. *)
  Js.Unsafe.meth_call Js.Unsafe.global "started" [| functions |]
