(** What a program can reach outside of itself. The tests put a made-up world here. *)

type request = { verb : string; path : string; body : string }

type t = {
  print : string -> unit;
  read_line : unit -> (string, string) result;
  read_file : string -> (string, string) result;
  write_file : string -> string -> (unit, string) result;
  get : string -> (string, string) result;
  next_request : int -> (request option, string) result;  (** [None] ends the program *)
  answer : request -> status:int -> string -> unit;
}

(** The program has nothing left to do. *)
exception Ended

open Value

(** A port or a status that is no such thing, or a port that can't be used. *)
let wrong message = raise (Built_in.Wrong { message; help = None })

let small what value =
  let n = number value in
  if Q.sign n < 0 || Q.compare n (Q.of_int 65535) > 0 then
    wrong (Printf.sprintf "%s can't be %s" (Number.show n) what)
  else Q.to_int n

let or_fail = function Ok value -> value | Error reason -> raise (Failed (Text reason))

(** Does what an effect of the library asks for. [file] and [name] are as in [file.read]. *)
let reach world ~file ~name arguments =
  match (file, name, arguments) with
  | "terminal", "print", [ value ] ->
      world.print (show value);
      nothing
  | "input", "line", [] -> Text (or_fail (world.read_line ()))
  | "file", "read", [ name ] -> Text (or_fail (world.read_file (text name)))
  | "file", "write", [ name; content ] ->
      or_fail (world.write_file (text name) (text content));
      nothing
  | "net", "get", [ address ] -> Text (or_fail (world.get (text address)))
  | "server", "next", [ port ] -> (
      match world.next_request (small "a port" port) with
      | Error reason -> wrong reason
      | Ok None -> raise Ended
      | Ok (Some { verb; path; body }) -> record [ ("verb", Text verb); ("path", Text path); ("body", Text body) ])
  | "server", "answer", [ request; status; body ] -> (
      match plain request with
      | Map { fields; _ } ->
          let field name = text (Names.find name fields) in
          let request = { verb = field "verb"; path = field "path"; body = field "body" } in
          world.answer request ~status:(small "a status" status) (text body);
          nothing
      | _ -> impossible "something that is no request")
  | _ -> impossible (Printf.sprintf "%s.%s, which nothing answers" file name)
