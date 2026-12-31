type request = { verb : string; path : string; body : string }

type t = {
  print : string -> unit;
  read_line : unit -> (string, string) result;
  read_file : string -> (string, string) result;
  write_file : string -> string -> (unit, string) result;  (** also for bytes *)
  get : string -> (string, string) result;
  next_request : int -> (request option, string) result;  (** [None] ends the program *)
  answer : request -> status:int -> string -> unit;
}

exception Ended

open Value

(** A port or a status that is no such thing, or a port that can't be used. *)
let wrong message = raise (Built_in.Wrong { message; help = None })

let small what value =
  let n = number value in
  if Q.sign n < 0 || Q.compare n (Q.of_int 65535) > 0 then wrong (Printf.sprintf "%s can't be %s" (Number.show n) what)
  else Q.to_int n

let or_fail = function Ok value -> value | Error reason -> raise (Failed (Text reason))
let place_of value = match plain value with Place place -> place | _ -> impossible "something that is no place"

let reach world ~file ~name arguments =
  let arguments =
    let parts names = List.concat_map (labelled names) arguments in
    match (file, name) with
    | "file", "Write" -> parts [ "path"; "text" ]
    | "file", "Write_bytes" -> parts [ "path"; "bytes" ]
    | "memory", "Save" -> parts [ "place"; "value" ]
    | "server", "Answer" -> parts [ "request"; "status"; "body" ]
    | _ -> arguments
  in
  match (file, name, arguments) with
  | "terminal", "Print", [ value ] ->
      world.print (show value);
      nothing
  | "input", "Line", [ _ ] -> Text (or_fail (world.read_line ()))
  | "file", "Read", [ name ] -> Text (or_fail (world.read_file (text name)))
  | "file", "Write", [ name; content ] ->
      or_fail (world.write_file (text name) (text content));
      nothing
  | "file", "Write_bytes", [ name; content ] ->
      or_fail (world.write_file (text name) (bytes content));
      nothing
  | "memory", "New", [ start ] -> Place (ref start)
  | "memory", "Load", [ place ] -> !(place_of place)
  | "memory", "Save", [ place; value ] ->
      place_of place := value;
      nothing
  | "net", "Get", [ address ] -> Text (or_fail (world.get (text address)))
  | "server", "Next", [ port ] -> (
      match world.next_request (small "a port" port) with
      | Error reason -> wrong reason
      | Ok None -> raise Ended
      | Ok (Some { verb; path; body }) -> record [ ("verb", Text verb); ("path", Text path); ("body", Text body) ])
  | "server", "Answer", [ request; status; body ] -> (
      match plain request with
      | Map { fields; _ } ->
          let field name = text (Must.some (Names.find_opt name fields) ~why:"a request has these fields") in
          let request = { verb = field "verb"; path = field "path"; body = field "body" } in
          world.answer request ~status:(small "a status" status) (text body);
          nothing
      | _ -> impossible "something that is no request")
  | _ -> impossible (Printf.sprintf "%s.%s, which nothing answers" file name)
