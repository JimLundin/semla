open Rostfri

let ( let* ) = Result.bind

(* --- files and the terminal *)

let as_text content = if String.is_valid_utf_8 content then Ok content else Error "this is not a text"

(** What went wrong, without the name of the file, which the program knows. *)
let reason_of name why =
  let start = name ^ ": " in
  match
    if String.starts_with ~prefix:start why then
      String.sub why (String.length start) (String.length why - String.length start)
    else why
  with
  | "No such file or directory" -> "no such file"
  | why -> String.uncapitalize_ascii why

let read_file name =
  match In_channel.with_open_bin name In_channel.input_all with
  | content -> as_text content
  | exception Sys_error why -> Error (reason_of name why)

let write_file name content =
  match Out_channel.with_open_bin name (fun file -> output_string file content) with
  | () -> Ok ()
  | exception Sys_error why -> Error (reason_of name why)

let read_line () =
  match In_channel.input_line stdin with
  | None -> Error "end"
  | Some line when String.ends_with ~suffix:"\r" line -> as_text (String.sub line 0 (String.length line - 1))
  | Some line -> as_text line
  | exception Sys_error why -> Error (reason_of "" why)

let print text =
  (* Whoever reads the output may have stopped, as [head] does. Then there is nothing left to do. *)
  try print_endline text with Sys_error _ -> Unix._exit 1

(* --- what others have on the network *)

(** Gets a page with the program [curl]. *)
let get address =
  let arguments =
    [|
      "curl";
      "-q";
      "--silent";
      "--show-error";
      "--fail";
      "--location";
      "--max-time";
      "30";
      "--proto";
      "=http,https";
      "--globoff";
      "--url";
      address;
    |]
  in
  if String.contains address '\000' then Error "this is no address"
  else
    match Unix.open_process_args_full "curl" arguments (Unix.environment ()) with
    | exception Unix.Unix_error _ -> Error "the program `curl` isn't there, and it is needed to get a page"
    | (output, input, errors) as curl -> (
        close_out_noerr input;
        let page = In_channel.input_all output in
        let why = String.trim (In_channel.input_all errors) in
        match Unix.close_process_full curl with
        | WEXITED 0 -> as_text page
        | WEXITED 127 when why = "" -> Error "the program `curl` isn't there, and it is needed to get a page"
        | _ -> (
            (* curl: (6) Could not resolve host: x.se *)
            match Built_in.find why ") " 0 with
            | Some at -> Error (String.sub why (at + 2) (String.length why - at - 2))
            | None -> Error (if why = "" then "no answer" else why)))

(* --- a server *)

(** Someone who is sending a request, with what has come in so far. *)
type guest = { socket : Unix.file_descr; got : Buffer.t; mutable needed : int; mutable told : bool }

type server = { door : Unix.file_descr; mutable guests : guest list }

let close socket = try Unix.close socket with Unix.Unix_error _ -> ()

(** The other side may be gone, which is no concern of the program. *)
let send socket text =
  let rec from at =
    if at < String.length text then from (at + Unix.write_substring socket text at (String.length text - at))
  in
  try from 0 with Unix.Unix_error _ -> ()

let finish socket ~verb ~status body =
  send socket (Http.answer ~verb ~status body);
  close socket

(** Only this computer can reach the server. *)
let start port =
  let door = Unix.socket ~cloexec:true PF_INET SOCK_STREAM 0 in
  try
    Unix.setsockopt door SO_REUSEADDR true;
    Unix.bind door (ADDR_INET (Unix.inet_addr_loopback, port));
    Unix.listen door 100;
    Ok { door; guests = [] }
  with Unix.Unix_error (error, _, _) ->
    close door;
    Error
      (Printf.sprintf "no server can start on port %d: %s" port (String.uncapitalize_ascii (Unix.error_message error)))

let chunk = Bytes.create 65536

(** Takes what a guest has sent. Gives the request if that is all of it. *)
let listen server guest =
  let leaves () = server.guests <- List.filter (fun other -> other.socket <> guest.socket) server.guests in
  match Unix.read guest.socket chunk 0 (Bytes.length chunk) with
  | exception Unix.Unix_error ((EINTR | EAGAIN | EWOULDBLOCK), _, _) -> None
  | 0 | (exception Unix.Unix_error _) ->
      leaves ();
      close guest.socket;
      None
  | count -> (
      Buffer.add_subbytes guest.got chunk 0 count;
      if Buffer.length guest.got < guest.needed then None
      else
        match Http.read (Buffer.contents guest.got) with
        | Whole request ->
            leaves ();
            Some (request, guest.socket)
        | Refused (status, why) ->
            leaves ();
            finish guest.socket ~verb:"" ~status why;
            None
        | More { needed; waits } ->
            guest.needed <- needed;
            if waits && not guest.told then (
              guest.told <- true;
              send guest.socket Http.go_on);
            None)

(** Lets everybody send at their own pace, until one request is there. *)
let rec next server =
  match Unix.select (server.door :: List.map (fun guest -> guest.socket) server.guests) [] [] (-1.) with
  | exception Unix.Unix_error (EINTR, _, _) -> next server
  | ready, _, _ -> (
      (if List.mem server.door ready then
         match Unix.accept ~cloexec:true server.door with
         | socket, _ ->
             (* Someone who doesn't take the answer can't stop the program. *)
             Unix.setsockopt_float socket SO_SNDTIMEO 30.;
             server.guests <- server.guests @ [ { socket; got = Buffer.create 1000; needed = 0; told = false } ]
         | exception Unix.Unix_error _ -> ());
      let sent = List.filter (fun guest -> List.mem guest.socket ready) server.guests in
      match List.find_map (listen server) sent with Some request -> request | None -> next server)

let world () : World.t =
  Sys.set_signal Sys.sigpipe Signal_ignore;
  let servers = Hashtbl.create 1 in
  (* The requests that the program hasn't answered yet. *)
  let waiting = ref [] in
  let next_request port =
    let* server =
      match Hashtbl.find_opt servers port with
      | Some server -> Ok server
      | None ->
          let started = start port in
          Result.iter (Hashtbl.replace servers port) started;
          started
    in
    let request, socket = next server in
    waiting := !waiting @ [ (request, socket) ];
    Ok (Some request)
  in
  let answer (request : World.request) ~status body =
    (* A program only has the text of a request. Two that are the same get their answers in order. *)
    match List.assoc_opt request !waiting with
    | None -> ()
    | Some socket ->
        waiting := List.remove_assoc request !waiting;
        finish socket ~verb:request.verb ~status body
  in
  { print; read_line; read_file; write_file; get; next_request; answer }
