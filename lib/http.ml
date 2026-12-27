(** Requests and answers as they are sent between a browser and a program. *)

(** What has come in so far. *)
type read =
  | Whole of World.request
  | More of { needed : int; waits : bool }
      (** How long all of it has to be, as far as that is known. With [waits], the other side sends the rest only
          once it has been asked to. *)
  | Refused of int * string

(** The most that is read of the body of a request, and of what stands before it. *)
let longest_body = 10_000_000

let longest_head = 100_000
let too_long = Refused (413, "This is too long.")
let not_understood = Refused (400, "This is no request.")

let lines text = String.split_on_char '\n' text |> List.map (fun line -> if String.ends_with ~suffix:"\r" line then String.sub line 0 (String.length line - 1) else line)

(** What stands before the first of these signs, and after it. *)
let cut text sign =
  Option.map
    (fun at -> (String.sub text 0 at, String.sub text (at + 1) (String.length text - at - 1)))
    (String.index_opt text sign)

let is_all test text = text <> "" && String.for_all test text
let is_digit c = c >= '0' && c <= '9'
let is_hex c = is_digit c || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

(** A body in pieces, each with its length before it. *)
let rec pieces text at found =
  match Built_in.find text "\r\n" at with
  | None -> `More
  | Some stop -> (
      let size = String.sub text at (stop - at) in
      let size = String.trim (match cut size ';' with Some (size, _) -> size | None -> size) in
      if not (is_all is_hex size && String.length size < 8) then `Wrong
      else
        match (int_of_string ("0x" ^ size), stop + 2) with
        | 0, start -> if Built_in.find text "\r\n" start = None then `More else `Whole (String.concat "" (List.rev found))
        | size, start when String.length text >= start + size + 2 ->
            pieces text (start + size + 2) (String.sub text start size :: found)
        | _ -> `More)

let with_body verb path body =
  if String.length body > longest_body then too_long
  else if String.is_valid_utf_8 body then Whole { verb; path; body }
  else Refused (400, "This is not a text.")

let read text =
  match Built_in.find text "\r\n\r\n" 0 with
  | None when String.length text > longest_head -> too_long
  | None -> More { needed = 0; waits = false }
  | Some stop -> (
      let start = stop + 4 in
      let head, named =
        match lines (String.sub text 0 stop) with [] -> ("", []) | first :: rest -> (first, List.filter_map (fun line -> cut line ':') rest)
      in
      let find wanted =
        List.find_map (fun (name, value) -> if String.lowercase_ascii name = wanted then Some (String.trim value) else None) named
      in
      let waits = Option.map String.lowercase_ascii (find "expect") = Some "100-continue" in
      let has = String.length text - start in
      match (String.split_on_char ' ' head, find "transfer-encoding", find "content-length") with
      | ([ _; path; _ ], _, _) when not (String.is_valid_utf_8 path) -> not_understood
      | [ verb; path; _ ], None, None -> with_body verb path ""
      | [ verb; path; _ ], None, Some length ->
          if not (is_all is_digit length) then not_understood
          else if String.length length > 9 || int_of_string length > longest_body then too_long
          else
            let length = int_of_string length in
            if has >= length then with_body verb path (String.sub text start length)
            else More { needed = start + length; waits = waits && has = 0 }
      | [ verb; path; _ ], Some coding, _ when String.lowercase_ascii coding = "chunked" -> (
          match pieces text start [] with
          | `Whole body -> with_body verb path body
          | `Wrong -> not_understood
          | `More when has > 2 * longest_body -> too_long
          | `More -> More { needed = 0; waits = waits && has = 0 })
      | _ -> not_understood)

let status_name = function
  | 200 -> "OK"
  | 201 -> "Created"
  | 204 -> "No Content"
  | 301 -> "Moved Permanently"
  | 302 -> "Found"
  | 304 -> "Not Modified"
  | 400 -> "Bad Request"
  | 401 -> "Unauthorized"
  | 403 -> "Forbidden"
  | 404 -> "Not Found"
  | 405 -> "Method Not Allowed"
  | 409 -> "Conflict"
  | 413 -> "Content Too Large"
  | 500 -> "Internal Server Error"
  | 503 -> "Service Unavailable"
  | _ -> "Status"

(** An answer to a request with this [verb], after which nothing more comes. *)
let answer ~verb ~status body =
  let has_body = status >= 200 && status <> 204 && status <> 304 in
  let head =
    Printf.sprintf "HTTP/1.1 %d %s\r\nContent-Type: text/plain; charset=UTF-8\r\nConnection: close\r\n" status
      (status_name status)
  in
  let length = if has_body then Printf.sprintf "Content-Length: %d\r\n" (String.length body) else "" in
  head ^ length ^ "\r\n" ^ if has_body && verb <> "HEAD" then body else ""

let go_on = "HTTP/1.1 100 Continue\r\n\r\n"
