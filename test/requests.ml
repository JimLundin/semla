(* What a server makes of what comes in, also when only a part of it is there. *)

open Rostfri

let show : Http.read -> string = function
  | Whole { verb; path; body } -> Printf.sprintf "%s %s %S" verb path body
  | More { needed; waits } -> Printf.sprintf "more %d%s" needed (if waits then ", waits" else "")
  | Refused (status, _) -> string_of_int status

let[@alert "-banned"] check text wanted =
  let got = show (Http.read text) in
  if got <> wanted then (
    Printf.printf "%S\n  gives   %s\n  wanted  %s\n" text got wanted;
    exit 1)

let () =
  let post = "POST /b HTTP/1.1\r\nHost: x\r\n" in
  let pieces = post ^ "transfer-encoding: Chunked\r\n\r\n" in
  check "" "more 0";
  check "GET / HTTP/1.1\r\nHost: x\r\n" "more 0";
  check "GET /a?b=1 HTTP/1.1\r\nHost: x\r\n\r\n" "GET /a?b=1 \"\"";
  check (post ^ "content-LENGTH: 4\r\n\r\nmilk") "POST /b \"milk\"";
  check (post ^ "Content-Length: 4\r\n\r\nmi") "more 52";
  check (post ^ "Content-Length: 4\r\nExpect: 100-continue\r\n\r\n") "more 74, waits";
  check (post ^ "Content-Length: 1\r\n\r\n\xff") "400";
  check (post ^ "Content-Length: -1\r\n\r\n") "400";
  check (post ^ "Content-Length: 10000001\r\n\r\n") "413";
  check (post ^ "Content-Length: 99999999999999999999\r\n\r\n") "413";
  check (pieces ^ "2\r\nmi\r\n") "more 0";
  check (pieces ^ "2\r\nmi\r\n2;x=y\r\nlk\r\n0\r\n\r\n") "POST /b \"milk\"";
  check (pieces ^ "x\r\nmi\r\n") "400";
  check (post ^ "Transfer-Encoding: gzip\r\n\r\n") "400";
  check "hello\r\n\r\n" "400";
  check (String.make 200_000 'a') "413"
