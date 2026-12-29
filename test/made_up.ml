open Rostfri

let files =
  [
    ( "bread.md",
      "# Bread & butter\n\
       ## Dough\n\
       - flour\n\
       - *water* and `yeast`\n\
       Bake it, see [the soup](soup) or [web](http://x.se)\n\n\
       A **bold** [broken" );
    ("soup.md", "# Soup\nEat with [bread](bread)\n- salt");
    ("cake.md", "Cake\nno title");
    ("shopping.md", "# Shopping\n- [milk](milk)\n- <eggs>");
    ("ann.txt", "2 tea\n1 large coffee\n");
    ("bo.txt", "3 coffee");
    ("cia.txt", "two tea");
    ("january.txt", "3 jan,food,12,EUR\n4 jan,travel,100,SEK\n\n9 jan,food,7,USD");
    ("february.txt", "1 feb,food,12");
    ("march.txt", "1 mar,food,x,EUR");
    ("april.txt", "1 apr,food,5,XXX");
    ("empty.txt", "");
    ("numbers.txt", "1\n2\n3");
    ("next.txt", "1");
    ("words.txt", "tea");
  ]

let lines =
  [
    "look";
    "take key";
    "go up";
    "take lamp";
    "bag";
    "go east";
    "unlock";
    "go west";
    "go north";
    "look";
    "take key";
    "fly";
    "";
    "go south";
    "go east";
    "unlock";
    "look";
  ]

let requests =
  [
    ("GET", "/notes", "");
    ("POST", "/notes", "milk");
    ("POST", "/notes", "eggs");
    ("POST", "/notes", "");
    ("GET", "/notes", "");
    ("GET", "/notes/1", "");
    ("PUT", "/notes/2", "ham");
    ("PUT", "/notes/2", "");
    ("DELETE", "/notes/1", "");
    ("GET", "/notes/1", "");
    ("GET", "/notes/abc", "");
    ("PATCH", "/notes/2", "");
    ("DELETE", "/notes", "");
    ("GET", "/x", "");
    ("GET", "/notes", "");
  ]

let pages = [ ("rates/EUR", "11"); ("rates/SEK", "1"); ("rates/USD", "10"); ("a.com", "page a"); ("rates/XXX", "?") ]

let world () : World.t * Buffer.t =
  let output = Buffer.create 1000 in
  let print text = Buffer.add_string output (text ^ "\n") in
  let known = Hashtbl.of_seq (List.to_seq files) in
  let next waiting =
    match !waiting with
    | [] -> None
    | first :: rest ->
        waiting := rest;
        Some first
  in
  let lines = ref lines and requests = ref requests in
  let write_file name text =
    Hashtbl.replace known name text;
    let shown = if String.is_valid_utf_8 text then text else String.escaped text in
    Ok (print (Printf.sprintf "<%s: %s>" name shown))
  in
  let next_request _ = Ok (Option.map (fun (verb, path, body) -> { World.verb; path; body }) (next requests)) in
  ( {
      print;
      read_line = (fun () -> Option.to_result (next lines) ~none:"end");
      read_file = (fun name -> Option.to_result (Hashtbl.find_opt known name) ~none:"no such file");
      write_file;
      get = (fun address -> Option.to_result (List.assoc_opt address pages) ~none:"no answer");
      next_request;
      answer = (fun { verb; path; _ } ~status body -> print (Printf.sprintf "%s %s %d %s" verb path status body));
    },
    output )
