open Types
open State

let is_library c file = c.program.files.(file).is_library
let file_of c key = if key.code.id < 0 then -1 - key.code.id else Checker.file_of c key.code.id

(** The shortest way from a root to everything with an error, as functions with the call that led to them. The
    innermost comes first. *)
let chains c root =
  let from = Hashtbl.create 64 and queue = Queue.create () and found = ref [] in
  Queue.add root queue;
  Hashtbl.replace from root None;
  while not (Queue.is_empty queue) do
    let key = Queue.pop queue in
    match Hashtbl.find_opt c.finished key with
    | None -> ()
    | Some work ->
        let rec chain key =
          let caller = Must.find from key ~why:"it was called from somewhere" in
          (key, caller) :: (match caller with Some (caller, _) -> chain caller | None -> [])
        in
        if work.faults <> [] then found := (chain key, work) :: !found;
        let call (called, e) =
          if not (Hashtbl.mem from called) then (
            Hashtbl.replace from called (Some (key, e));
            Queue.add called queue)
        in
        List.iter call (List.rev work.calls)
  done;
  List.rev !found

(** Everything that has an error in it, or calls something that has one. *)
let broken c =
  let broken = Hashtbl.create 16 in
  let rec go () =
    let before = Hashtbl.length broken in
    let one key work =
      if work.faults <> [] || List.exists (fun (called, _) -> Hashtbl.mem broken called) work.calls then
        Hashtbl.replace broken key ()
    in
    Hashtbl.iter one c.finished;
    if Hashtbl.length broken > before then go ()
  in
  go ();
  broken

let line c (place : Source.place) = (place.file, fst (Source.position c.program.sources.(place.file).text place.start))

(** Finds out who is likely to blame. If a function works for another call, the mistake is in this call. Otherwise
    it is in the function. *)
let problem c broken chain fault text letters =
  let works key =
    let other_works other _ found =
      found
      || other.code.id = key.code.id && other <> key
         && (not (Hashtbl.mem broken other))
         && not (List.exists (Fit.has_unknown c) other.takes)
    in
    Hashtbl.fold other_works c.finished false
  in
  (* Goes outwards from the error. [passed] are the calls that were gone through. *)
  let rec blame passed = function
    | (key, Some (caller, call)) :: outer when works key || is_library c (file_of c key) ->
        blame ((key, call, caller) :: passed) outer
    | outer -> (passed, outer)
  in
  let passed, outer = blame [] chain in
  let innermost = fst (Must.first chain ~why:"a chain starts with the function itself") in
  let show = Show.quoted c letters in
  let place, message, made =
    match passed with
    | [] -> (fault.place, text, Option.map (fun (e, bad) -> (Origin.find c innermost e bad, bad)) fault.about)
    | (key, (call : Syntax.expr), caller) :: _ ->
        let title = (Checker.code c key.code.id).title in
        let takes = String.concat ", " (List.map show key.takes) in
        let takes = if takes = "" then "" else " with " ^ takes in
        ( call.place,
          Printf.sprintf "%s doesn't work%s: %s" title takes text,
          Option.bind fault.about (fun (_, bad) -> Origin.find_sent c caller call key bad) )
  in
  let wrong_here =
    if passed <> [] && not (is_library c fault.place.file) then [ (fault.place, "it goes wrong here") ] else []
  in
  let made_here =
    match made with
    | Some (e, bad)
      when line c e.place <> line c place && line c e.place <> line c fault.place && not (is_library c e.place.file) ->
        [ (e.place, Printf.sprintf "the %s is made here" (show bad)) ]
    | _ -> []
  in
  let because = function
    | _, Some (caller, (call : Syntax.expr)) when not (is_library c (file_of c caller)) ->
        Some (call.place, "because of this call")
    | _ -> None
  in
  (* A function that calls itself says the same thing again and again. *)
  let add notes ((at, _) as note) = if at = place || List.mem_assoc at notes then notes else notes @ [ note ] in
  let notes = List.fold_left add [] (wrong_here @ made_here @ List.filter_map because outer) in
  Diagnostic.make place message
    ~notes:(List.filteri (fun at _ -> at < 3) notes)
    ?help:(if passed = [] then fault.help else None)

let mistakes c roots =
  let broken = broken c in
  let seen = Hashtbl.create 16 and found = ref [] in
  let of_chain (chain, work) =
    let one fault =
      let letters = Show.letters () in
      let text = fault.say (Show.piece c letters) in
      if not (Hashtbl.mem seen (fault.place, text)) then (
        Hashtbl.replace seen (fault.place, text) ();
        let error = problem c broken chain fault text letters in
        (* Two ways to the same mistake of the caller are one error. *)
        let is_same (other : Diagnostic.t) = other.place = error.place in
        if List.length chain = 1 || not (List.exists is_same !found) then found := error :: !found)
    in
    List.iter one (List.rev work.faults)
  in
  List.iter (fun root -> List.iter of_chain (chains c root)) roots;
  (!found, broken)

(** What no call ever needs. *)
let needless c broken =
  let needed = Hashtbl.create 64 and unclear = ref [] in
  let one key work =
    List.iter (fun note -> if not note.is_so then Hashtbl.replace needed (note.on, note.message) ()) work.notes;
    (* After a mistake it isn't known whether something fails. *)
    let calls = List.filter (fun (called, _) -> Hashtbl.mem broken called) work.calls in
    unclear := List.map (fun (_, (call : Syntax.expr)) -> call.place) calls @ !unclear;
    if work.faults <> [] && Hashtbl.mem broken key then
      unclear := List.map (fun (fault : fault) -> fault.place) work.faults @ !unclear
  in
  Hashtbl.iter one c.finished;
  let is_inside (a : Source.place) (b : Source.place) = a.file = b.file && b.start <= a.start && a.stop <= b.stop in
  let of_work _ work found =
    let is_wrong note =
      (not (Hashtbl.mem needed (note.on, note.message)))
      && (not (is_library c note.on.file))
      && not (List.exists (fun call -> is_inside call note.on) !unclear)
    in
    List.map (fun note -> (note.on, note.message, note.advice)) (List.filter is_wrong work.notes) @ found
  in
  List.map
    (fun (place, message, help) -> Diagnostic.make place message ?help)
    (List.sort_uniq compare (Hashtbl.fold of_work c.finished []))

(** [main] has nobody to pass a failure on to, and nothing answers its own effects. Those of a value that stands at the
    top of a file have nobody either. *)
let starts c roots =
  let word (place : Source.place) = Source.slice c.program.sources.(place.file).text place in
  let last_file = Must.last c.program.order ~why:"a program has a file" in
  let is_top_value key =
    key.takes = []
    && Checker.arms_of (Checker.code c key.code.id).value = None
    && not (Hashtbl.mem c.owners key.code.id)
  in
  let is_start key (place : Source.place) =
    place.file = last_file && Program.is_start (word place) && not (Hashtbl.mem c.owners key.code.id)
  in
  (* The host calls the entry points with no arguments. A top-level value can also name a function. *)
  let is_unit (s : Syntax.signature) = match s.takes with [ { is = Product []; _ } ] -> true | _ -> false in
  let takes_nothing key outcome =
    let callable = function
      | Written f -> Option.fold (Checker.arms_of (Checker.code c f.id).value) ~none:false ~some:Checker.takes_unit
      | Signature (at, _) -> is_unit (Fit.signature_of c at)
      | Outside at -> is_unit (Must.find c.effects at ~why:"every effect is kept").is.signature
      (* A built-in without further inputs already gave its value on access. *)
      | Built_in _ -> false
    in
    if is_top_value key then
      match outcome.gives with Function all -> List.for_all callable all | Never | Any -> true | _ -> false
    else key.takes = [ nothing ]
  in
  let of_root key =
    match (Hashtbl.find_opt c.table key, Hashtbl.find_opt c.names key.code.id) with
    | Some outcome, Some place when is_start key place && not (takes_nothing key outcome) ->
        [ Diagnostic.make place (Printf.sprintf "`%s` has to be a function that takes no input" (word place)) ]
    | Some outcome, Some place when is_top_value key || is_start key place ->
        let is_main = (not (is_top_value key)) && word place = "main" in
        let unanswered = function
          | Known { shown; at; _ } when not (is_library c at.file) ->
              Some
                (Diagnostic.make place
                   (Printf.sprintf "nothing answers `%s!`" shown)
                   ~help:"answer it with an effect arm")
          | _ -> None
        in
        let shown = Show.show_fails c (Show.letters ()) outcome.fails in
        let fails =
          if is_main && shown <> "" then
            [
              Diagnostic.make place
                (Printf.sprintf "`main` can't have `%s`" shown)
                ~help:"nobody calls `main`, so it has to take care of every failure";
            ]
          else []
        in
        List.filter_map unanswered (Reaches.elements outcome.reaches) @ fails
    | _ -> []
  in
  List.concat_map of_root roots

let all c roots =
  let found, broken = mistakes c roots in
  let errors = List.rev found @ needless c broken @ starts c roots in
  List.stable_sort
    (fun (a : Diagnostic.t) (b : Diagnostic.t) -> compare (a.place.file, a.place.start) (b.place.file, b.place.start))
    errors
