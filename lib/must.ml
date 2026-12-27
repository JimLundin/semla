exception Broken of string

let broken why = raise (Broken ("a mistake in Rostfri itself: " ^ why))
let some ~why = function Some value -> value | None -> broken why
let find table key ~why = some ~why (Hashtbl.find_opt table key)
let at list place ~why = some ~why (List.nth_opt list place)
let first list ~why = at list 0 ~why
let rec last list ~why = match list with [] -> broken why | [ one ] -> one | _ :: rest -> last rest ~why
