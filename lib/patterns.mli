(** What patterns say about a value, and what their names get. *)

type env = Types.slot Program.Names.t

(** The key and the value of something that is gone through. *)
val items : State.checker -> wrong:(Types.t -> unit) -> Types.t -> Types.t * Types.t

(** The values that a type stands for, if all of them are written out. *)
val literals : State.checker -> Types.t -> Types.t list

(** What the patterns in one place say about the value there. [`All] of the values have to fit one of them,
    [`All_but_rest] says that another arm takes what is left, and with [`Some] the others go somewhere else.
    Of [`Failures], what no arm takes goes on.
    Gives the parts of the type that should fit, but don't. *)
val look_at :
  State.checker -> Syntax.pattern list -> Types.t -> [ `All | `All_but_rest | `Some | `Failures ] -> Types.t list

(** Adds the names of a pattern. Also tells whether some value of the type fits. [others] are the arms beside one
    with [...], which take their values before it. *)
val bind :
  State.checker ->
  ?sent:bool ->
  ?others:Cover.line list ->
  ?about:Types.t ->
  env ->
  Syntax.pattern ->
  Types.t ->
  env * bool

(** How it fails if a value doesn't fit a pattern, if there can be such a value. *)
val misfits : State.checker -> Syntax.pattern -> Types.t -> Types.reason option
