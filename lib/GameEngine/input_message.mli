(** Text protocol for inputs sent from a browser client to the game server. *)

type t =
  | Key_down of Gameloop.key
  | Key_up of Gameloop.key
  | Start_game
  | Launch of Pattern.id
      (** The Professor launches an attack, sent as ["LAUNCH:<n>"] where [n] is
          [Pattern.key] of the attack, or as ["LAUNCH:<NAME>"] using the
          uppercase attack name (for example ["ASSIGNMENTS"]). *)

val to_string : t -> string
(** [to_string input] encodes an input as one line for the network connection. *)

val of_string : string -> t option
(** [of_string message] decodes an input line, or returns [None] if malformed. *)
