(** The server's game loop: everything the server does between receiving inputs
    and sending out the new state.

    The server keeps one [Gameloop.t]. Whenever an input arrives from the
    networking library (a student pressing or releasing an arrow key, a student
    disconnecting, or the Professor launching an attack), it calls [handle]. At
    a fixed tick rate (30 ticks per second with [State]'s default configuration)
    it calls [tick], then [snapshots], and hands each snapshot to the networking
    library to send to that player.

    Every function is pure: nothing is stored globally. Each function returns a
    new loop, and the server keeps the current one in its own variable, as
    described in the networking requirements. This is also what makes [replay]
    possible: the same recorded inputs always give the same result. *)

(** An arrow key. *)
type key =
  | Up
  | Down
  | Left
  | Right

(** One input from a player, as delivered by the networking library.
    - [Key_down (id, k)]: student [id] started holding [k].
    - [Key_up (id, k)]: student [id] released [k].
    - [Disconnect id]: student [id]'s browser disconnected. Their held keys are
      forgotten, so they stand still until they come back and press a key again
      (see [State.step]).
    - [Launch a]: the Professor pressed the key of attack [a]
      ([Pattern.key a]). The attack launched is [Scheduler.on_key] of that key,
      so pressing [Prelim]'s key once all three Prelims are used launches the
      Final exam (in the last quarter of the semester only). *)
type event =
  | Key_down of State.student_id * key
  | Key_up of State.student_id * key
  | Disconnect of State.student_id
  | Launch of Pattern.id

type t
(** The server's loop: the current [State.t], the keys each student is holding,
    the attack waiting to be launched on the next tick, if any, and the
    Professor's [Scheduler.t] (energy, cooldowns and running attacks). *)

(** {1 Setting up a round} *)

val create : ?seed:int -> State.config -> t
(** [create ?seed c] is a loop around [State.init c], with no keys held, no
    attack waiting, and a full energy bar ([Scheduler.default_config]). [seed]
    (default [0]) decides the attacks' random choices: the same seed and the
    same inputs always give the same game. Raises [Invalid_argument] if
    [State.init c] does. *)

val join : State.student_id -> name:string -> t -> t
(** [join id ~name lp] adds student [id] called [name] to the round, as in
    [State.add_student]. Raises [Invalid_argument] in the same cases. *)

val start : t -> t
(** [start lp] begins the semester, as in [State.start]. *)

(** {1 Running a round} *)

val key_of_string : string -> key option
(** [key_of_string s] is the arrow key named by [s], using the browser's
    [KeyboardEvent.key] names: ["ArrowUp"], ["ArrowDown"], ["ArrowLeft"], and
    ["ArrowRight"]. Any other string gives [None]. For example,
    [key_of_string "ArrowLeft"] is [Some Left] and [key_of_string "a"] is
    [None]. *)

val handle : event -> t -> t
(** [handle e lp] records input [e]; nothing moves until the next [tick].
    Pressing a key that is already held, or releasing one that is not, changes
    nothing. Keys from ids that are not students are recorded but ignored by
    [State.step]. If the Professor launches more than once before a tick, only
    the last launch counts, so at most one attack starts per tick. Whether the
    launch is allowed (energy, cooldown, round started) is decided by the
    scheduler on the next [tick]. *)

val tick : t -> t
(** [tick lp] advances the round by one tick:
    + The waiting launch, if any, goes to [Scheduler.request]. It is refused
      (and thrown away) in the [Lobby] or [Finished] phase, while the attack is
      on cooldown, or without enough energy.
    + [Scheduler.tick] refills energy, counts cooldowns down, and gives the
      bullets every running attack makes this tick.
    + [State.step] moves the round on, using the keys each student is holding
      as [moves] and those bullets as [spawned].

    Held keys stay held for the next tick; the waiting launch is used up. The
    attacks' random choices come from the loop's seed and the ticks left, so
    [replay] always gives the same result.

    For example, after [handle (Key_down (1, Right))], each [tick] moves student
    1 right by [speed] until [handle (Key_up (1, Right))]. *)

(** {1 Reading the loop} *)

val state : t -> State.t
(** [state lp] is the current game state. *)

val scheduler : t -> Scheduler.t
(** [scheduler lp] is the Professor's energy bar, cooldowns and running attacks,
    for the attack bar on screen. *)

val held : State.student_id -> t -> State.dir
(** [held id lp] is the keys student [id] is holding; all [false] if none, or if
    [id] is not known. *)

val snapshots : t -> (State.student_id option * Snapshot.t) list
(** [snapshots lp] is the snapshot to send to each player: first [(None, s)] for
    the Professor, then [(Some id, s)] for every student in ascending id order,
    whatever their standing (a [Dropped] student still receives snapshots to
    spectate). Each [s] is
    [Snapshot.of_state ~sched:(scheduler lp) ~viewer (state lp)] for that
    player, so it also carries the Professor's energy and cooldowns. *)

(** {1 Replaying recorded inputs} *)

val replay : t -> event list list -> t
(** [replay lp frames] runs one [tick] per element of [frames], handling that
    element's events, in order, just before its tick. So [replay lp [ []; [] ]]
    is two ticks with no input, and
    [replay lp [ [ Key_down (1, Right) ]; []; [ Key_up (1, Right) ] ]] moves
    student 1 right on the first two ticks and not on the third. Used by the
    tests to check who is still standing after a recorded game. *)
