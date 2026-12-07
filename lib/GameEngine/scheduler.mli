(** The Professor's energy bar, attack cooldowns, and running attacks.

    The Professor has an energy bar that refills a little every tick. Launching
    an attack burns that attack's [Pattern.cost] from the bar and starts its
    [Pattern.cooldown]. A launch is rejected if the attack is still cooling
    down or the bar does not have enough energy. Different attacks may run at
    the same time; each one produces bullets until its [Pattern.duration] is
    over.

    This module is pure: every function returns a new value, and randomness
    comes only from the [Random.State.t] passed to [tick].

    Each server tick, [Gameloop] calls [request] (if the Professor pressed a
    key) before [tick]. With that order, an attack launched on tick [T] can be
    launched again on tick [T + Pattern.cooldown a]. *)

type config = {
  max_energy : float;  (** Size of the energy bar, e.g. [100.]. Positive. *)
  refill_per_tick : float;
      (** Energy regained every tick, e.g. [0.267] (about 8 per second at 30
          ticks per second, so an empty bar refills in about 12.5 seconds).
          Nonnegative. *)
}
(** The numbers that control the energy bar. Each attack's own cost, cooldown,
    and duration are in [Pattern]. *)

type t
(** The Professor's energy, each attack's remaining cooldown, and the attacks
    currently running. *)

(** Why a launch was refused. [Not_running]: the round is not in progress
    (still in the lobby, or finished). [On_cooldown n]: this attack can be
    launched again in [n] ticks. [Not_enough_energy]: the bar has less energy
    than the attack costs. *)
type reject =
  | Not_running
  | On_cooldown of int
  | Not_enough_energy

val default_config : config
(** [default_config] is a bar of [100.] that refills [0.267] per tick. *)

val init : config -> t
(** [init c] is a full energy bar ([c.max_energy]), no cooldowns, and no
    attacks running. Raises [Invalid_argument] if [c.max_energy] is not
    positive or [c.refill_per_tick] is negative. *)

val request : running:bool -> Pattern.id -> t -> (t, reject) result
(** [request ~running a s] is the Professor trying to launch [a]. [running] is
    whether the round is in progress ([State.phase st = State.Running]).

    The checks happen in this order, and the first one that fails is the
    reason given:
    + if not [running]: [Error Not_running];
    + if [a]'s cooldown has [n > 0] ticks left: [Error (On_cooldown n)];
    + if the energy is less than [Pattern.cost a]: [Error Not_enough_energy].

    Otherwise it is [Ok s'], where [s'] has [Pattern.cost a] less energy, [a]'s
    cooldown set to [Pattern.cooldown a], and a new run of [a] starting at
    elapsed tick [0]. A rejected request leaves [s] unchanged.

    For example, with a full bar of [100.], launching [Prelim] (cost 80) leaves
    [20.]; launching [Concurrency] (cost 25) right after is [Error
    Not_enough_energy], while [Assignments] (cost 15) is accepted and leaves
    [5.]. *)

val tick :
  State.config ->
  ticks_left:int ->
  Random.State.t ->
  t ->
  t * State.bullet list
(** [tick c ~ticks_left rng s] advances the scheduler by one tick and is
    [(s', bullets)], where [ticks_left] is the semester's ticks left
    ([State.ticks_left st]):
    + Every running attack produces
      [Pattern.bullets_at a ~elapsed ~ticks_left c rng] for its current
      elapsed tick; [bullets] is all of them, from the attack
      launched earliest to the latest. Then each run's elapsed tick goes up by
      1, and runs that reach their [Pattern.duration] stop.
    + Every positive cooldown goes down by 1.
    + Energy goes up by [refill_per_tick], but never above [max_energy].

    The same attack may have more than one run going at once if its cooldown
    is shorter than its duration. *)

(** {1 Reading the scheduler (for the Professor's attack bar)} *)

val config : t -> config
(** [config s] is the configuration [s] was created with. *)

val energy : t -> float
(** [energy s] is the current energy, between [0.] and [max_energy]. *)

val cooldown_left : Pattern.id -> t -> int
(** [cooldown_left a s] is the number of ticks before [a] can be launched
    again; [0] means it is ready (if there is enough energy). *)

val running : t -> Pattern.id list
(** [running s] is the attacks currently producing bullets, launched earliest
    first. An attack appears once per run, so it can appear more than once. *)
