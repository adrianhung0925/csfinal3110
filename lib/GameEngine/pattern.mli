(** The Professor's attacks, described as data.

    Each attack has a number key, a name for the attack bar, an energy cost, a
    cooldown, a duration, and a script that says which bullets appear on each
    tick while it runs. All of these numbers live in one table in pattern.ml,
    so balancing the game means editing that table.*)

(** One of the Professor's attacks, in attack-bar order. *)
type id =
  | Assignments
      (** An assignment name such as ["A1"] spelled out in giant block text that
          sweeps across the arena. Later in the semester the assignments get
          harder: "A2" to "A4" are bigger and faster. *)
  | Concurrency  (** Two streams of falling text that interleave randomly. *)
  | Recursion
      (** A large projectile that keeps splitting into smaller copies. *)
  | Pattern_matching
      (** Bars ("match arms") that sweep across the arena, each with one gap. *)
  | Prelim  (** A long combination of all the attacks above. *)

val all : id list
(** [all] is every attack in attack-bar order:
    [[Assignments; Concurrency; Recursion; Pattern_matching; Prelim]]. *)

val key : id -> int
(** [key a] is the number key that launches [a]: [1] for [Assignments] up to
    [5] for [Prelim]. *)

val of_key : int -> id option
(** [of_key n] is [Some a] if [key a = n], or [None] for any other number. For
    example, [of_key 3] is [Some Recursion] and [of_key 9] is [None]. *)

val name : id -> string
(** [name a] is the label shown on the attack bar, e.g. ["Pattern matching"]. *)

val cost : id -> float
(** [cost a] is the energy [a] burns when launched. Positive. Proposed:
    Assignments 15, Concurrency 25, Recursion 30, Pattern matching 35, Prelim
    80. *)

val cooldown : id -> int
(** [cooldown a] is the number of ticks after launching [a] before [a] can be
    launched again. Kept short so that energy, not cooldowns, is the main
    limit. Positive. Proposed (at 30 ticks per second): Assignments 30 (1 s),
    Concurrency 45, Recursion 60, Pattern matching 60, Prelim 150 (5 s). *)

val duration : id -> int
(** [duration a] is the number of ticks [a] keeps producing bullets once
    launched. Positive. Proposed: Assignments 90, Concurrency 150, Recursion
    150, Pattern matching 180, Prelim 300. *)

val bullets_at :
  id ->
  elapsed:int ->
  ticks_left:int ->
  State.config ->
  Random.State.t ->
  State.bullet list
(** [bullets_at a ~elapsed ~ticks_left c rng] is the bullets that attack [a]
    adds on tick [elapsed] of its run, counting from [0] on the tick it is
    launched, in an arena described by [c], when the semester has [ticks_left]
    ticks left. It is often [[]] (an attack need not add bullets every tick).
    Every bullet starts inside the arena or touching its edge and moves inward.
    The only randomness is drawn from [rng], so the same seed and the same calls
    give the same bullets.

    [ticks_left] sets the level of Assignments words: "A1" in the first quarter
    of the semester, "A2" in the second, "A3" in the third and "A4" in the last.
    For example, with a 5400-tick semester, a word launched with 5400 ticks left
    is "A1" and one launched with 1000 ticks left is "A4". Other attacks do not
    depend on it. Requires: [0 <= elapsed < duration a] and
    [0 <= ticks_left <= c.semester_ticks]. *)
