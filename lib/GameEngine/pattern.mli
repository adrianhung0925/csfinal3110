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
  | Final_exam
      (** The finale, which takes over key 5 once all three Prelims are used:
          a wall of bullets closing in from the whole border with one gap, the
          giant words "FINAL" and "EXAM" sweeping across (the holes in the
          letters are safe), and a closing rain of small bullets. Free, usable
          once, and only in the last quarter of the semester. *)

val all : id list
(** [all] is the five attacks on the attack bar's keys, in key order:
    [[Assignments; Concurrency; Recursion; Pattern_matching; Prelim]].
    [Final_exam] is not in it: it shares key 5 with [Prelim]. *)

val every : id list
(** [every] is every attack: [all] followed by [Final_exam]. *)

val key : id -> int
(** [key a] is the number key that launches [a]: [1] for [Assignments] up to
    [5] for [Prelim] and also for [Final_exam], which replaces [Prelim] on that
    key once it is used up (see [Scheduler.on_key]). *)

val of_key : int -> id option
(** [of_key n] is [Some a] for the attack [a] in [all] with [key a = n], or
    [None] for any other number. For example, [of_key 3] is [Some Recursion],
    [of_key 5] is [Some Prelim], and [of_key 9] is [None]. *)

val name : id -> string
(** [name a] is the label shown on the attack bar, e.g. ["Pattern matching"]. *)

val cost : id -> float
(** [cost a] is the energy [a] burns when launched. Proposed:
    Assignments 15, Concurrency 25, Recursion 30, Pattern matching 50, Prelim
    100 (a full bar), Final exam 0 (free). Never negative. *)

val cooldown : id -> int
(** [cooldown a] is the number of ticks after launching [a] before [a] can be
    launched again. Kept short so that energy, not cooldowns, is the main
    limit. Positive. Proposed (at 30 ticks per second): Assignments 30 (1 s),
    Concurrency 45, Recursion 60, Pattern matching 60, Prelim 150 (5 s). *)

val duration : id -> int
(** [duration a] is the number of ticks [a] keeps producing bullets once
    launched. Positive. Proposed: Assignments 90, Concurrency 150, Recursion
    150, Pattern matching 180, Prelim 300, Final exam 360. *)

val max_uses : id -> int option
(** [max_uses a] is [Some n] if [a] can be launched at most [n] times in one
    round, or [None] if there is no limit. [Prelim] has [Some 3] and
    [Final_exam] [Some 1]; every other attack has [None]. *)

val quarter : State.config -> ticks_left:int -> int
(** [quarter c ~ticks_left] is which quarter of the semester it is when
    [ticks_left] ticks are left: [1] in the first quarter up to [4] in the last.
    With a 5400-tick semester, [4051] ticks left is quarter 1, [4050] is
    quarter 2, and [1350] or fewer is quarter 4. *)

val from_quarter : id -> int
(** [from_quarter a] is the first quarter of the semester in which [a] can be
    launched: [4] for [Final_exam], [1] for every other attack. *)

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
