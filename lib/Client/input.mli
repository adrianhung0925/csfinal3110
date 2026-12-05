(** The arrow keys one player is holding, built from the browser's key events.

    The browser reports the keyboard one event at a time: a key goes down
    (repeatedly, while it is held), a key comes up, or the page loses focus.
    This module keeps track of which arrow keys are held and reports each real
    change as a [change], which the browser client (demo/demo.ml) sends to the
    server as an [Input_message] (see [to_message]). Auto-repeated presses of a
    key that is already held are not changes, so they are never sent, and losing
    focus releases every held key, so a student never keeps moving after the
    player switches tabs.

    Arrow keys are [Gameloop.key] and are named as in [Gameloop.key_of_string],
    so the client and the server agree on them by construction.

    This module is pure and does not touch the browser, so it can be tested
    without opening a page. *)

(** Something the browser reported about the keyboard.
    - [Key_down name]: the key named [name] (a [KeyboardEvent.key] value such as
      ["ArrowUp"]) was pressed, or is auto-repeating while held.
    - [Key_up name]: the key named [name] was released.
    - [Blur]: the page lost focus, for example because the player switched tabs.
      The browser will not report the releases, so every held key counts as
      released. *)
type event =
  | Key_down of string
  | Key_up of string
  | Blur

(** A change in which arrow keys are held: [Pressed k] when [k] starts being
    held, [Released k] when it stops. *)
type change =
  | Pressed of Gameloop.key
  | Released of Gameloop.key

type t
(** The set of arrow keys currently held. *)

val empty : t
(** [empty] holds no keys. *)

val held : Gameloop.key -> t -> bool
(** [held k keys] is whether [k] is held in [keys]. *)

val to_dir : t -> State.dir
(** [to_dir keys] is the [State.dir] whose fields say which keys [keys] holds.
    Opposite keys are both reported; [State.step] cancels them. *)

val update : event -> t -> t * change list
(** [update e keys] is [(keys', changes)], where [keys'] is the set held after
    [e] and [changes] lists what [e] changed:
    - [Key_down name] for an arrow key not yet held: it is added, with
      [[Pressed k]]. If it is already held (auto-repeat), nothing changes and
      [changes] is [[]].
    - [Key_up name] for a held arrow key: it is removed, with [[Released k]]. If
      it is not held, [changes] is [[]].
    - [Blur]: every key is released, with one [Released] per key that was held,
      in the order [Up], [Down], [Left], [Right].
    - [Key_down] or [Key_up] of a key that is not an arrow key changes nothing.

    For example, [update (Key_down "ArrowUp") empty] holds only [Up] and gives
    [[Pressed Up]], and pressing ["ArrowUp"] again gives [[]]. *)

val to_message : change -> Input_message.t
(** [to_message c] is the message that tells the server about [c]:
    [Input_message.Key_down k] for [Pressed k] and [Input_message.Key_up k] for
    [Released k]. *)

val can_move : State.standing option -> bool
(** [can_move standing] is whether a player with [standing] controls a square:
    [true] only for [Some Enrolled]. [None] means the player is not a student in
    the round yet. A [Dropped] student is a spectator, so the client ignores
    their arrow keys. *)

(** {1 Who this player is} *)

(** This player's part in the round, read from the latest snapshot.
    - [Professor]: the snapshot has no viewer ([viewer = None]). The Professor
      has no square; they start the semester and launch attacks.
    - [Student standing]: the snapshot's viewer is a student in the round, with
      that [standing].
    - [Watching]: the snapshot is for a viewer who is not a student in the
      round, for example someone who connected after it finished. They can only
      watch. *)
type role =
  | Professor
  | Student of State.standing
  | Watching

val role_of_snapshot : Snapshot.t -> role
(** [role_of_snapshot snap] is this player's role in [snap]: [Professor] if
    [snap.viewer] is [None], [Student s.standing] if [Snapshot.me snap] is
    [Some s], and [Watching] otherwise. *)

val standing_of_role : role -> State.standing option
(** [standing_of_role r] is [Some standing] for [Student standing], and [None]
    for [Professor] and [Watching], who have no square. So
    [can_move (standing_of_role r)] is true only for an enrolled student. *)

(** {1 The Professor's keys} *)

(** A Professor's command.
    - [Start]: begin the semester. The round waits in the lobby until then.
    - [Launch a]: launch attack [a]. The server's scheduler still decides
      whether it is allowed (energy, cooldown, round started). *)
type command =
  | Start
  | Launch of Pattern.id

val command_of_key : string -> command option
(** [command_of_key name] is the Professor's command for the browser key [name]
    (a [KeyboardEvent.key] value): [Some Start] for ["Enter"], and
    [Some (Launch a)] for the digit whose number is [Pattern.key a], from ["1"]
    for [Assignments] to ["5"] for [Prelim]. For example, ["3"] gives
    [Some (Launch Recursion)]. Every other key gives [None], including ["0"],
    ["6"] to ["9"], arrow keys, and the space bar. *)

val professor_command : role option -> string -> command option
(** [professor_command r name] is [command_of_key name] if [r] is
    [Some Professor], and [None] otherwise: a student, someone watching, or a
    player who has not received a snapshot yet has no Professor keys. *)

val command_message : command -> Input_message.t option
(** [command_message c] is the message that sends [c] to the server, or [None]
    if the server's protocol has no message for [c] yet. Until [Input_message]
    has [START] and [LAUNCH:1] to [LAUNCH:5] (Anthony), only
    [Launch Assignments] can be sent, as [Input_message.Launch_assignments];
    [Start] and the other attacks give [None]. *)
