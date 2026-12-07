type id =
  | Assignments
  | Concurrency
  | Recursion
  | Pattern_matching
  | Prelim

let all = [ Assignments; Concurrency; Recursion; Pattern_matching; Prelim ]

(******************************************************************************)
(* The attack table: every number the Professor's attack bar depends on. *)

type info = {
  key : int;
  name : string;
  cost : float;
  cooldown : int;  (** ticks *)
  duration : int;  (** ticks the attack keeps producing bullets *)
  damage : float;  (** GPA lost per hit by this attack's bullets *)
}

let info a =
  match a with
  | Assignments ->
      {
        key = 1;
        name = "Assignments";
        cost = 15.;
        cooldown = 30;
        duration = 90;
        damage = 0.15;
      }
  | Concurrency ->
      {
        key = 2;
        name = "Concurrency";
        cost = 25.;
        cooldown = 45;
        duration = 150;
        damage = 0.15;
      }
  | Recursion ->
      {
        key = 3;
        name = "Recursion";
        cost = 30.;
        cooldown = 60;
        duration = 150;
        damage = 0.15;
      }
  | Pattern_matching ->
      {
        key = 4;
        name = "Pattern matching";
        cost = 50.;
        cooldown = 60;
        duration = 180;
        damage = 0.15;
      }
  | Prelim ->
      {
        key = 5;
        name = "Prelim";
        cost = 80.;
        cooldown = 150;
        duration = 300;
        damage = 0.25;
      }

let key a = (info a).key
let of_key n = List.find_opt (fun a -> key a = n) all
let name a = (info a).name
let cost a = (info a).cost
let cooldown a = (info a).cooldown
let duration a = (info a).duration

(******************************************************************************)
(* How each attack moves. Speeds are in units per tick, sizes in units. *)

(* Assignments: a word "A1" to "A4" every [assign_every] ticks. The level goes up
   with each quarter of the semester (A1 in the first quarter, A4 in the last).
   Level n has cells of [assign_cell + n * assign_cell_step] and speed
   [assign_speed + n * assign_speed_step], so later assignments are bigger and
   faster. *)
let assign_levels = 4
let assign_every = 45
let assign_cell = 6.
let assign_cell_step = 2.
let assign_speed = 2.
let assign_speed_step = 1.

(* Concurrency: every [conc_every] ticks, one of two streams (picked at random)
   drops its word from the top. *)
let conc_every = 10
let conc_words = [| "LWT"; "ASYNC" |]
let conc_cell = 4.
let conc_speed = 3.

(* Recursion: one big circle falls from the top; every [rec_every] ticks each
   newest copy produces two smaller copies that spread sideways. *)
let rec_every = 30
let rec_radii = [| 24.; 14.; 8.; 5. |]
let rec_speed = 2.
let rec_spread = 1.5

(* Pattern matching: every [pm_every] ticks a bar falls from the top with one
   gap of [pm_gap_students] student widths. *)
let pm_every = 45
let pm_bar_h = 12.
let pm_gap_students = 5.
let pm_speed = 2.5

(* Prelim: the other attacks, each started at its own tick. *)
let prelim_script =
  [
    (Assignments, 0); (Concurrency, 40); (Recursion, 80); (Pattern_matching, 120);
  ]

(******************************************************************************)
(* Making bullets *)

(** [bullet a ~x ~y ~vx ~vy shape] is a bullet of attack [a] at [(x, y)] moving
    by [(vx, vy)] each tick. *)
let bullet a ~x ~y ~vx ~vy shape : State.bullet =
  {
    center = { State.x; y };
    vel = { State.x = vx; y = vy };
    shape;
    damage = (info a).damage;
  }

(** [random_between rng lo hi] is a random float from [lo] to [hi], or [lo] if
    [hi < lo]. *)
let random_between rng lo hi =
  if hi <= lo then lo else lo +. Random.State.float rng (hi -. lo)

(** [assignment_level c ~ticks_left] is the level of an assignment launched
    with [ticks_left] ticks of the semester left: 1 in the first quarter of the
    semester, 2 in the second, 3 in the third and 4 in the last. *)
let assignment_level (c : State.config) ~ticks_left =
  let passed = c.semester_ticks - ticks_left in
  let level = 1 + (assign_levels * passed / c.semester_ticks) in
  if level < 1 then 1 else if level > assign_levels then assign_levels else level

(** [assignment c ~ticks_left rng] is one assignment word entering from the left
    or right edge at a random height. Random draws, in order: side, height. *)
let assignment (c : State.config) ~ticks_left rng =
  let level = assignment_level c ~ticks_left in
  let from_left = Random.State.bool rng in
  let n = float_of_int level in
  let shape =
    Shape.Text
      {
        text = "A" ^ string_of_int level;
        cell = assign_cell +. (n *. assign_cell_step);
      }
  in
  let speed = assign_speed +. (n *. assign_speed_step) in
  let hw, hh = Shape.half_extents shape in
  let y = random_between rng hh (c.arena_h -. hh) in
  (* Start just outside, touching the edge, and move inward. *)
  if from_left then bullet Assignments ~x:(-.hw) ~y ~vx:speed ~vy:0. shape
  else bullet Assignments ~x:(c.arena_w +. hw) ~y ~vx:(-.speed) ~vy:0. shape

(** [concurrency_word c rng] is the word of one randomly chosen stream, falling
    from the top. Stream 0 is a third of the way across; stream 1 two thirds. *)
let concurrency_word (c : State.config) rng =
  let stream = Random.State.int rng 2 in
  let shape = Shape.Text { text = conc_words.(stream); cell = conc_cell } in
  let _, hh = Shape.half_extents shape in
  let x = c.arena_w *. float_of_int (stream + 1) /. 3. in
  bullet Concurrency ~x ~y:(-.hh) ~vx:0. ~vy:conc_speed shape

(** [recursion_copies c k] is the (position, velocity) of every copy made at
    split [k]: [k = 0] is the original circle; each later split replaces every
    copy with two, placed where that copy has moved to by then, spreading
    sideways by [rec_spread * k] more. There are [2^k] copies. *)
let rec recursion_copies (c : State.config) k =
  if k = 0 then [ ((c.arena_w /. 2., -.rec_radii.(0)), (0., rec_speed)) ]
  else
    let t = float_of_int rec_every in
    let spread = rec_spread *. float_of_int k in
    List.concat_map
      (fun ((x, y), (vx, vy)) ->
        let x' = x +. (vx *. t) and y' = y +. (vy *. t) in
        [ ((x', y'), (vx -. spread, vy)); ((x', y'), (vx +. spread, vy)) ])
      (recursion_copies c (k - 1))

(** [match_bar c rng] is the one or two rectangles of a falling bar, with one
    gap at a random place. *)
let match_bar (c : State.config) rng =
  let gap = pm_gap_students *. c.student_size in
  let gap_x = random_between rng 0. (c.arena_w -. gap) in
  let y = -.(pm_bar_h /. 2.) in
  let piece left right =
    let w = right -. left in
    bullet Pattern_matching
      ~x:(left +. (w /. 2.))
      ~y ~vx:0. ~vy:pm_speed
      (Shape.Rect { w; h = pm_bar_h })
  in
  (if gap_x > 0. then [ piece 0. gap_x ] else [])
  @ if gap_x +. gap < c.arena_w then [ piece (gap_x +. gap) c.arena_w ] else []

let rec bullets_at a ~elapsed ~ticks_left c rng =
  match a with
  | Assignments ->
      if elapsed mod assign_every = 0 then [ assignment c ~ticks_left rng ]
      else []
  | Concurrency ->
      if elapsed mod conc_every = 0 then [ concurrency_word c rng ] else []
  | Recursion ->
      let k = elapsed / rec_every in
      if elapsed mod rec_every = 0 && k < Array.length rec_radii then
        List.map
          (fun ((x, y), (vx, vy)) ->
            bullet Recursion ~x ~y ~vx ~vy
              (Shape.Circle { radius = rec_radii.(k) }))
          (recursion_copies c k)
      else []
  | Pattern_matching -> if elapsed mod pm_every = 0 then match_bar c rng else []
  | Prelim ->
      List.concat_map
        (fun (part, start) ->
          let e = elapsed - start in
          if e >= 0 && e < duration part then
            List.map
              (fun (b : State.bullet) ->
                { b with damage = (info Prelim).damage })
              (bullets_at part ~elapsed:e ~ticks_left c rng)
          else [])
        prelim_script
