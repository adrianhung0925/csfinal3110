type id =
  | Assignments
  | Concurrency
  | Recursion
  | Pattern_matching
  | Prelim
  | Final_exam

let all = [ Assignments; Concurrency; Recursion; Pattern_matching; Prelim ]
let every = all @ [ Final_exam ]

(******************************************************************************)
(* The attack table: every number the Professor's attack bar depends on. *)

type info = {
  key : int;
  name : string;
  cost : float;
  cooldown : int;  (** ticks *)
  duration : int;  (** ticks the attack keeps producing bullets *)
  damage : float;  (** GPA lost per hit by this attack's bullets *)
  max_uses : int option;  (** launches allowed per round; [None] = no limit *)
  from_quarter : int;  (** first quarter of the semester it can be launched in *)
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
        damage = 0.12;
        max_uses = None;
        from_quarter = 1;
      }
  | Concurrency ->
      {
        key = 2;
        name = "Concurrency";
        cost = 25.;
        cooldown = 45;
        duration = 150;
        damage = 0.12;
        max_uses = None;
        from_quarter = 1;
      }
  | Recursion ->
      {
        key = 3;
        name = "Recursion";
        cost = 30.;
        cooldown = 60;
        duration = 150;
        damage = 0.12;
        max_uses = None;
        from_quarter = 1;
      }
  | Pattern_matching ->
      {
        key = 4;
        name = "Pattern matching";
        cost = 50.;
        cooldown = 60;
        duration = 180;
        damage = 0.12;
        max_uses = None;
        from_quarter = 1;
      }
  | Prelim ->
      {
        key = 5;
        name = "Prelim";
        cost = 100.;
        cooldown = 150;
        duration = 300;
        damage = 0.2;
        max_uses = Some 3;
        from_quarter = 1;
      }
  | Final_exam ->
      {
        key = 5;
        name = "Final exam";
        cost = 0.;
        cooldown = 150;
        duration = 360;
        damage = 0.2;
        max_uses = Some 1;
        from_quarter = 4;
      }

let key a = (info a).key
let of_key n = List.find_opt (fun a -> key a = n) all
let name a = (info a).name
let cost a = (info a).cost
let cooldown a = (info a).cooldown
let duration a = (info a).duration
let max_uses a = (info a).max_uses
let from_quarter a = (info a).from_quarter

(******************************************************************************)
(* How each attack moves. Speeds are in units per tick, sizes in units. *)

(* Assignments: a word "A1" to "A4" every [assign_every] ticks. The level goes up
   with each quarter of the semester (A1 in the first quarter, A4 in the last).
   Level n has cells of [assign_cell + n * assign_cell_step] and speed
   [assign_speed + n * assign_speed_step], so later assignments are bigger and
   faster. *)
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
let pm_gap_students = 6.
let pm_speed = 2.5

(* Prelim: the other attacks, each started at its own tick. *)
let prelim_script =
  [
    (Assignments, 0); (Concurrency, 40); (Recursion, 80); (Pattern_matching, 120);
  ]

(* Final exam, in three acts:
   1. "Closing in" (ticks 0 and [final_ring2]): a wall of circles along the
      whole border of the arena shrinks toward the center, reaching it after
      [final_ring_ticks] ticks, with one gap [final_gap_students] students wide
      at a random place. The gap shrinks with the wall, so students must slip
      out through it early.
   2. "FINAL" (tick [final_word1]) and "EXAM" (tick [final_word2]): giant words
      sweep across from opposite sides at random heights. Only the letters'
      drawn cells hurt, so the holes inside letters are safe spots.
   3. "Pencils down" (from tick [final_rain_start]): every [final_rain_every]
      ticks, [final_rain_count] small circles fall from random places at the
      top. *)
let final_ring2 = 100
let final_ring_ticks = 150
let final_ring_spacing = 20.
let final_ring_radius = 5.
let final_gap_students = 6.
let final_word1 = 180
let final_word2 = 240
let final_word_cell = 10.
let final_word_speed = 3.
let final_rain_start = 300
let final_rain_every = 6
let final_rain_count = 2
let final_rain_radius = 5.
let final_rain_speed = 3.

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

let quarter (c : State.config) ~ticks_left =
  let passed = c.semester_ticks - ticks_left in
  let q = 1 + (4 * passed / c.semester_ticks) in
  if q < 1 then 1 else if q > 4 then 4 else q

(** [assignment_level c ~ticks_left] is the level of an assignment launched
    with [ticks_left] ticks of the semester left: the quarter of the semester,
    so 1 in the first quarter up to 4 in the last. *)
let assignment_level (c : State.config) ~ticks_left = quarter c ~ticks_left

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

(** [border_point c s] is the point at distance [s] along the arena's border,
    walking clockwise from the top-left corner. *)
let border_point (c : State.config) s =
  let w = c.arena_w and h = c.arena_h in
  if s < w then (s, 0.)
  else if s < w +. h then (w, s -. w)
  else if s < (2. *. w) +. h then (w -. (s -. w -. h), h)
  else (0., h -. (s -. (2. *. w) -. h))

(** [closing_ring c rng] is the "Closing in" wall: circles every
    [final_ring_spacing] along the border, all moving straight at the center so
    that they reach it together after [final_ring_ticks] ticks, except those in
    one gap at a random place. Random draw: where the gap is. *)
let closing_ring (c : State.config) rng =
  let perimeter = 2. *. (c.arena_w +. c.arena_h) in
  let gap = final_gap_students *. c.student_size in
  let gap_middle = Random.State.float rng perimeter in
  let in_gap s =
    (* Distance along the border, going round the shorter way. *)
    let d = Float.abs (s -. gap_middle) in
    Float.min d (perimeter -. d) < gap /. 2.
  in
  let n = int_of_float (perimeter /. final_ring_spacing) in
  let cx = c.arena_w /. 2. and cy = c.arena_h /. 2. in
  let t = float_of_int final_ring_ticks in
  List.filter_map
    (fun i ->
      let s = float_of_int i *. final_ring_spacing in
      if in_gap s then None
      else
        let x, y = border_point c s in
        Some
          (bullet Final_exam ~x ~y
             ~vx:((cx -. x) /. t)
             ~vy:((cy -. y) /. t)
             (Shape.Circle { radius = final_ring_radius })))
    (List.init n Fun.id)

(** [final_word c rng text ~from_left] is [text] in giant letters entering from
    the left or right edge at a random height. Random draw: the height. *)
let final_word (c : State.config) rng text ~from_left =
  let shape = Shape.Text { text; cell = final_word_cell } in
  let hw, hh = Shape.half_extents shape in
  let y = random_between rng hh (c.arena_h -. hh) in
  if from_left then
    bullet Final_exam ~x:(-.hw) ~y ~vx:final_word_speed ~vy:0. shape
  else
    bullet Final_exam ~x:(c.arena_w +. hw) ~y ~vx:(-.final_word_speed) ~vy:0.
      shape

(** [pencils_down c rng] is [final_rain_count] small circles falling from
    random places at the top. Random draws: one x per circle. *)
let pencils_down (c : State.config) rng =
  List.init final_rain_count (fun _ ->
      let x = random_between rng 0. c.arena_w in
      bullet Final_exam ~x ~y:(-.final_rain_radius) ~vx:0. ~vy:final_rain_speed
        (Shape.Circle { radius = final_rain_radius }))

(** [final_exam c ~elapsed rng] is the Final exam's bullets on tick [elapsed]
    of its run. *)
let final_exam (c : State.config) ~elapsed rng =
  if elapsed = 0 || elapsed = final_ring2 then closing_ring c rng
  else if elapsed = final_word1 then
    [ final_word c rng "FINAL" ~from_left:false ]
  else if elapsed = final_word2 then [ final_word c rng "EXAM" ~from_left:true ]
  else if
    elapsed >= final_rain_start && (elapsed - final_rain_start) mod final_rain_every = 0
  then pencils_down c rng
  else []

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
  | Final_exam -> final_exam c ~elapsed rng
