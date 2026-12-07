open Js_of_ocaml

let background_color = "#151923"
let border_color = "#A8B9B0"
let other_player_color = "#FFF0AC"
let curr_player_color = "#E0A03F"
let projectile_color = "#9e2a2b"
let dangerous_attack_color = "#540b0e"

(**Returns the canvas element in the DOM, given the id.*)
let get_canvas (id : string) : Dom_html.canvasElement Js.t =
  Option.get (Dom_html.getElementById_coerce id Dom_html.CoerceTo.canvas)

let canvas = get_canvas "game-canvas"
let ctx = canvas##getContext Dom_html._2d_

(* Logical (CSS) size of the game area. *)
let logical_width = 800.
let logical_height = 600.

(* Match the canvas backing store to the screen's pixel density so drawing stays
   crisp on high-DPI (e.g. Retina) displays, then scale the context so we can
   keep drawing in 800x600 logical coordinates. Called again whenever the window
   is resized or zoomed, since that changes devicePixelRatio. *)
let setup_canvas () =
  let dpr =
    Js.Optdef.case
      (Js.Unsafe.get Dom_html.window "devicePixelRatio")
      (fun () -> 1.)
      (fun r -> Js.float_of_number r)
  in
  let dpr = if dpr > 0. then dpr else 1. in
  let w = int_of_float (Float.round (logical_width *. dpr)) in
  let h = int_of_float (Float.round (logical_height *. dpr)) in
  (* Resizing the canvas reallocates its pixel buffer and resets the context, so
     only do it when the size actually changed (first frame, zoom, or moving to
     a screen with a different pixel density). *)
  if canvas##.width <> w || canvas##.height <> h then begin
    canvas##.width := w;
    canvas##.height := h;
    canvas##.style##.width := Js.string (Printf.sprintf "%.0fpx" logical_width);
    canvas##.style##.height
    := Js.string (Printf.sprintf "%.0fpx" logical_height);
    ctx##setTransform (Js.number_of_float dpr) (Js.number_of_float 0.)
      (Js.number_of_float 0.) (Js.number_of_float dpr) (Js.number_of_float 0.)
      (Js.number_of_float 0.)
  end

(**Converts float to JS number.*)
let num = Js.number_of_float

(* Top-left corner of the arena on the canvas, in logical coordinates. *)
let arena_x = 100.
let arena_y = 100.

(**Draws the arena, given the config*)
let draw_arena (config : State.config) =
  (* Draw background *)
  ctx##.fillStyle := Js.string background_color;
  ctx##fillRect (num 0.) (num 0.) (num logical_width) (num logical_height);

  (* Draw arena border *)
  ctx##.strokeStyle := Js.string border_color;
  ctx##.lineWidth := num 2.;
  ctx##strokeRect (num arena_x) (num arena_y) (num config.arena_w)
    (num config.arena_h)

(* While a student is invulnerable after a hit, their square blinks: it is
   dimmed for [blink_ticks] ticks, then normal for [blink_ticks] ticks, and so
   on. It is dimmed rather than hidden so players never lose their square. *)
let blink_ticks = 4
let blink_alpha = 0.25

(* A student sees everyone else at 10% opacity, so their own square stands out.
   The Professor, who has no square, sees everyone solid. *)
let others_alpha = 0.1

(** [dimmed s] is whether [s]'s square is in the dim half of a blink: [s.invuln]
    counts down from 30 after a hit, so a hit starts dimmed (30 / 4 = 7, odd). *)
let dimmed (s : State.student) =
  s.invuln > 0 && (s.invuln / blink_ticks) mod 2 = 1

(** [health_color start_gpa gpa] is the colour of another student with [gpa]
    out of [start_gpa]: its hue goes from green (120) at full GPA through yellow
    and orange to red (0) at 0.0. *)
let health_color start_gpa gpa =
  let frac = Float.max 0. (Float.min 1. (gpa /. start_gpa)) in
  Printf.sprintf "hsl(%.0f, 75%%, 55%%)" (120. *. frac)

(**Draws player if alive, provided with the round's config, the viewer's id and
   the state of the student. Other students are coloured by their GPA and, for a
   student viewer, drawn at 10% opacity; every square blinks while the student is
   invulnerable.*)
let draw_player (config : State.config) (viewer : State.student_id option)
    (s : State.student) =
  if s.standing = State.Enrolled then begin
    let size = config.student_size in
    let x = arena_x +. s.pos.x -. (size /. 2.) in
    let y = arena_y +. s.pos.y -. (size /. 2.) in
    let fill_color =
      if viewer = Some s.id then curr_player_color
      else health_color config.start_gpa s.gpa
    in
    let base_alpha =
      if viewer <> None && viewer <> Some s.id then others_alpha else 1.
    in
    let alpha = if dimmed s then base_alpha *. blink_alpha else base_alpha in
    ctx##.fillStyle := Js.string fill_color;
    ctx##.globalAlpha := num alpha;
    ctx##fillRect (num x) (num y) (num size) (num size);
    ctx##.globalAlpha := num 1.
  end

(**Draws a circle with specified radius and position.*)
let draw_circle radius pos =
  let x = fst pos in
  let y = snd pos in
  ctx##.fillStyle := Js.string projectile_color;
  ctx##beginPath;
  ctx##arc (num x) (num y) (num radius) (num 0.)
    (num (2. *. Float.pi))
    Js._false;
  ctx##fill

(**Draws a rectangle with specified width, height and position.*)
let draw_rectangle w h pos =
  let x = fst pos -. (w /. 2.) in
  let y = snd pos -. (h /. 2.) in

  ctx##.fillStyle := Js.string projectile_color;
  ctx##fillRect (num x) (num y) (num w) (num h)

(**Draws [text] in a cell given position.*)
let draw_text text cell pos =
  let x, y = pos in
  let cols, rows = Shape.text_size text in

  (* Top-left corner of the entire text *)
  let start_x = x -. (float_of_int cols *. cell /. 2.) in
  let start_y = y -. (float_of_int rows *. cell /. 2.) in

  ctx##.fillStyle := Js.string projectile_color;

  List.iter
    (fun (col, row) ->
      let px = start_x +. (float_of_int col *. cell) in
      let py = start_y +. (float_of_int row *. cell) in

      ctx##fillRect (num px) (num py) (num cell) (num cell))
    (Shape.text_cells text)

(**Draws a bullet by pattern matching with Circle, Rect or Text.*)
let draw_bullet (bullet : State.bullet) =
  let x = arena_x +. bullet.center.x in
  let y = arena_y +. bullet.center.y in

  match bullet.shape with
  | Shape.Circle { radius } -> draw_circle radius (x, y)
  | Shape.Rect { w; h } -> draw_rectangle w h (x, y)
  | Shape.Text { text; cell } -> draw_text text cell (x, y)

(*Draws a single attack square in the attack bar, for the attack its key
  launches now (button [b] from the snapshot). A button with no uses left is
  drawn greyed out with "used"; a locked one (the Final exam before the last
  quarter) with "last quarter".*)
let render_single_attack_square energy x y (b : Snapshot.button) =
  let key = b.key in
  let name = b.name in
  let cost = b.cost in
  let cooldown = b.cooldown_left in
  let total_cooldown_curr_pattern = b.cooldown in
  let used_up = b.uses_left = Some 0 in
  let unusable = used_up || b.locked in
  let is_cooling_down = cooldown > 0 && not unusable in
  let available = cost <= energy && (not is_cooling_down) && not unusable in

  let slot_w = 112. in
  let slot_h = 56. in
  ctx##.fillStyle := Js.string background_color;

  ctx##fillRect (num x) (num y) (num slot_w) (num slot_h);

  (*border*)
  ctx##.strokeStyle :=
    Js.string (if available then curr_player_color else "#8b93a1");
  ctx##.lineWidth := num (if available then 2. else 1.);
  ctx##strokeRect (num x) (num y) (num slot_w) (num slot_h);

  (*key badge and number*)
  let badge = 18. in
  let bx = x +. 6. and by = y +. 6. in
  ctx##.fillStyle :=
    Js.string (if available then curr_player_color else "#8b93a1");
  ctx##fillRect (num bx) (num by) (num badge) (num badge);
  ctx##.font := Js.string "12px sans-serif";
  ctx##.textBaseline := Js.string "middle";
  ctx##.textAlign := Js.string "center";
  ctx##.fillStyle := Js.string background_color;
  ctx##fillText
    (Js.string (string_of_int key))
    (num (bx +. (badge /. 2.)))
    (num (by +. (badge /. 2.)));

  (*name and cost *)
  ctx##.textAlign := Js.string "left";
  ctx##.fillStyle :=
    Js.string (if available then other_player_color else "#8b93a1");
  (* Squeeze the name into the space between the badge and the slot's right
     edge, so long names like "Pattern matching" don't spill into the next
     slot. *)
  let name_x = x +. 30. in
  ctx##fillText_withWidth (Js.string name) (num name_x)
    (num (by +. (badge /. 2.)))
    (num (x +. slot_w -. 6. -. name_x));
  (* Red whenever the Professor can't afford it (even while cooling down),
     bright when the attack can be launched, grey while it is cooling down. *)
  ctx##.fillStyle :=
    Js.string
      (if unusable then "#8b93a1"
       else if energy < cost then "#e0605c"
       else if available then other_player_color
       else "#8b93a1");
  (* Limited attacks also show how many uses are left. *)
  let price =
    if cost = 0. then "free" else Printf.sprintf "cost %.0f" cost
  in
  let label =
    if used_up then "used"
    else if b.locked then "last quarter"
    else
      match b.uses_left with
      | Some n -> Printf.sprintf "%s, %d left" price n
      | None -> price
  in
  ctx##fillText (Js.string label) (num (x +. 6.)) (num (y +. slot_h -. 12.));

  (*cooldown overlay and seconds left *)
  if is_cooling_down then begin
    let frac =
      float_of_int cooldown /. float_of_int total_cooldown_curr_pattern
    in
    ctx##.fillStyle := Js.string "rgba(11, 13, 18, 0.7)";
    ctx##fillRect (num x) (num y) (num slot_w) (num (slot_h *. frac));
    ctx##.textAlign := Js.string "right";
    ctx##.fillStyle := Js.string other_player_color;
    ctx##fillText
      (Js.string (Printf.sprintf "%.1fs" (float_of_int cooldown /. 30.)))
      (num (x +. slot_w -. 6.))
      (num (y +. slot_h -. 12.))
  end

(*Draws the attack bar on Professor's screen.*)
let render_attack_bar (snapshot : Snapshot.t) =
  let (config : State.config) = snapshot.config in
  (* the bar starts at the arena's left edge, 32 units below its bottom edge *)
  let bar_y = arena_y +. config.arena_h +. 32. in

  List.iteri
    (fun i b ->
      render_single_attack_square snapshot.energy
        (arena_x +. (122. *. float_of_int i))
        bar_y b)
    snapshot.buttons

let timer_warn_color = "#e0605c"

(*Draws timer*)
let draw_timer (snapshot : Snapshot.t) =
  let (config : State.config) = snapshot.config in
  let total = config.semester_ticks in
  let left = max 0 snapshot.ticks_left in
  let frac =
    if total > 0 then float_of_int left /. float_of_int total else 0.
  in

  (* The track sits 40 units right of the arena and spans its full height. *)
  let track_x = arena_x +. config.arena_w +. 40. and track_y = arena_y in
  let track_w = 16. and track_h = config.arena_h in
  let fill_h = track_h *. frac in

  let color =
    if left * 4 > total * 3 then border_color (* A1: first quarter *)
    else if left * 2 > total then other_player_color (* A2 *)
    else if left * 4 > total then curr_player_color (* A3 *)
    else timer_warn_color (* A4: last quarter *)
  in

  (* track *)
  ctx##.fillStyle := Js.string "#0d1018";
  ctx##fillRect (num track_x) (num track_y) (num track_w) (num track_h);

  (* fill, anchored at the bottom so it drains downward *)
  ctx##.fillStyle := Js.string color;
  ctx##fillRect (num track_x)
    (num (track_y +. track_h -. fill_h))
    (num track_w) (num fill_h);

  (* track outline *)
  ctx##.strokeStyle := Js.string border_color;
  ctx##.lineWidth := num 1.;
  ctx##strokeRect (num track_x) (num track_y) (num track_w) (num track_h);

  (* quarter marks: A1 to A2 to A3 to A4 change points *)
  List.iter
    (fun q ->
      let y = track_y +. (track_h *. float_of_int q /. 4.) in
      ctx##beginPath;
      ctx##moveTo (num (track_x -. 4.)) (num y);
      ctx##lineTo (num (track_x +. track_w +. 4.)) (num y);
      ctx##stroke)
    [ 1; 2; 3 ];

  (* m:ss readout above the track, rounded up so it never shows 0:00 early *)
  let seconds = (left + 29) / 30 in
  ctx##.font := Js.string "14px sans-serif";
  ctx##.textAlign := Js.string "center";
  ctx##.textBaseline := Js.string "middle";
  ctx##.fillStyle := Js.string color;
  ctx##fillText
    (Js.string (Printf.sprintf "%d:%02d" (seconds / 60) (seconds mod 60)))
    (num (track_x +. (track_w /. 2.)))
    (num (track_y -. 18.))

(*Draws the lobby banner*)
let draw_lobby_banner (snapshot : Snapshot.t) (config : State.config) =
  match snapshot.viewer with
  | None -> ()
  | _ ->
      (* center of the arena *)
      let cx = arena_x +. (config.arena_w /. 2.)
      and cy = arena_y +. (config.arena_h /. 2.) in

      (* dim the arena so the banner stands out *)
      ctx##.fillStyle := Js.string "rgba(21, 25, 35, 0.85)";
      ctx##fillRect (num arena_x) (num arena_y) (num config.arena_w)
        (num config.arena_h);

      (* panel *)
      let w = 380. and h = 130. in
      ctx##.fillStyle := Js.string "#1d2230";
      ctx##fillRect
        (num (cx -. (w /. 2.)))
        (num (cy -. (h /. 2.)))
        (num w) (num h);
      ctx##.strokeStyle := Js.string curr_player_color;
      ctx##.lineWidth := num 2.;
      ctx##strokeRect
        (num (cx -. (w /. 2.)))
        (num (cy -. (h /. 2.)))
        (num w) (num h);

      ctx##.textAlign := Js.string "center";
      ctx##.textBaseline := Js.string "middle";

      (* title *)
      ctx##.font := Js.string "bold 24px sans-serif";
      ctx##.fillStyle := Js.string other_player_color;
      (* never wider than the panel minus 10px padding on each side *)
      ctx##fillText_withWidth
        (Js.string "Waiting for the Professor...")
        (num cx)
        (num (cy -. 30.))
        (num (w -. 20.));

      (* subtitle *)
      ctx##.font := Js.string "14px sans-serif";
      ctx##.fillStyle := Js.string border_color;
      ctx##fillText
        (Js.string "The semester starts when the Professor joins")
        (num cx) (num cy);

      (* how many students are already in *)
      let n = snapshot.enrolled in
      ctx##.fillStyle := Js.string curr_player_color;
      ctx##fillText
        (Js.string
           (Printf.sprintf "%d student%s enrolled" n
              (if n = 1 then "" else "s")))
        (num cx)
        (num (cy +. 30.))

(* x positions of the leaderboard's columns: rank and name are left-aligned from
   the arena's left edge, GPA and survived are right-aligned from its right
   edge. *)
let leaderboard_columns (config : State.config) =
  let right = arena_x +. config.arena_w in
  (arena_x +. 50., arena_x +. 90., right -. 140., right -. 50.)

(**Draws a single row in the leaderboard.*)
let draw_row_leaderboard (config : State.config) pos viewer
    (student : State.student) rank =
  let rank_x, name_x, gpa_x, survived_x = leaderboard_columns config in
  let y = arena_y +. 100. +. (26. *. float_of_int pos) in
  let is_me = viewer = Some student.id in
  ctx##.fillStyle :=
    Js.string (if is_me then curr_player_color else other_player_color);
  ctx##.font := Js.string "14px sans-serif";
  ctx##.textAlign := Js.string "left";
  ctx##fillText (Js.string (string_of_int rank)) (num rank_x) (num y);
  ctx##fillText (Js.string student.name) (num name_x) (num y);
  ctx##.textAlign := Js.string "right";
  ctx##fillText
    (Js.string (Printf.sprintf "%.2f" student.gpa))
    (num gpa_x) (num y);
  ctx##fillText
    (Js.string (Printf.sprintf "%ds" (student.survived / 30)))
    (num survived_x) (num y)

(*Draws entire leaderboard in the form of a table.*)
let draw_leaderboard (snapshot : Snapshot.t) config =
  let rank_x, name_x, gpa_x, survived_x = leaderboard_columns config in

  (* dim the arena *)
  ctx##.fillStyle := Js.string "rgba(21, 25, 35, 0.92)";
  ctx##fillRect (num arena_x) (num arena_y) (num config.arena_w)
    (num config.arena_h);

  ctx##.textBaseline := Js.string "middle";

  (* title, centered horizontally in the arena *)
  ctx##.textAlign := Js.string "center";
  ctx##.font := Js.string "bold 24px sans-serif";
  ctx##.fillStyle := Js.string other_player_color;
  ctx##fillText (Js.string "Final grades")
    (num (arena_x +. (config.arena_w /. 2.)))
    (num (arena_y +. 35.));

  (* header *)
  let header_y = arena_y +. 75. in
  ctx##.font := Js.string "12px sans-serif";
  ctx##.fillStyle := Js.string border_color;
  ctx##.textAlign := Js.string "left";
  ctx##fillText (Js.string "#") (num rank_x) (num header_y);
  ctx##fillText (Js.string "Name") (num name_x) (num header_y);
  ctx##.textAlign := Js.string "right";
  ctx##fillText (Js.string "GPA") (num gpa_x) (num header_y);
  ctx##fillText (Js.string "Survived") (num survived_x) (num header_y);

  let ranked_students = snapshot.leaderboard in

  let res =
    match snapshot.viewer with
    | None -> None (* Professor: nothing to find *)
    | Some me ->
        let rec helper (students : State.student list) n =
          match students with
          | [] -> None
          | h :: t -> if h.id = me then Some (h, n) else helper t (n + 1)
        in
        helper ranked_students 1
  in
  List.iteri
    (fun i student ->
      if i < 10 then
        draw_row_leaderboard config i snapshot.viewer student (i + 1))
    ranked_students;
  match res with
  | Some (me_student, rank) ->
      if rank > 10 then
        draw_row_leaderboard config 10 snapshot.viewer me_student rank
  | None -> ()

type death_anim = {
  x : float;
  y : float;
  start : int;
  mine : bool;
}

let prev_students : State.student list ref = ref []
let death_anims : death_anim list ref = ref []
let death_duration = 20

(*Keeps track of difference in student's state from the previous snapshot*)
let update_deaths (snapshot : Snapshot.t) =
  let now = snapshot.ticks_left in
  List.iter
    (fun (s : State.student) ->
      if s.standing = State.Dropped then
        match
          List.find_opt
            (fun (p : State.student) ->
              p.id = s.id && p.standing = State.Enrolled)
            !prev_students
        with
        | Some p ->
            death_anims :=
              {
                x = p.pos.x;
                y = p.pos.y;
                start = now;
                mine = snapshot.viewer = Some s.id;
              }
              :: !death_anims
        | None -> ())
    snapshot.students;
  prev_students := snapshot.students;
  death_anims :=
    List.filter
      (fun a ->
        let age = a.start - now in
        age >= 0 && age < death_duration)
      !death_anims

(**Draws death animation*)
let draw_death (snapshot : Snapshot.t) (a : death_anim) =
  let (config : State.config) = snapshot.config in
  let age = a.start - snapshot.ticks_left in
  let t = float_of_int age /. float_of_int death_duration in
  let cx = arena_x +. a.x and cy = arena_y +. a.y in
  let color = if a.mine then curr_player_color else other_player_color in
  ctx##save;
  ctx##.globalAlpha := num (1. -. t);

  (* shrinking square *)
  let size = config.student_size *. (1. -. t) in
  ctx##.fillStyle := Js.string color;
  ctx##fillRect
    (num (cx -. (size /. 2.)))
    (num (cy -. (size /. 2.)))
    (num size) (num size);

  (* expanding ring *)
  ctx##.strokeStyle := Js.string timer_warn_color;
  ctx##.lineWidth := num 3.;
  ctx##beginPath;
  ctx##arc (num cx) (num cy)
    (num (8. +. (30. *. t)))
    (num 0.)
    (num (2. *. Float.pi))
    Js._false;
  ctx##stroke;

  (* shards *)
  for k = 0 to 7 do
    let angle = float_of_int k *. Float.pi /. 4. in
    let d = 40. *. t in
    ctx##fillRect
      (num (cx +. (cos angle *. d) -. 2.))
      (num (cy +. (sin angle *. d) -. 2.))
      (num 4.) (num 4.)
  done;
  ctx##restore

(*Draws the viewer's own GPA in the left margin. Students only.*)
let draw_gpa (snapshot : Snapshot.t) =
  match Snapshot.me snapshot with
  | Some s ->
      let cx = arena_x /. 2. in
      let color =
        if s.State.gpa <= 1. then timer_warn_color
        else if s.State.gpa <= 2.5 then curr_player_color
        else border_color
      in
      ctx##.textAlign := Js.string "center";
      ctx##.textBaseline := Js.string "middle";

      ctx##.font := Js.string "12px sans-serif";
      ctx##.fillStyle := Js.string border_color;
      ctx##fillText (Js.string "GPA") (num cx) (num (arena_y +. 20.));

      ctx##.font := Js.string "bold 24px sans-serif";
      ctx##.fillStyle := Js.string color;
      ctx##fillText
        (Js.string (Printf.sprintf "%.2f" s.State.gpa))
        (num cx)
        (num (arena_y +. 48.))
  | None -> ()

(*Draws the spectator banner on a dropped student's screen.*)
let draw_spectator_banner (snapshot : Snapshot.t) =
  match Snapshot.me snapshot with
  | Some s when s.State.standing = State.Dropped ->
      let (config : State.config) = snapshot.config in
      (* same place as the Professor's attack bar: 32 units below the arena *)
      let x = arena_x and y = arena_y +. config.arena_h +. 32. in
      let w = config.arena_w and h = 56. in

      (* panel *)
      ctx##.fillStyle := Js.string "#1d2230";
      ctx##fillRect (num x) (num y) (num w) (num h);
      ctx##.strokeStyle := Js.string timer_warn_color;
      ctx##.lineWidth := num 2.;
      ctx##strokeRect (num x) (num y) (num w) (num h);

      ctx##.textAlign := Js.string "center";
      ctx##.textBaseline := Js.string "middle";

      (* title *)
      ctx##.font := Js.string "bold 18px sans-serif";
      ctx##.fillStyle := Js.string timer_warn_color;
      ctx##fillText
        (Js.string "You've been dropped")
        (num (x +. (w /. 2.)))
        (num (y +. 18.));

      (* subtitle: how long they lasted *)
      ctx##.font := Js.string "14px sans-serif";
      ctx##.fillStyle := Js.string border_color;
      ctx##fillText
        (Js.string
           (Printf.sprintf
              "Spectating until the semester ends. You survived %ds."
              (s.State.survived / 30)))
        (num (x +. (w /. 2.)))
        (num (y +. 40.))
  | _ -> ()

(*Draws the Professor's energy bar above the attack slots.*)
let draw_energy_bar (snapshot : Snapshot.t) =
  let (config : State.config) = snapshot.config in
  (* the track runs from 90 units right of the arena's left edge to its right
     edge, 12 units below the arena; the label fills the 90 units before it *)
  let track_x = arena_x +. 90. and track_y = arena_y +. config.arena_h +. 12. in
  let track_w = config.arena_w -. 90. and track_h = 10. in
  let frac =
    if snapshot.max_energy > 0. then
      Float.min 1. (Float.max 0. (snapshot.energy /. snapshot.max_energy))
    else 0.
  in

  (* track *)
  ctx##.fillStyle := Js.string "#0d1018";
  ctx##fillRect (num track_x) (num track_y) (num track_w) (num track_h);

  (* fill, growing left to right *)
  ctx##.fillStyle := Js.string curr_player_color;
  ctx##fillRect (num track_x) (num track_y)
    (num (track_w *. frac))
    (num track_h);

  (* outline *)
  ctx##.strokeStyle := Js.string border_color;
  ctx##.lineWidth := num 1.;
  ctx##strokeRect (num track_x) (num track_y) (num track_w) (num track_h);

  (* a small mark at each attack's cost, so you can see what is affordable *)
  ctx##.strokeStyle := Js.string "#8b93a1";
  List.iter
    (fun (b : Snapshot.button) ->
      if b.cost > 0. then begin
        let mx = track_x +. (track_w *. b.cost /. snapshot.max_energy) in
        ctx##beginPath;
        ctx##moveTo (num mx) (num (track_y -. 3.));
        ctx##lineTo (num mx) (num (track_y +. track_h +. 3.));
        ctx##stroke
      end)
    snapshot.buttons;

  (* label with the numbers, to the left of the track *)
  ctx##.font := Js.string "12px sans-serif";
  ctx##.textAlign := Js.string "left";
  ctx##.textBaseline := Js.string "middle";
  ctx##.fillStyle := Js.string border_color;
  ctx##fillText_withWidth
    (Js.string
       (Printf.sprintf "Energy %.0f/%.0f" snapshot.energy snapshot.max_energy))
    (num arena_x)
    (num (track_y +. (track_h /. 2.)))
    (num (track_x -. arena_x -. 6.))

let render (snapshot : Snapshot.t) =
  setup_canvas ();
  let (config : State.config) = snapshot.config in
  draw_arena config;
  let (students : State.student list) = snapshot.students in
  match snapshot.phase with
  | Lobby -> draw_lobby_banner snapshot config
  | Finished -> draw_leaderboard snapshot config
  | Running -> begin
      update_deaths snapshot;
      draw_spectator_banner snapshot;
      draw_gpa snapshot;
      List.iter (draw_player config snapshot.viewer) students;
      (* Clip death animations and bullets to the arena, so effects near a wall
         and bullets spawning outside it don't draw over the border, the
         background or the attack bar. save/restore removes the clip again
         before the timer and attack bar are drawn. *)
      ctx##save;
      ctx##beginPath;
      ctx##rect (num arena_x) (num arena_y) (num config.arena_w)
        (num config.arena_h);
      ctx##clip;
      List.iter (fun a -> draw_death snapshot a) !death_anims;
      List.iter draw_bullet snapshot.bullets;
      ctx##restore;
      draw_timer snapshot;

      if snapshot.viewer = None then (render_attack_bar snapshot;
      draw_energy_bar snapshot)
    end
