(** Tests for [Gameloop]: setting up a round, recording inputs, ticking,
    attacks, per-player snapshots, and replaying recorded inputs.

    Every test builds its own loop from [State.default_config] (a 600 by 400
    arena, squares of side 16, speed 4, GPA 4.0, 30 ticks of invulnerability, a
    5400-tick semester), so students start at the center [(300, 200)]. *)

open OUnit2
open Gameloop

(******************************************************************************)
(* Helpers *)

let c = State.default_config
let pp_vec (v : State.vec) = Printf.sprintf "(%g, %g)" v.x v.y

let pp_phase = function
  | State.Lobby -> "Lobby"
  | State.Running -> "Running"
  | State.Finished -> "Finished"

let pp_dir (d : State.dir) =
  Printf.sprintf "{up=%b; down=%b; left=%b; right=%b}" d.up d.down d.left
    d.right

let pp_viewers vs =
  "["
  ^ String.concat "; "
      (List.map
         (function
           | None -> "None"
           | Some id -> "Some " ^ string_of_int id)
         vs)
  ^ "]"

let dir ?(up = false) ?(down = false) ?(left = false) ?(right = false) () :
    State.dir =
  { up; down; left; right }

let no_keys = dir ()

(** [assert_raises_invalid f] checks that [f ()] raises [Invalid_argument],
    whatever its message. *)
let assert_raises_invalid f =
  match f () with
  | _ -> assert_failure "expected Invalid_argument"
  | exception Invalid_argument _ -> ()

(** [loop ?config ids] is a started loop with students [ids], named "s1", "s2",
    and so on, all at the center of the arena. *)
let loop ?(config = c) ids =
  start
    (List.fold_left
       (fun lp id -> join id ~name:("s" ^ string_of_int id) lp)
       (create config) ids)

(** [student id lp] is student [id] in [lp]; fails the test if missing. *)
let student id lp =
  match State.find_student id (state lp) with
  | Some s -> s
  | None -> assert_failure ("no student " ^ string_of_int id)

let pos id lp = (student id lp).pos

(** [ticks n lp] is [lp] after [n] ticks with no new input. *)
let rec ticks n lp = if n = 0 then lp else ticks (n - 1) (tick lp)

let assert_pos expected id lp =
  assert_equal expected (pos id lp) ~printer:pp_vec

(** [the_bullet lp] is the only bullet in [lp]; fails the test otherwise. *)
let the_bullet lp =
  match State.bullets (state lp) with
  | [ b ] -> b
  | bs ->
      assert_failure
        (Printf.sprintf "expected 1 bullet, got %d" (List.length bs))

(******************************************************************************)
(* Setting up a round *)

let setup_tests =
  [
    ( "create: empty lobby, no keys held, no attack waiting" >:: fun _ ->
      let lp = create c in
      assert_equal State.Lobby (State.phase (state lp)) ~printer:pp_phase;
      assert_equal 5400 (State.ticks_left (state lp)) ~printer:string_of_int;
      assert_equal [] (State.students (state lp));
      assert_equal no_keys (held 1 lp) ~printer:pp_dir;
      (* No attack waiting: starting and ticking spawns nothing. *)
      assert_equal [] (State.bullets (state (tick (start lp)))) );
    ( "create rejects a bad config like State.init" >:: fun _ ->
      assert_raises_invalid (fun () -> create { c with arena_w = 0. });
      assert_raises_invalid (fun () -> create { c with semester_ticks = 0 }) );
    ( "join adds a student at the center with full GPA" >:: fun _ ->
      let lp = join 7 ~name:" armen " (create c) in
      let s = student 7 lp in
      assert_equal "armen" s.name ~printer:Fun.id;
      assert_equal { State.x = 300.; y = 200. } s.pos ~printer:pp_vec;
      assert_equal 4.0 s.gpa ~printer:string_of_float );
    ( "join rejects duplicate ids and bad names" >:: fun _ ->
      let lp = join 1 ~name:"a" (create c) in
      assert_raises_invalid (fun () -> join 1 ~name:"b" lp);
      assert_raises_invalid (fun () -> join 2 ~name:"   " lp);
      assert_raises_invalid (fun () -> join 2 ~name:(String.make 17 'x') lp) );
    ( "start moves Lobby to Running and is idempotent" >:: fun _ ->
      let lp = start (create c) in
      assert_equal State.Running (State.phase (state lp)) ~printer:pp_phase;
      assert_equal State.Running
        (State.phase (state (start lp)))
        ~printer:pp_phase );
    ( "a student can join a running round and move" >:: fun _ ->
      let lp = ticks 3 (loop [ 1 ]) in
      let lp = join 2 ~name:"late" lp in
      let lp = tick (handle (Key_down (2, Down)) lp) in
      assert_pos { x = 300.; y = 204. } 2 lp );
  ]

(******************************************************************************)
(* key_of_string *)

let key_of_string_tests =
  let case name s expected =
    name >:: fun _ -> assert_equal expected (key_of_string s)
  in
  [
    case "ArrowUp" "ArrowUp" (Some Up);
    case "ArrowDown" "ArrowDown" (Some Down);
    case "ArrowLeft" "ArrowLeft" (Some Left);
    case "ArrowRight" "ArrowRight" (Some Right);
    case "a letter is not an arrow" "a" None;
    case "empty string" "" None;
    case "names are case-sensitive" "arrowup" None;
    case "no surrounding spaces allowed" " ArrowUp" None;
  ]

(******************************************************************************)
(* handle: recording keys *)

let handle_tests =
  [
    ( "Key_down records the key but nothing moves before tick" >:: fun _ ->
      let lp = handle (Key_down (1, Right)) (loop [ 1 ]) in
      assert_equal (dir ~right:true ()) (held 1 lp) ~printer:pp_dir;
      assert_pos { x = 300.; y = 200. } 1 lp );
    ( "several keys can be held at once" >:: fun _ ->
      let lp =
        loop [ 1 ] |> handle (Key_down (1, Up)) |> handle (Key_down (1, Left))
      in
      assert_equal (dir ~up:true ~left:true ()) (held 1 lp) ~printer:pp_dir );
    ( "Key_up releases only that key" >:: fun _ ->
      let lp =
        loop [ 1 ]
        |> handle (Key_down (1, Up))
        |> handle (Key_down (1, Left))
        |> handle (Key_up (1, Up))
      in
      assert_equal (dir ~left:true ()) (held 1 lp) ~printer:pp_dir );
    ( "pressing a held key twice is the same as once" >:: fun _ ->
      let once = handle (Key_down (1, Down)) (loop [ 1 ]) in
      let twice = handle (Key_down (1, Down)) once in
      assert_equal (held 1 once) (held 1 twice) ~printer:pp_dir;
      assert_equal (pos 1 (tick once)) (pos 1 (tick twice)) ~printer:pp_vec );
    ( "releasing a key that is not held changes nothing" >:: fun _ ->
      let lp = handle (Key_down (1, Right)) (loop [ 1 ]) in
      let lp = handle (Key_up (1, Left)) lp in
      assert_equal (dir ~right:true ()) (held 1 lp) ~printer:pp_dir;
      assert_equal no_keys
        (held 2 (handle (Key_up (2, Up)) (loop [ 2 ])))
        ~printer:pp_dir );
    ( "each student's keys are separate" >:: fun _ ->
      let lp =
        loop [ 1; 2 ]
        |> handle (Key_down (1, Up))
        |> handle (Key_down (2, Down))
      in
      assert_equal (dir ~up:true ()) (held 1 lp) ~printer:pp_dir;
      assert_equal (dir ~down:true ()) (held 2 lp) ~printer:pp_dir );
    ( "Disconnect forgets every held key" >:: fun _ ->
      let lp =
        loop [ 1; 2 ]
        |> handle (Key_down (1, Up))
        |> handle (Key_down (1, Right))
        |> handle (Key_down (2, Left))
        |> handle (Disconnect 1)
      in
      assert_equal no_keys (held 1 lp) ~printer:pp_dir;
      assert_equal (dir ~left:true ()) (held 2 lp) ~printer:pp_dir );
    ( "held is all false for an unknown id" >:: fun _ ->
      assert_equal no_keys (held 42 (loop [ 1 ])) ~printer:pp_dir );
    ( "keys from a non-student are recorded but move nobody" >:: fun _ ->
      let lp = handle (Key_down (9, Right)) (loop [ 1 ]) in
      assert_equal (dir ~right:true ()) (held 9 lp) ~printer:pp_dir;
      let lp = tick lp in
      assert_pos { x = 300.; y = 200. } 1 lp;
      assert_equal None (State.find_student 9 (state lp)) );
    ( "handle does not change the loop it was given" >:: fun _ ->
      let lp = loop [ 1 ] in
      ignore (handle (Key_down (1, Up)) lp);
      assert_equal no_keys (held 1 lp) ~printer:pp_dir );
  ]

(******************************************************************************)
(* tick: movement and phases *)

let tick_tests =
  [
    ( "a held key moves the student by speed each tick" >:: fun _ ->
      let lp = tick (handle (Key_down (1, Right)) (loop [ 1 ])) in
      assert_pos { x = 304.; y = 200. } 1 lp;
      (* The key stays held, so the next tick moves again. *)
      assert_pos { x = 308.; y = 200. } 1 (tick lp) );
    ( "each direction moves the right way" >:: fun _ ->
      let moved k = pos 1 (tick (handle (Key_down (1, k)) (loop [ 1 ]))) in
      assert_equal { State.x = 300.; y = 196. } (moved Up) ~printer:pp_vec;
      assert_equal { State.x = 300.; y = 204. } (moved Down) ~printer:pp_vec;
      assert_equal { State.x = 296.; y = 200. } (moved Left) ~printer:pp_vec;
      assert_equal { State.x = 304.; y = 200. } (moved Right) ~printer:pp_vec );
    ( "a diagonal moves speed along both axes" >:: fun _ ->
      let lp =
        loop [ 1 ] |> handle (Key_down (1, Up)) |> handle (Key_down (1, Right))
      in
      assert_pos { x = 304.; y = 196. } 1 (tick lp) );
    ( "opposite keys cancel" >:: fun _ ->
      let lp =
        loop [ 1 ]
        |> handle (Key_down (1, Left))
        |> handle (Key_down (1, Right))
      in
      assert_pos { x = 300.; y = 200. } 1 (tick lp) );
    ( "releasing the key stops the student" >:: fun _ ->
      let lp = tick (handle (Key_down (1, Right)) (loop [ 1 ])) in
      let lp = tick (handle (Key_up (1, Right)) lp) in
      assert_pos { x = 304.; y = 200. } 1 lp );
    ( "a disconnected student stands still" >:: fun _ ->
      let lp = tick (handle (Key_down (1, Up)) (loop [ 1 ])) in
      let lp = ticks 5 (handle (Disconnect 1) lp) in
      assert_pos { x = 300.; y = 196. } 1 lp;
      assert_equal State.Enrolled (student 1 lp).standing );
    ( "the arena wall stops the student" >:: fun _ ->
      (* 300 + 4 * 100 would be 700, but half the square (8) must stay in. *)
      let lp = ticks 100 (handle (Key_down (1, Right)) (loop [ 1 ])) in
      assert_pos { x = 592.; y = 200. } 1 lp );
    ( "tick counts down the semester" >:: fun _ ->
      assert_equal 5397
        (State.ticks_left (state (ticks 3 (loop [ 1 ]))))
        ~printer:string_of_int );
    ( "in the Lobby, students walk but the timer does not run" >:: fun _ ->
      (* Two ticks holding right: 300 + 4 + 4 = 308. *)
      let lp = join 1 ~name:"a" (create c) in
      let lp = ticks 2 (handle (Key_down (1, Right)) lp) in
      assert_equal State.Lobby (State.phase (state lp)) ~printer:pp_phase;
      assert_equal 5400 (State.ticks_left (state lp)) ~printer:string_of_int;
      assert_pos { x = 308.; y = 200. } 1 lp );
    ( "the round finishes when the timer runs out" >:: fun _ ->
      let lp = loop ~config:{ c with semester_ticks = 2 } [ 1 ] in
      let lp = ticks 2 (handle (Key_down (1, Right)) lp) in
      assert_equal State.Finished (State.phase (state lp)) ~printer:pp_phase;
      assert_pos { x = 308.; y = 200. } 1 lp;
      (* Finished: further ticks do nothing. *)
      assert_pos { x = 308.; y = 200. } 1 (ticks 3 lp) );
  ]

(******************************************************************************)
(* Attacks *)

let attack_tests =
  [
    ( "Launch Pattern.Assignments spawns one A1 word at the left or right wall"
    >:: fun _ ->
      (* Early in the semester the word is "A1" with cells of 8: 11 * 8 = 88
         wide, so it starts just outside a wall at x = -44 or 600 + 44 = 644,
         moving inward at 3 units per tick, with Assignments' damage 0.12. *)
      let b = the_bullet (tick (handle (Launch Pattern.Assignments) (loop [ 1 ]))) in
      assert_equal (Shape.Text { text = "A1"; cell = 8. }) b.shape;
      assert_equal 0.12 b.damage ~printer:string_of_float;
      assert_equal 3. (Float.abs b.vel.x) ~printer:string_of_float;
      assert_bool "starts at a wall" (b.center.x = -44. || b.center.x = 644.) );
    ( "nothing spawns before the tick" >:: fun _ ->
      let lp = handle (Launch Pattern.Assignments) (loop [ 1 ]) in
      assert_equal [] (State.bullets (state lp)) );
    ( "the word moves 3 units per tick" >:: fun _ ->
      let lp1 = tick (handle (Launch Pattern.Assignments) (loop [ 1 ])) in
      let x1 = (the_bullet lp1).center.x in
      let x2 = (the_bullet (tick lp1)).center.x in
      assert_equal 3. (Float.abs (x2 -. x1)) ~printer:string_of_float );
    ( "launching twice before a tick starts only one attack" >:: fun _ ->
      let lp =
        loop [ 1 ]
        |> handle (Launch Pattern.Assignments)
        |> handle (Launch Pattern.Assignments)
        |> tick
      in
      assert_equal 1
        (List.length (State.bullets (state lp)))
        ~printer:string_of_int );
    ( "a launch spends energy and starts the cooldown" >:: fun _ ->
      (* 100 - 15 (Assignments' cost) + 0.267 (one tick of refill) = 85.267; the
         30-tick cooldown has 29 ticks left after this tick. *)
      let lp = tick (handle (Launch Pattern.Assignments) (loop [ 1 ])) in
      assert_equal 85.267 (Scheduler.energy (scheduler lp)) ~printer:string_of_float;
      assert_equal 29
        (Scheduler.cooldown_left Pattern.Assignments (scheduler lp))
        ~printer:string_of_int );
    ( "a second launch during the cooldown is refused" >:: fun _ ->
      (* Energy is spent once: 100 - 15 + 0.267 + 0.267 = 85.534, and no second
         word. *)
      let lp =
        loop [ 1 ]
        |> handle (Launch Pattern.Assignments)
        |> tick
        |> handle (Launch Pattern.Assignments)
        |> tick
      in
      assert_equal 85.534 (Scheduler.energy (scheduler lp)) ~printer:string_of_float;
      assert_equal 1 (List.length (State.bullets (state lp))) ~printer:string_of_int );
    ( "a launch in the Lobby is refused and costs nothing" >:: fun _ ->
      let lp = join 1 ~name:"a" (create c) in
      let lp = tick (handle (Launch Pattern.Assignments) lp) in
      assert_equal 100. (Scheduler.energy (scheduler lp)) ~printer:string_of_float;
      let lp = tick (start lp) in
      assert_equal [] (State.bullets (state lp)) );
    ( "after three Prelims, key 5 starts the Final exam in the last quarter"
    >:: fun _ ->
      (* A 2000-tick semester, and a GPA high enough that the Prelims can't
         drop the student and end the round. Each Prelim empties the bar; 375
         ticks refill it (375 * 0.267 > 100) and end its 150-tick cooldown.
         After the three Prelims, 753 ticks have passed: quarter
         1 + 4 * 753 / 2000 = 2, too early. After 800 more (1553 passed):
         quarter 1 + 4 * 1553 / 2000 = 4. *)
      let config = { c with semester_ticks = 2000; start_gpa = 100. } in
      let press lp = tick (handle (Launch Pattern.Prelim) lp) in
      let final_running lp =
        List.mem Pattern.Final_exam (Scheduler.running (scheduler lp))
      in
      let lp =
        loop ~config [ 1 ] |> press |> ticks 375 |> press |> ticks 375 |> press
      in
      let lp = press lp in
      assert_bool "too early for the Final exam" (not (final_running lp));
      let lp = press (ticks 800 lp) in
      assert_bool "the Final exam is running" (final_running lp);
      assert_equal (Some 0)
        (Scheduler.uses_left Pattern.Final_exam (scheduler lp)) );
    ( "Recursion hits a student at the center on tick 97" >:: fun _ ->
      (* The radius-24 circle starts at y = -24 above the center and falls 2 per
         tick from the second tick, so after n ticks it is at -24 + 2(n - 1). It
         touches the student's square (top edge 192) once its bottom reaches
         192, at y = 168: n = 97. One hit of 0.12 GPA: 4.0 - 0.12 = 3.88. *)
      let lp = ticks 96 (handle (Launch Pattern.Recursion) (loop [ 1 ])) in
      assert_equal 4.0 (student 1 lp).gpa ~printer:string_of_float;
      assert_equal 3.88 (student 1 (tick lp)).gpa ~printer:string_of_float );
  ]

(******************************************************************************)
(* snapshots *)

let viewers lp = List.map fst (snapshots lp)

let snapshot_tests =
  [
    ( "Professor first, then students in ascending id order" >:: fun _ ->
      let lp = loop [ 3; 1; 2 ] in
      assert_equal
        [ None; Some 1; Some 2; Some 3 ]
        (viewers lp) ~printer:pp_viewers );
    ( "only the Professor when nobody has joined" >:: fun _ ->
      assert_equal [ None ] (viewers (create c)) ~printer:pp_viewers );
    ( "each snapshot is Snapshot.of_state for its viewer" >:: fun _ ->
      let lp =
        loop [ 1; 2 ]
        |> handle (Key_down (1, Right))
        |> handle (Launch Pattern.Assignments)
        |> tick
      in
      List.iter
        (fun (viewer, snap) ->
          assert_equal
            (Snapshot.of_state ~sched:(scheduler lp) ~viewer (state lp))
            snap;
          assert_equal viewer snap.Snapshot.viewer)
        (snapshots lp) );
    ( "a dropped student still receives snapshots" >:: fun _ ->
      (* Student 1 starts with 0.12 GPA and stays at the center, where Recursion's
         first circle hits on tick 97 (0.12 damage); student 2 heads to the right
         wall, out of reach, so the round keeps running. *)
      let config = { c with start_gpa = 0.12 } in
      let lp =
        loop ~config [ 1; 2 ]
        |> handle (Launch Pattern.Recursion)
        |> handle (Key_down (2, Right))
        |> ticks 97
      in
      assert_equal State.Dropped (student 1 lp).standing;
      assert_equal State.Running (State.phase (state lp)) ~printer:pp_phase;
      assert_equal [ None; Some 1; Some 2 ] (viewers lp) ~printer:pp_viewers );
  ]

(******************************************************************************)
(* replay *)

(** [same a b] checks that loops [a] and [b] have the same state. *)
let same a b =
  assert_equal
    (Snapshot.of_state ~viewer:None (state a))
    (Snapshot.of_state ~viewer:None (state b))

let replay_tests =
  [
    ( "replay with no frames changes nothing" >:: fun _ ->
      let lp = loop [ 1 ] in
      same lp (replay lp []) );
    ( "each empty frame is one tick" >:: fun _ ->
      let lp = replay (loop [ 1 ]) [ []; []; [] ] in
      assert_equal 5397 (State.ticks_left (state lp)) ~printer:string_of_int );
    ( "the documented example moves the student on two ticks" >:: fun _ ->
      let lp =
        replay (loop [ 1 ])
          [ [ Key_down (1, Right) ]; []; [ Key_up (1, Right) ] ]
      in
      assert_pos { x = 308.; y = 200. } 1 lp;
      assert_equal no_keys (held 1 lp) ~printer:pp_dir );
    ( "events in a frame are handled in order" >:: fun _ ->
      let down_up = replay (loop [ 1 ]) [ [ Key_down (1, Up); Key_up (1, Up) ] ]
      and up_down =
        replay (loop [ 1 ]) [ [ Key_up (1, Up); Key_down (1, Up) ] ]
      in
      assert_pos { x = 300.; y = 200. } 1 down_up;
      assert_pos { x = 300.; y = 196. } 1 up_down );
    ( "replay matches handling and ticking by hand" >:: fun _ ->
      let frames =
        [
          [ Key_down (1, Down); Launch Pattern.Assignments ];
          [ Key_down (2, Left) ];
          [];
          [ Disconnect 1; Key_up (2, Left) ];
          [];
        ]
      in
      let by_hand =
        List.fold_left
          (fun lp events ->
            tick (List.fold_left (fun lp e -> handle e lp) lp events))
          (loop [ 1; 2 ])
          frames
      in
      same by_hand (replay (loop [ 1; 2 ]) frames) );
    ( "replaying the same inputs twice gives the same result" >:: fun _ ->
      let frames =
        [ Launch Pattern.Assignments; Key_down (1, Left) ] :: List.init 59 (fun _ -> [])
      in
      same (replay (loop [ 1; 2 ]) frames) (replay (loop [ 1; 2 ]) frames) );
  ]

(******************************************************************************)
(* Launching through the scheduler

   Expected values come from pattern.mli and scheduler.mli: a bar of 100 that
   refills 0.267 per tick (never above 100); costs Assignments 15, Concurrency
   25, Recursion 30, Pattern matching 50, Prelim 100; cooldowns 30, 45, 60, 60,
   150; Assignments lasts 90 ticks. Each tick, the waiting launch is requested
   first, then the scheduler refills energy and counts cooldowns down. *)

let assert_energy expected lp =
  assert_equal expected
    (Scheduler.energy (scheduler lp))
    ~cmp:(cmp_float ~epsilon:1e-6) ~printer:string_of_float

let pp_attacks ids = "[" ^ String.concat "; " (List.map Pattern.name ids) ^ "]"

let assert_running expected lp =
  assert_equal expected (Scheduler.running (scheduler lp)) ~printer:pp_attacks

(** [launch a lp] is [lp] after one tick on which the Professor pressed [a]. *)
let launch a lp = tick (handle (Launch a) lp)

let scheduler_tests =
  [
    ( "a launch without enough energy is refused and costs nothing" >:: fun _ ->
      (* Tick 1: Prelim empties the bar, then +0.267. Tick 2: Pattern matching
         needs 50 but there is 0.267, so it is refused: 0.267 + 0.267 = 0.534,
         only Prelim runs, and Pattern matching's cooldown never starts. *)
      let lp = loop [ 1 ] |> launch Pattern.Prelim |> launch Pattern.Pattern_matching in
      assert_energy 0.534 lp;
      assert_running [ Pattern.Prelim ] lp;
      assert_equal 0
        (Scheduler.cooldown_left Pattern.Pattern_matching (scheduler lp))
        ~printer:string_of_int );
    ( "different attacks run at the same time, earliest first" >:: fun _ ->
      (* 100 - 15 - 25 + 2 * 0.267 = 60.534. *)
      let lp =
        loop [ 1 ] |> launch Pattern.Assignments |> launch Pattern.Concurrency
      in
      assert_running [ Pattern.Assignments; Pattern.Concurrency ] lp;
      assert_energy 60.534 lp );
    ( "an attack stops producing bullets after its duration" >:: fun _ ->
      (* Launched on tick 1, Assignments runs on ticks 1 to 90 (elapsed 0 to
         89) and is gone after tick 90. *)
      let lp1 = launch Pattern.Assignments (loop [ 1 ]) in
      assert_running [ Pattern.Assignments ] (ticks 88 lp1);
      assert_running [] (ticks 89 lp1) );
    ( "the same attack can be launched again once its cooldown is over"
    >:: fun _ ->
      (* Launched on tick 1, Assignments can go again on tick 1 + 30 = 31.
         After tick 29 its cooldown has 1 tick left, so a press on tick 30 is
         refused; a press on tick 31 starts a second run while the first
         (90 ticks long) is still going. Energy: 100 - 15 + 0.267 = 85.267
         after tick 1; + 29 * 0.267 = 93.010 before tick 31; - 15 + 0.267 =
         78.277 after it. *)
      let lp29 = ticks 28 (launch Pattern.Assignments (loop [ 1 ])) in
      assert_equal 1
        (Scheduler.cooldown_left Pattern.Assignments (scheduler lp29))
        ~printer:string_of_int;
      let lp30 = launch Pattern.Assignments lp29 in
      assert_running [ Pattern.Assignments ] lp30;
      let lp31 = launch Pattern.Assignments lp30 in
      assert_running [ Pattern.Assignments; Pattern.Assignments ] lp31;
      assert_energy 78.277 lp31 );
    ( "energy never goes above the bar" >:: fun _ ->
      assert_energy 100. (ticks 10 (loop [ 1 ])) );
    ( "a launch after the round has finished is refused" >:: fun _ ->
      let lp = ticks 2 (loop ~config:{ c with semester_ticks = 2 } [ 1 ]) in
      assert_equal State.Finished (State.phase (state lp)) ~printer:pp_phase;
      let lp = launch Pattern.Recursion lp in
      assert_running [] lp;
      assert_energy 100. lp;
      assert_equal [] (State.bullets (state lp)) );
    ( "a student who disconnects and presses again moves again" >:: fun _ ->
      (* Up for one tick (300, 196), still for two, then right: (304, 196). *)
      let lp = tick (handle (Key_down (1, Up)) (loop [ 1 ])) in
      let lp = ticks 2 (handle (Disconnect 1) lp) in
      let lp = tick (handle (Key_down (1, Right)) lp) in
      assert_pos { x = 304.; y = 196. } 1 lp );
  ]

(******************************************************************************)
(* What the snapshots tell the Professor's attack bar *)

let attack_bar_tests =
  let professor lp =
    match snapshots lp with
    | (None, snap) :: _ -> snap
    | _ -> assert_failure "the Professor's snapshot should come first"
  in
  [
    ( "every player's snapshot carries the same energy and cooldowns"
    >:: fun _ ->
      (* Recursion (key 3): 100 - 30 + 0.267 = 70.267, and 59 of its 60
         cooldown ticks left. *)
      let lp = launch Pattern.Recursion (loop [ 1; 2 ]) in
      List.iter
        (fun (_, (snap : Snapshot.t)) ->
          assert_equal 70.267 snap.energy ~cmp:(cmp_float ~epsilon:1e-6)
            ~printer:string_of_float;
          assert_equal 100. snap.max_energy ~printer:string_of_float;
          assert_equal
            [ (1, 0); (2, 0); (3, 59); (4, 0); (5, 0) ]
            snap.cooldowns)
        (snapshots lp);
      assert_equal 3 (List.length (snapshots lp)) ~printer:string_of_int );
    ( "the Prelim button counts down its uses" >:: fun _ ->
      (* One Prelim: 2 of 3 left, 149 of 150 cooldown ticks left. *)
      let b5 = List.nth (professor (launch Pattern.Prelim (loop [ 1 ]))).buttons 4 in
      assert_equal "Prelim" b5.name ~printer:Fun.id;
      assert_equal (Some 2) b5.uses_left;
      assert_equal 149 b5.cooldown_left ~printer:string_of_int;
      assert_equal 150 b5.cooldown ~printer:string_of_int );
    ( "a refused launch leaves the attack bar as it was" >:: fun _ ->
      (* A second Recursion during its cooldown: still 59 - 1 = 58 left, and
         the energy only refills: 70.267 + 0.267 = 70.534. *)
      let snap =
        professor
          (loop [ 1 ] |> launch Pattern.Recursion |> launch Pattern.Recursion)
      in
      assert_equal 58 (List.nth snap.buttons 2).cooldown_left
        ~printer:string_of_int;
      assert_equal 70.534 snap.energy ~cmp:(cmp_float ~epsilon:1e-6)
        ~printer:string_of_float );
  ]

(******************************************************************************)
(* Replaying a recorded game with several launches *)

let recorded_game_tests =
  [
    ( "a recorded game with refused launches ends as worked out by hand"
    >:: fun _ ->
      (* Both students start with 0.12 GPA, one hit's worth. Frame 0: the
         Professor launches Recursion and student 2 heads right. Frame 10: a
         second Recursion, refused (on cooldown until tick 61). Frame 20: a
         Prelim, refused (about 75 energy, it costs 100). Frame 80: student 2,
         at the right wall since tick 73, disconnects and stands at (592, 200).
         As in the attack tests, Recursion's first circle reaches student 1 at
         the center on tick 97, which drops them; student 2 is out of reach.
         Energy: 100 - 30 + 97 * 0.267 = 95.899, which shows that neither
         refused launch cost anything. *)
      let config = { c with start_gpa = 0.12 } in
      let frames =
        List.init 97 (fun i ->
            match i with
            | 0 -> [ Launch Pattern.Recursion; Key_down (2, Right) ]
            | 10 -> [ Launch Pattern.Recursion ]
            | 20 -> [ Launch Pattern.Prelim ]
            | 80 -> [ Disconnect 2 ]
            | _ -> [])
      in
      let lp = replay (loop ~config [ 1; 2 ]) frames in
      assert_equal State.Dropped (student 1 lp).standing;
      assert_equal State.Enrolled (student 2 lp).standing;
      assert_pos { x = 592.; y = 200. } 2 lp;
      assert_equal 1 (State.kills (state lp)) ~printer:string_of_int;
      assert_equal 1 (State.enrolled_count (state lp)) ~printer:string_of_int;
      assert_equal State.Running (State.phase (state lp)) ~printer:pp_phase;
      assert_running [ Pattern.Recursion ] lp;
      assert_energy 95.899 lp );
  ]

let tests =
  "Gameloop"
  >::: [
         "setup" >::: setup_tests;
         "key_of_string" >::: key_of_string_tests;
         "handle" >::: handle_tests;
         "tick" >::: tick_tests;
         "attacks" >::: attack_tests;
         "snapshots" >::: snapshot_tests;
         "replay" >::: replay_tests;
         "scheduler" >::: scheduler_tests;
         "attack bar" >::: attack_bar_tests;
         "recorded game" >::: recorded_game_tests;
       ]
