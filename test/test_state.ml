open OUnit2

(******************************************************************************)
(* Helpers *)

let c = State.default_config
let pp_vec (v : State.vec) = Printf.sprintf "(%g, %g)" v.x v.y
let pp_ids ids = "[" ^ String.concat "; " (List.map string_of_int ids) ^ "]"

let pp_phase p =
  match p with
  | State.Lobby -> "Lobby"
  | State.Running -> "Running"
  | State.Finished -> "Finished"

let keys ?(up = false) ?(down = false) ?(left = false) ?(right = false) () :
    State.dir =
  { up; down; left; right }

(** [assert_raises_invalid f] checks that [f ()] raises [Invalid_argument],
    whatever its message. *)
let assert_raises_invalid f =
  match f () with
  | _ -> assert_failure "expected Invalid_argument"
  | exception Invalid_argument _ -> ()

(** [student id st] is student [id] in [st]; fails the test if missing. *)
let student id st =
  match State.find_student id st with
  | Some s -> s
  | None -> assert_failure ("no student " ^ string_of_int id)

(** [round ?config ids] is a running round with students [ids] (named "s1",
    "s2", ...) at the center of the arena. *)
let round ?(config = c) ids =
  State.start
    (List.fold_left
       (fun st id -> State.add_student id ~name:("s" ^ string_of_int id) st)
       (State.init config) ids)

(** [steps n ?moves ?spawned st] is [st] after [n] ticks with the same [moves],
    and [spawned] only on the first of them. *)
let steps n ?(moves = []) ?(spawned = []) st =
  let rec go i st =
    if i = 0 then st
    else
      let spawned = if i = n then spawned else [] in
      go (i - 1) (State.step st ~moves ~spawned)
  in
  go n st

(** [dot x y damage] is a still circle bullet of radius 1 at [(x, y)]. *)
let dot x y damage : State.bullet =
  {
    center = { x; y };
    vel = { x = 0.; y = 0. };
    shape = Shape.Circle { radius = 1. };
    damage;
  }

let pos_test name moves expected =
  name >:: fun _ ->
  let st = State.step (round [ 1 ]) ~moves:[ (1, moves) ] ~spawned:[] in
  assert_equal expected (student 1 st).pos ~printer:pp_vec

let gpa_test name st id expected =
  name >:: fun _ ->
  assert_equal expected (student id st).gpa ~printer:string_of_float

(******************************************************************************)
(* Setting up a round *)

let setup_tests =
  [
    ( "init starts an empty lobby" >:: fun _ ->
      let st = State.init c in
      assert_equal State.Lobby (State.phase st) ~printer:pp_phase;
      assert_equal 5400 (State.ticks_left st) ~printer:string_of_int;
      assert_equal [] (State.students st);
      assert_equal [] (State.bullets st) );
    ( "init rejects a bad config" >:: fun _ ->
      let bad c = assert_raises_invalid (fun () -> State.init c) in
      bad { c with arena_w = 0. };
      bad { c with student_size = 700. };
      bad { c with invuln_ticks = -1 };
      bad { c with semester_ticks = 0 } );
    ( "add_student: trimmed name, center, full GPA" >:: fun _ ->
      let st = State.add_student 3 ~name:"  adrian " (State.init c) in
      let s = student 3 st in
      assert_equal "adrian" s.name ~printer:Fun.id;
      assert_equal { State.x = 300.; y = 200. } s.pos ~printer:pp_vec;
      assert_equal 4.0 s.gpa ~printer:string_of_float;
      assert_equal 0 s.survived ~printer:string_of_int;
      assert_equal State.Enrolled s.standing );
    ( "add_student: bad names and duplicate ids are rejected" >:: fun _ ->
      let st = State.add_student 1 ~name:"a" (State.init c) in
      assert_raises_invalid (fun () -> State.add_student 1 ~name:"b" st);
      assert_raises_invalid (fun () -> State.add_student 2 ~name:"   " st);
      assert_raises_invalid (fun () ->
          State.add_student 2 ~name:(String.make 17 'x') st);
      ignore (State.add_student 2 ~name:(String.make 16 'x') st) );
    ( "a student can join a running round" >:: fun _ ->
      (* Student 1 plays 2 ticks alone, then student 2 joins at the center and
         holds right for 1 tick: 300 + 4 = 304. Student 1 has finished 3 ticks,
         student 2 only the 1 after joining. *)
      let st = steps 2 (round [ 1 ]) in
      let st = State.add_student 2 ~name:"late" st in
      assert_equal State.Running (State.phase st) ~printer:pp_phase;
      assert_equal { State.x = 300.; y = 200. } (student 2 st).pos
        ~printer:pp_vec;
      assert_equal 4.0 (student 2 st).gpa ~printer:string_of_float;
      let st = State.step st ~moves:[ (2, keys ~right:true ()) ] ~spawned:[] in
      assert_equal { State.x = 304.; y = 200. } (student 2 st).pos
        ~printer:pp_vec;
      assert_equal 3 (student 1 st).survived ~printer:string_of_int;
      assert_equal 1 (student 2 st).survived ~printer:string_of_int );
    ( "add_student after the round finished is rejected" >:: fun _ ->
      let config = { c with semester_ticks = 1 } in
      let st = State.step (round ~config [ 1 ]) ~moves:[] ~spawned:[] in
      assert_equal State.Finished (State.phase st) ~printer:pp_phase;
      assert_raises_invalid (fun () -> State.add_student 9 ~name:"late" st) );
    ( "students are sorted by id" >:: fun _ ->
      let ids st = List.map (fun (s : State.student) -> s.id) st in
      assert_equal [ 1; 2; 3 ]
        (ids (State.students (round [ 3; 1; 2 ])))
        ~printer:pp_ids );
    ( "start only changes the lobby" >:: fun _ ->
      let st = round [ 1 ] in
      assert_equal State.Running (State.phase st) ~printer:pp_phase;
      assert_equal st (State.start st) );
    ( "find_student of a missing id" >:: fun _ ->
      assert_equal None (State.find_student 7 (round [ 1 ])) );
  ]

(******************************************************************************)
(* Movement *)

let movement_tests =
  [
    pos_test "right" (keys ~right:true ()) { x = 304.; y = 200. };
    pos_test "up" (keys ~up:true ()) { x = 300.; y = 196. };
    pos_test "diagonal is not normalized"
      (keys ~up:true ~right:true ())
      { x = 304.; y = 196. };
    pos_test "opposite keys cancel"
      (keys ~left:true ~right:true ())
      { x = 300.; y = 200. };
    ( "clamped at the right wall" >:: fun _ ->
      (* 300 + 4 * 73 = 592 = 600 - 8, so after 80 ticks it is stuck there. *)
      let st = steps 80 ~moves:[ (1, keys ~right:true ()) ] (round [ 1 ]) in
      assert_equal
        { State.x = 592.; y = 200. }
        (student 1 st).pos ~printer:pp_vec );
    ( "clamped in the top-left corner" >:: fun _ ->
      let st =
        steps 80 ~moves:[ (1, keys ~up:true ~left:true ()) ] (round [ 1 ])
      in
      assert_equal { State.x = 8.; y = 8. } (student 1 st).pos ~printer:pp_vec
    );
    ( "missing from moves stands still; unknown ids are ignored" >:: fun _ ->
      let st =
        State.step (round [ 1 ]) ~moves:[ (5, keys ~right:true ()) ] ~spawned:[]
      in
      assert_equal
        { State.x = 300.; y = 200. }
        (student 1 st).pos ~printer:pp_vec );
    ( "only the first entry for an id counts" >:: fun _ ->
      let st =
        State.step (round [ 1 ])
          ~moves:[ (1, keys ~right:true ()); (1, keys ~left:true ()) ]
          ~spawned:[]
      in
      assert_equal
        { State.x = 304.; y = 200. }
        (student 1 st).pos ~printer:pp_vec );
    ( "students walk around in the lobby, but the timer does not run" >:: fun _ ->
      (* Two ticks holding right: 300 + 4 + 4 = 308. Still the Lobby, the timer
         stays at 5400, and no survival time is counted yet. *)
      let lobby = State.add_student 1 ~name:"a" (State.init c) in
      let st = steps 2 ~moves:[ (1, keys ~right:true ()) ] lobby in
      assert_equal { State.x = 308.; y = 200. } (student 1 st).pos
        ~printer:pp_vec;
      assert_equal State.Lobby (State.phase st) ~printer:pp_phase;
      assert_equal 5400 (State.ticks_left st) ~printer:string_of_int;
      assert_equal 0 (student 1 st).survived ~printer:string_of_int );
    ( "the lobby ignores bullets, so nobody is hit" >:: fun _ ->
      (* A 4.0-damage dot right on the student would drop them while Running. *)
      let lobby = State.add_student 1 ~name:"a" (State.init c) in
      let st = State.step lobby ~moves:[] ~spawned:[ dot 300. 200. 4.0 ] in
      assert_equal 0 (List.length (State.bullets st)) ~printer:string_of_int;
      assert_equal 4.0 (student 1 st).gpa ~printer:string_of_float;
      assert_equal State.Enrolled (student 1 st).standing );
  ]

(******************************************************************************)
(* Bullets and hits *)

let moving x vx : State.bullet =
  {
    center = { x; y = 100. };
    vel = { x = vx; y = 0. };
    shape = Shape.Circle { radius = 5. };
    damage = 0.3;
  }

let bullet_tests =
  [
    ( "a new bullet appears where it was spawned, then moves" >:: fun _ ->
      let st = State.step (round [ 1 ]) ~moves:[] ~spawned:[ moving 100. 2. ] in
      assert_equal
        [ { State.x = 100.; y = 100. } ]
        (List.map (fun (b : State.bullet) -> b.center) (State.bullets st));
      let st = State.step st ~moves:[] ~spawned:[] in
      assert_equal
        [ { State.x = 102.; y = 100. } ]
        (List.map (fun (b : State.bullet) -> b.center) (State.bullets st)) );
    ( "a bullet is removed once it is entirely outside" >:: fun _ ->
      (* Radius 5 from x = 595 at +10 per tick: 595 (inside), 605 (left edge
         touches x = 600, kept), 615 (gone). *)
      let st1 =
        State.step (round [ 1 ]) ~moves:[] ~spawned:[ moving 595. 10. ]
      in
      let st2 = State.step st1 ~moves:[] ~spawned:[] in
      let st3 = State.step st2 ~moves:[] ~spawned:[] in
      assert_equal 1 (List.length (State.bullets st2)) ~printer:string_of_int;
      assert_equal 0 (List.length (State.bullets st3)) ~printer:string_of_int );
    ( "a hit lowers GPA and starts invulnerability" >:: fun _ ->
      let st =
        State.step (round [ 1 ]) ~moves:[] ~spawned:[ dot 300. 200. 0.3 ]
      in
      assert_equal 3.7 (student 1 st).gpa ~printer:string_of_float;
      assert_equal 30 (student 1 st).invuln ~printer:string_of_int );
    ( "invulnerability lasts exactly invuln_ticks" >:: fun _ ->
      (* Hit on tick 1 by a bullet that never moves; safe on ticks 2 to 31; hit
         again on tick 32. *)
      let st = steps 31 ~spawned:[ dot 300. 200. 0.3 ] (round [ 1 ]) in
      assert_equal 3.7 (student 1 st).gpa ~printer:string_of_float;
      let st = State.step st ~moves:[] ~spawned:[] in
      assert_equal 3.4 (student 1 st).gpa ~printer:string_of_float );
    ( "overlapping bullets: one hit, with the largest damage" >:: fun _ ->
      let st =
        State.step (round [ 1 ]) ~moves:[]
          ~spawned:[ dot 300. 200. 0.3; dot 301. 200. 0.5 ]
      in
      assert_equal 3.5 (student 1 st).gpa ~printer:string_of_float );
    ( "repeated 0.4 hits reach exactly 0.0 and drop the student" >:: fun _ ->
      (* With no invulnerability, a still bullet hits every tick: 10 hits of 0.4
         from 4.0. Without rounding this would stop at about 6e-16. *)
      let config = { c with invuln_ticks = 0 } in
      let st = steps 10 ~spawned:[ dot 300. 200. 0.4 ] (round ~config [ 1 ]) in
      assert_equal 0.0 (student 1 st).gpa ~printer:string_of_float;
      assert_equal State.Dropped (student 1 st).standing );
    ( "a dropped student does not move" >:: fun _ ->
      let config = { c with invuln_ticks = 0 } in
      let st =
        steps 10 ~spawned:[ dot 300. 200. 0.4 ] (round ~config [ 1; 2 ])
      in
      let st = State.step st ~moves:[ (1, keys ~right:true ()) ] ~spawned:[] in
      assert_equal
        { State.x = 300.; y = 200. }
        (student 1 st).pos ~printer:pp_vec );
  ]

(******************************************************************************)
(* Timer, results, and the end of the round *)

(* Two students: on ticks 1-2, student 1 moves left to x = 292 and student 2
   moves right to x = 308. On tick 3 a dot at x = 290 drops student 1 only
   (student 2's square starts at x = 300). On tick 5 a dot at x = 310 drops
   student 2, so nobody is enrolled and the round ends early. *)
let duel () =
  let st = round [ 1; 2 ] in
  let apart = [ (1, keys ~left:true ()); (2, keys ~right:true ()) ] in
  let st = steps 2 ~moves:apart st in
  let after3 = State.step st ~moves:[] ~spawned:[ dot 290. 200. 4.0 ] in
  let after4 = State.step after3 ~moves:[] ~spawned:[] in
  let after5 = State.step after4 ~moves:[] ~spawned:[ dot 310. 200. 4.0 ] in
  (after3, after5)

let round_tests =
  [
    ( "the timer counts down" >:: fun _ ->
      assert_equal 5399
        (State.ticks_left (State.step (round [ 1 ]) ~moves:[] ~spawned:[]))
        ~printer:string_of_int );
    ( "the round finishes when the timer runs out" >:: fun _ ->
      let config = { c with semester_ticks = 3 } in
      let st = steps 2 (round ~config [ 1 ]) in
      assert_equal State.Running (State.phase st) ~printer:pp_phase;
      let st = State.step st ~moves:[] ~spawned:[] in
      assert_equal State.Finished (State.phase st) ~printer:pp_phase;
      assert_equal 0 (State.ticks_left st) ~printer:string_of_int;
      assert_equal st (State.step st ~moves:[] ~spawned:[ dot 300. 200. 1. ]) );
    ( "a round with no students keeps running until someone joins" >:: fun _ ->
      (* 3 empty ticks (5400 - 3 = 5397), then student 1 joins and plays one
         tick (5396). *)
      let st = steps 3 (round []) in
      assert_equal State.Running (State.phase st) ~printer:pp_phase;
      assert_equal 5397 (State.ticks_left st) ~printer:string_of_int;
      let st = State.add_student 1 ~name:"first" st in
      let st = State.step st ~moves:[] ~spawned:[] in
      assert_equal State.Running (State.phase st) ~printer:pp_phase;
      assert_equal 5396 (State.ticks_left st) ~printer:string_of_int;
      assert_equal 1 (student 1 st).survived ~printer:string_of_int );
    ( "survived stops on the tick a student is dropped" >:: fun _ ->
      let after3, _ = duel () in
      assert_equal 2 (student 1 after3).survived ~printer:string_of_int;
      assert_equal 3 (student 2 after3).survived ~printer:string_of_int;
      assert_equal 1 (State.kills after3) ~printer:string_of_int;
      assert_equal 1 (State.enrolled_count after3) ~printer:string_of_int;
      assert_equal State.Running (State.phase after3) ~printer:pp_phase );
    ( "the round ends early when everyone is dropped" >:: fun _ ->
      let _, after5 = duel () in
      assert_equal State.Finished (State.phase after5) ~printer:pp_phase;
      assert_equal 5395 (State.ticks_left after5) ~printer:string_of_int;
      assert_equal 2 (State.kills after5) ~printer:string_of_int );
    ( "leaderboard: equal GPA 0.0, longer survival first" >:: fun _ ->
      let _, after5 = duel () in
      let ids =
        List.map (fun (s : State.student) -> s.id) (State.leaderboard after5)
      in
      assert_equal [ 2; 1 ] ids ~printer:pp_ids );
    ( "leaderboard: higher GPA first" >:: fun _ ->
      let after3, _ = duel () in
      let ids =
        List.map (fun (s : State.student) -> s.id) (State.leaderboard after3)
      in
      assert_equal [ 2; 1 ] ids ~printer:pp_ids );
    ( "leaderboard: full ties go by id" >:: fun _ ->
      let ids =
        List.map
          (fun (s : State.student) -> s.id)
          (State.leaderboard (round [ 3; 1; 2 ]))
      in
      assert_equal [ 1; 2; 3 ] ids ~printer:pp_ids );
  ]

let tests =
  "State" >::: setup_tests @ movement_tests @ bullet_tests @ round_tests
