open OUnit2

let c = State.default_config

(** [all_bullets a seed] is every bullet attack [a] produces over its whole
    duration, tick by tick, with a generator made from [seed]. *)
let all_bullets a seed =
  let rng = Random.State.make [| seed |] in
  List.init (Pattern.duration a) (fun elapsed ->
      Pattern.bullets_at a ~elapsed ~ticks_left:c.semester_ticks c rng)

(** [touches_arena (b : State.bullet)] is whether [b]'s bounding box is inside
    the arena or touching its edge. *)
let touches_arena (b : State.bullet) =
  let hw, hh = Shape.half_extents b.shape in
  b.center.x +. hw >= 0.
  && b.center.x -. hw <= c.arena_w
  && b.center.y +. hh >= 0.
  && b.center.y -. hh <= c.arena_h

let moved (b : State.bullet) : State.bullet =
  { b with center = { x = b.center.x +. b.vel.x; y = b.center.y +. b.vel.y } }

let per_attack name check =
  List.map
    (fun a -> name ^ ": " ^ Pattern.name a >:: fun _ -> check a)
    Pattern.every

(** [assignment_word ticks_left] is the text, cell size and speed of the
    Assignments word launched when the semester has [ticks_left] ticks left. *)
let assignment_word ticks_left =
  let rng = Random.State.make [| 0 |] in
  match Pattern.bullets_at Pattern.Assignments ~elapsed:0 ~ticks_left c rng with
  | [ { shape = Shape.Text { text; cell }; vel; _ } ] ->
      (text, cell, Float.abs vel.x)
  | _ -> assert_failure "expected exactly one word"

let pp_word (text, cell, speed) = Printf.sprintf "(%s, %g, %g)" text cell speed

(* The level is 1 + 4 * (ticks passed) / 5400, at most 4. Level n has cell size
   6 + 2n and speed 2 + n. *)
let level_test name ticks_left expected =
  name >:: fun _ ->
  assert_equal expected (assignment_word ticks_left) ~printer:pp_word

let level_tests =
  [
    level_test "Assignments: A1 at the start of the semester" 5400
      ("A1", 8., 3.);
    level_test "Assignments: still A1 on the last tick of the first quarter"
      4051 ("A1", 8., 3.);
    level_test "Assignments: A2 from the first tick of the second quarter" 4050
      ("A2", 10., 4.);
    level_test "Assignments: A3 halfway through" 2700 ("A3", 12., 5.);
    level_test "Assignments: A4 in the last quarter" 1350 ("A4", 14., 6.);
    level_test "Assignments: A4 when the timer reaches 0" 0 ("A4", 14., 6.);
  ]

(** [final_at elapsed] is the Final exam's bullets on tick [elapsed] of its
    run, with generator 0. *)
let final_at elapsed =
  Pattern.bullets_at Pattern.Final_exam ~elapsed ~ticks_left:c.semester_ticks c
    (Random.State.make [| 0 |])

let final_tests =
  [
    ( "final exam: the closing wall has one gap" >:: fun _ ->
      (* The border is 2 * (600 + 400) = 2000 long, with a circle every 20:
         100 circles. The gap is 6 * 16 = 96 wide, so the circles strictly
         within 48 of its middle are left out: 4 or 5 of them. *)
      let n = List.length (final_at 0) in
      assert_bool (string_of_int n) (n = 95 || n = 96) );
    ( "final exam: every circle of the wall reaches the center together"
    >:: fun _ ->
      (* Each moves (center - start) / 150 per tick, so after 150 ticks it is
         at the center (300, 200). *)
      List.iter
        (fun (b : State.bullet) ->
          let x = b.center.x +. (150. *. b.vel.x)
          and y = b.center.y +. (150. *. b.vel.y) in
          assert_equal ~cmp:(cmp_float ~epsilon:1e-6) 300. x
            ~printer:string_of_float;
          assert_equal ~cmp:(cmp_float ~epsilon:1e-6) 200. y
            ~printer:string_of_float)
        (final_at 0) );
    ( "final exam: a second wall on tick 100" >:: fun _ ->
      let n = List.length (final_at 100) in
      assert_bool (string_of_int n) (n = 95 || n = 96) );
    ( "final exam: FINAL from the right, then EXAM from the left" >:: fun _ ->
      (* "FINAL" is 5 * 5 + 4 = 29 cells of 10 wide, so its center starts at
         600 + 145 = 745; "EXAM" is 23 cells, so -115. *)
      (match final_at 180 with
      | [ { shape = Shape.Text { text = "FINAL"; cell = 10. }; center; vel; _ } ]
        ->
          assert_equal 745. center.x ~printer:string_of_float;
          assert_equal (-3.) vel.x ~printer:string_of_float
      | _ -> assert_failure "expected the word FINAL");
      match final_at 240 with
      | [ { shape = Shape.Text { text = "EXAM"; cell = 10. }; center; vel; _ } ]
        ->
          assert_equal (-115.) center.x ~printer:string_of_float;
          assert_equal 3. vel.x ~printer:string_of_float
      | _ -> assert_failure "expected the word EXAM" );
    ( "final exam: pencils down from tick 300, every 6 ticks" >:: fun _ ->
      assert_equal 2 (List.length (final_at 300)) ~printer:string_of_int;
      assert_equal 0 (List.length (final_at 301)) ~printer:string_of_int;
      assert_equal 2 (List.length (final_at 306)) ~printer:string_of_int );
    ( "final exam: quiet between the acts" >:: fun _ ->
      List.iter
        (fun e -> assert_equal [] (final_at e))
        [ 1; 99; 101; 179; 181; 239; 241; 299 ] );
  ]

let tests =
  "Pattern"
  >::: level_tests @ final_tests
       @ [
         ( "quarters of the semester, and the Final exam only in the last"
         >:: fun _ ->
           (* quarter = 1 + 4 * (5400 - ticks_left) / 5400 *)
           List.iter
             (fun (ticks_left, q) ->
               assert_equal q (Pattern.quarter c ~ticks_left)
                 ~printer:string_of_int)
             [ (5400, 1); (4051, 1); (4050, 2); (2700, 3); (1351, 3);
               (1350, 4); (0, 4) ];
           assert_equal 4 (Pattern.from_quarter Pattern.Final_exam)
             ~printer:string_of_int;
           List.iter
             (fun a -> assert_equal 1 (Pattern.from_quarter a) ~printer:string_of_int)
             Pattern.all );
         ( "keys 1 to 5 round-trip" >:: fun _ ->
           List.iter
             (fun a -> assert_equal (Some a) (Pattern.of_key (Pattern.key a)))
             Pattern.all;
           assert_equal [ 1; 2; 3; 4; 5 ] (List.map Pattern.key Pattern.all);
           assert_equal None (Pattern.of_key 0);
           assert_equal None (Pattern.of_key 6) );
         ( "table numbers are positive (costs: never negative)" >:: fun _ ->
           List.iter
             (fun a ->
               assert_bool (Pattern.name a)
                 (Pattern.cost a >= 0.
                 && Pattern.cooldown a > 0
                 && Pattern.duration a > 0))
             Pattern.every );
         ( "assignments use A1 to A4" >:: fun _ ->
           List.iter
             (fun (b : State.bullet) ->
               match b.shape with
               | Shape.Text { text; _ } ->
                   assert_bool text (List.mem text [ "A1"; "A2"; "A3"; "A4" ])
               | _ -> assert_failure "assignment bullets are text")
             (List.concat (all_bullets Pattern.Assignments 1)) );
         ( "assignments: one word every 45 ticks" >:: fun _ ->
           let counts =
             List.map List.length (all_bullets Pattern.Assignments 1)
           in
           assert_equal 2 (List.fold_left ( + ) 0 counts) ~printer:string_of_int
         );
         ( "recursion: 1, 2, 4, 8 copies, each smaller" >:: fun _ ->
           let ticks = all_bullets Pattern.Recursion 1 in
           let sizes =
             List.map
               (fun t -> List.length (List.nth ticks t))
               [ 0; 30; 60; 90 ]
           in
           assert_equal [ 1; 2; 4; 8 ] sizes );
         ( "pattern matching: every bar leaves exactly one gap" >:: fun _ ->
           (* The pieces of a bar cover the arena width minus one gap of 6 * 16
              = 96 units: 600 - 96 = 504. *)
           List.iter
             (fun bar ->
               if bar <> [] then begin
                 let width =
                   List.fold_left
                     (fun sum (b : State.bullet) ->
                       match b.shape with
                       | Shape.Rect { w; _ } -> sum +. w
                       | _ -> assert_failure "bars are rectangles")
                     0. bar
                 in
                 assert_equal ~cmp:(cmp_float ~epsilon:1e-9) 504. width
                   ~printer:string_of_float;
                 assert_bool "one or two pieces" (List.length bar <= 2)
               end)
             (all_bullets Pattern.Pattern_matching 7) );
         ( "prelim bullets do more damage" >:: fun _ ->
           let bullets = List.concat (all_bullets Pattern.Prelim 3) in
           assert_bool "prelim has bullets" (bullets <> []);
           List.iter
             (fun (b : State.bullet) ->
               assert_equal 0.2 b.damage ~printer:string_of_float)
             bullets );
       ]
       @ per_attack "same seed, same bullets" (fun a ->
           assert_equal (all_bullets a 42) (all_bullets a 42))
       @ per_attack "bullets start in the arena and move inward" (fun a ->
           List.iter
             (fun b ->
               assert_bool "starts touching the arena" (touches_arena b);
               assert_bool "still touching after one move"
                 (touches_arena (moved b)))
             (List.concat (all_bullets a 5)))
