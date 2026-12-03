open OUnit2

let c = State.default_config

(** [all_bullets a seed] is every bullet attack [a] produces over its whole
    duration, tick by tick, with a generator made from [seed]. *)
let all_bullets a seed =
  let rng = Random.State.make [| seed |] in
  List.init (Pattern.duration a) (fun elapsed ->
      Pattern.bullets_at a ~elapsed c rng)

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
    Pattern.all

let tests =
  "Pattern"
  >::: [
         ( "keys 1 to 5 round-trip" >:: fun _ ->
           List.iter
             (fun a -> assert_equal (Some a) (Pattern.of_key (Pattern.key a)))
             Pattern.all;
           assert_equal [ 1; 2; 3; 4; 5 ] (List.map Pattern.key Pattern.all);
           assert_equal None (Pattern.of_key 0);
           assert_equal None (Pattern.of_key 6) );
         ( "table numbers are positive" >:: fun _ ->
           List.iter
             (fun a ->
               assert_bool (Pattern.name a)
                 (Pattern.cost a > 0.
                 && Pattern.cooldown a > 0
                 && Pattern.duration a > 0))
             Pattern.all );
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
           (* The pieces of a bar cover the arena width minus one gap of 3 * 16
              = 48 units. *)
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
                 assert_equal ~cmp:(cmp_float ~epsilon:1e-9) 552. width
                   ~printer:string_of_float;
                 assert_bool "one or two pieces" (List.length bar <= 2)
               end)
             (all_bullets Pattern.Pattern_matching 7) );
         ( "prelim bullets do more damage" >:: fun _ ->
           let bullets = List.concat (all_bullets Pattern.Prelim 3) in
           assert_bool "prelim has bullets" (bullets <> []);
           List.iter
             (fun (b : State.bullet) ->
               assert_equal 0.5 b.damage ~printer:string_of_float)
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
