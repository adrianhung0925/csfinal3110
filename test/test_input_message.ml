open OUnit2

let test_round_trip _ =
  let inputs =
    [
      Input_message.Key_down Gameloop.Up;
      Input_message.Key_down Gameloop.Down;
      Input_message.Key_down Gameloop.Left;
      Input_message.Key_down Gameloop.Right;
      Input_message.Key_up Gameloop.Up;
      Input_message.Key_up Gameloop.Down;
      Input_message.Key_up Gameloop.Left;
      Input_message.Key_up Gameloop.Right;
      Input_message.Start_game;
    ]
    @ List.map (fun a -> Input_message.Launch a) Pattern.all
  in
  List.iter
    (fun input ->
      assert_equal (Some input)
        (Input_message.of_string (Input_message.to_string input)))
    inputs

let test_reject_invalid_messages _ =
  List.iter
    (fun message -> assert_equal None (Input_message.of_string message))
    [ ""; "KEY_DOWN:ArrowForward"; "LAUNCH:UNKNOWN"; "LAUNCH:9"; "LAUNCH:0"; "KEY_UP:ArrowLeft:extra" ]

let test_named_launches _ =
  List.iter
    (fun (name, attack) ->
      assert_equal (Some (Input_message.Launch attack))
        (Input_message.of_string ("LAUNCH:" ^ name)))
    [
      ("ASSIGNMENTS", Pattern.Assignments);
      ("CONCURRENCY", Pattern.Concurrency);
      ("RECURSION", Pattern.Recursion);
      ("PATTERN_MATCHING", Pattern.Pattern_matching);
      ("PRELIM", Pattern.Prelim);
    ]

(* Each attack key, with the attack it launches and its cooldown, from
   pattern.mli. *)
let launch_keys =
  [
    (1, Pattern.Assignments, 30);
    (2, Pattern.Concurrency, 45);
    (3, Pattern.Recursion, 60);
    (4, Pattern.Pattern_matching, 60);
    (5, Pattern.Prelim, 150);
  ]

let test_launch_text _ =
  List.iter
    (fun (n, a, _) ->
      assert_equal ("LAUNCH:" ^ string_of_int n)
        (Input_message.to_string (Input_message.Launch a))
        ~printer:Fun.id)
    launch_keys

(* The path the server takes: decode "LAUNCH:<n>", hand it to Gameloop, tick.
   The attack is then running with one tick off its cooldown. *)
let test_launch_reaches_gameloop _ =
  let lp =
    Gameloop.start
      (Gameloop.join 1 ~name:"s1" (Gameloop.create State.default_config))
  in
  List.iter
    (fun (n, a, cooldown) ->
      match Input_message.of_string ("LAUNCH:" ^ string_of_int n) with
      | Some (Input_message.Launch a') ->
          let sched =
            Gameloop.scheduler (Gameloop.tick (Gameloop.handle (Gameloop.Launch a') lp))
          in
          assert_equal [ a ] (Scheduler.running sched);
          assert_equal (cooldown - 1) (Scheduler.cooldown_left a sched)
            ~printer:string_of_int
      | _ -> assert_failure ("LAUNCH:" ^ string_of_int n ^ " did not decode"))
    launch_keys

let test_no_final_exam_message _ =
  (* The Final exam has no message of its own: key 5 launches it once the
     Prelims are used up. *)
  List.iter
    (fun message -> assert_equal None (Input_message.of_string message))
    [ "LAUNCH:6"; "LAUNCH:-1"; "LAUNCH:FINAL_EXAM"; "LAUNCH:"; "LAUNCH:assignments" ]

let tests =
  "input_message"
  >::: [
         "round_trip" >:: test_round_trip;
         "reject_invalid_messages" >:: test_reject_invalid_messages;
         "named_launches" >:: test_named_launches;
         "launch_text" >:: test_launch_text;
         "launch_reaches_gameloop" >:: test_launch_reaches_gameloop;
         "no_final_exam_message" >:: test_no_final_exam_message;
       ]
