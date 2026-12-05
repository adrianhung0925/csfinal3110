(* Tests for the browser client's keyboard handling (Artyom): Input (browser key
   events to key changes and messages), and the whole path from a browser key
   event, through the text the browser sends, to a student moving in Gameloop.

   Every expected value was worked out by hand from the .mli specifications, not
   copied from the implementation's output. Positions follow state.mli: a
   student starts at the arena center (300, 200), moves [speed] = 4 units per
   tick along each held axis, and stops when half the 16-unit square (8 units)
   touches a wall, e.g. x = 600 - 8 = 592. *)

open OUnit2

let key_to_string = function
  | Gameloop.Up -> "Up"
  | Gameloop.Down -> "Down"
  | Gameloop.Left -> "Left"
  | Gameloop.Right -> "Right"

let change_to_string = function
  | Input.Pressed k -> "Pressed " ^ key_to_string k
  | Input.Released k -> "Released " ^ key_to_string k

let changes_to_string cs = String.concat "; " (List.map change_to_string cs)

(** [run events] is [(keys, changes)]: the keys held after applying [events] in
    order to [Input.empty], and every change [Input.update] reported. *)
let run events =
  List.fold_left
    (fun (keys, acc) e ->
      let keys', cs = Input.update e keys in
      (keys', acc @ cs))
    (Input.empty, []) events

let changes_test name expected events =
  name >:: fun _ ->
  assert_equal ~printer:changes_to_string expected (snd (run events))

let dir_to_string (d : State.dir) =
  Printf.sprintf "{up=%b; down=%b; left=%b; right=%b}" d.up d.down d.left
    d.right

let no_keys : State.dir =
  { up = false; down = false; left = false; right = false }

let input_tests =
  let open Input in
  let open Gameloop in
  [
    changes_test "nothing happens with no events" [] [];
    changes_test "pressing an arrow key" [ Pressed Up ] [ Key_down "ArrowUp" ];
    changes_test "press then release"
      [ Pressed Left; Released Left ]
      [ Key_down "ArrowLeft"; Key_up "ArrowLeft" ];
    changes_test "auto-repeat is reported once" [ Pressed Right ]
      [ Key_down "ArrowRight"; Key_down "ArrowRight"; Key_down "ArrowRight" ];
    changes_test "releasing a key that is not held" [] [ Key_up "ArrowDown" ];
    changes_test "non-arrow keys are ignored" []
      [ Key_down "a"; Key_down " "; Key_up "Shift"; Key_down "arrowup" ];
    changes_test "two keys held together"
      [ Pressed Up; Pressed Right; Released Up ]
      [ Key_down "ArrowUp"; Key_down "ArrowRight"; Key_up "ArrowUp" ];
    changes_test "blur releases every held key in order"
      [
        Pressed Right;
        Pressed Up;
        Pressed Left;
        Released Up;
        Released Left;
        Released Right;
      ]
      [ Key_down "ArrowRight"; Key_down "ArrowUp"; Key_down "ArrowLeft"; Blur ];
    changes_test "blur with nothing held reports nothing" [] [ Blur ];
    changes_test "keys work again after blur"
      [ Pressed Up; Released Up; Pressed Down ]
      [ Key_down "ArrowUp"; Blur; Key_down "ArrowDown" ];
    changes_test "a key released after blur is not released twice"
      [ Pressed Up; Released Up ]
      [ Key_down "ArrowUp"; Blur; Key_up "ArrowUp" ];
    ( "held and to_dir agree" >:: fun _ ->
      let keys, _ = run [ Key_down "ArrowDown"; Key_down "ArrowRight" ] in
      assert_bool "down" (Input.held Down keys);
      assert_bool "right" (Input.held Right keys);
      assert_bool "not up" (not (Input.held Up keys));
      assert_bool "not left" (not (Input.held Left keys));
      assert_equal ~printer:dir_to_string
        { no_keys with down = true; right = true }
        (to_dir keys) );
    ( "opposite keys are both held" >:: fun _ ->
      let keys, _ = run [ Key_down "ArrowLeft"; Key_down "ArrowRight" ] in
      assert_equal ~printer:dir_to_string
        { no_keys with left = true; right = true }
        (to_dir keys) );
    ( "empty holds nothing" >:: fun _ ->
      assert_equal ~printer:dir_to_string no_keys (to_dir empty) );
    ( "only enrolled students can move" >:: fun _ ->
      assert_bool "enrolled" (can_move (Some State.Enrolled));
      assert_bool "dropped" (not (can_move (Some State.Dropped)));
      assert_bool "not a student yet" (not (can_move None)) );
  ]

let all_keys = Gameloop.[ Up; Down; Left; Right ]

let message_tests =
  [
    ( "a press becomes Key_down" >:: fun _ ->
      List.iter
        (fun k ->
          assert_equal (Input_message.Key_down k)
            (Input.to_message (Input.Pressed k)))
        all_keys );
    ( "a release becomes Key_up" >:: fun _ ->
      List.iter
        (fun k ->
          assert_equal (Input_message.Key_up k)
            (Input.to_message (Input.Released k)))
        all_keys );
    ( "the text sent for holding up, then letting go" >:: fun _ ->
      let _, changes =
        run [ Input.Key_down "ArrowUp"; Input.Key_up "ArrowUp" ]
      in
      assert_equal ~printer:(String.concat ", ")
        [ "KEY_DOWN:ArrowUp"; "KEY_UP:ArrowUp" ]
        (List.map
           (fun c -> Input_message.to_string (Input.to_message c))
           changes) );
    ( "every message the client sends can be decoded by the server" >:: fun _ ->
      List.iter
        (fun c ->
          let m = Input.to_message c in
          assert_equal (Some m)
            (Input_message.of_string (Input_message.to_string m)))
        (List.concat_map
           (fun k -> [ Input.Pressed k; Input.Released k ])
           all_keys) );
  ]

(* Whole path: what the browser reports for student [id] goes through Input,
   becomes the text the demo sends, is decoded the way bin/server.ml decodes it,
   and moves the student in Gameloop. *)

(** [server_receives id text lp] is what bin/server.ml does when [text] arrives
    from the connection of student [id]: decode it with [Input_message] and hand
    the matching event to [Gameloop.handle]. Fails the test if the server could
    not decode it. *)
let server_receives id text lp =
  match Input_message.of_string text with
  | Some (Input_message.Key_down k) ->
      Gameloop.handle (Gameloop.Key_down (id, k)) lp
  | Some (Input_message.Key_up k) ->
      Gameloop.handle (Gameloop.Key_up (id, k)) lp
  | Some Input_message.Launch_assignments ->
      Gameloop.handle (Gameloop.Launch Pattern.Assignments) lp
  | None -> assert_failure ("the server could not decode " ^ text)

(** [send id changes lp] is [lp] after the server receives, from student [id],
    the text the demo sends for each change in [changes]. *)
let send id changes lp =
  List.fold_left
    (fun lp c ->
      server_receives id (Input_message.to_string (Input.to_message c)) lp)
    lp changes

(** [deliver id events lp] is [lp] after the server receives everything the
    client sends for browser events [events], starting with no keys held. *)
let deliver id events lp = send id (snd (run events)) lp

(** [ticks n lp] is [lp] after [n] ticks. *)
let rec ticks n lp = if n <= 0 then lp else ticks (n - 1) (Gameloop.tick lp)

(** [pos id lp] is student [id]'s position in their own snapshot. *)
let pos id lp =
  match List.assoc_opt (Some id) (Gameloop.snapshots lp) with
  | None -> assert_failure (Printf.sprintf "no snapshot for student %d" id)
  | Some snap -> (
      match Snapshot.me snap with
      | Some s -> (s.State.pos.State.x, s.State.pos.State.y)
      | None -> assert_failure (Printf.sprintf "student %d not in snapshot" id))

let pos_printer (x, y) = Printf.sprintf "(%g, %g)" x y

(** [round ()] is a running round with students 1 ("lucy") and 2 ("armen"), both
    at the arena center. *)
let round () =
  Gameloop.create State.default_config
  |> Gameloop.join 1 ~name:"lucy"
  |> Gameloop.join 2 ~name:"armen"
  |> Gameloop.start

let move_test name events n expected =
  name >:: fun _ ->
  let lp = round () |> deliver 1 events |> ticks n in
  assert_equal ~printer:pos_printer expected (pos 1 lp)

let end_to_end_tests =
  let open Input in
  [
    move_test "no input, no movement" [] 5 (300., 200.);
    move_test "hold right for one tick" [ Key_down "ArrowRight" ] 1 (304., 200.);
    move_test "hold right for three ticks" [ Key_down "ArrowRight" ] 3
      (312., 200.);
    move_test "auto-repeat does not speed up the student"
      [ Key_down "ArrowRight"; Key_down "ArrowRight"; Key_down "ArrowRight" ]
      1 (304., 200.);
    move_test "diagonal up and left"
      [ Key_down "ArrowUp"; Key_down "ArrowLeft" ]
      1 (296., 196.);
    move_test "opposite keys cancel"
      [ Key_down "ArrowLeft"; Key_down "ArrowRight" ]
      3 (300., 200.);
    move_test "press and release before a tick does not move"
      [ Key_down "ArrowDown"; Key_up "ArrowDown" ]
      2 (300., 200.);
    move_test "stops at the right wall" [ Key_down "ArrowRight" ] 100
      (592., 200.);
    move_test "stops at the top wall" [ Key_down "ArrowUp" ] 100 (300., 8.);
    ( "releasing stops the student" >:: fun _ ->
      let keys, pressed = run [ Key_down "ArrowRight" ] in
      let _, released = Input.update (Key_up "ArrowRight") keys in
      let lp =
        round () |> send 1 pressed |> ticks 2 |> send 1 released |> ticks 3
      in
      assert_equal ~printer:pos_printer (308., 200.) (pos 1 lp) );
    ( "switching tabs (blur) stops the student" >:: fun _ ->
      let keys, pressed = run [ Key_down "ArrowDown"; Key_down "ArrowLeft" ] in
      let _, released = Input.update Blur keys in
      let lp =
        round () |> send 1 pressed |> ticks 1 |> send 1 released |> ticks 3
      in
      assert_equal ~printer:pos_printer (296., 204.) (pos 1 lp) );
    ( "each student moves only their own square" >:: fun _ ->
      let lp =
        round ()
        |> deliver 1 [ Key_down "ArrowRight" ]
        |> deliver 2 [ Key_down "ArrowDown" ]
        |> ticks 2
      in
      assert_equal ~printer:pos_printer (308., 200.) (pos 1 lp);
      assert_equal ~printer:pos_printer (300., 208.) (pos 2 lp) );
  ]

(* The Professor's keys: who has them, what each key means, what can be sent
   today, and what a launch does once it reaches Gameloop. Expected values come
   from input.mli, pattern.mli (key 1 is Assignments ... 5 is Prelim) and
   scheduler.mli (an accepted launch sets the cooldown to Pattern.cooldown a;
   the same tick then counts it down by one; a launch in the lobby is
   refused). *)

let command_printer = function
  | None -> "None"
  | Some Input.Start -> "Some Start"
  | Some (Input.Launch a) -> "Some (Launch " ^ Pattern.name a ^ ")"

let role_printer = function
  | Input.Professor -> "Professor"
  | Input.Student State.Enrolled -> "Student Enrolled"
  | Input.Student State.Dropped -> "Student Dropped"
  | Input.Watching -> "Watching"

(** [lobby ()] is a round in the lobby with students 1 ("lucy") and 2 ("armen");
    the Professor has not started it. *)
let lobby () =
  Gameloop.create State.default_config
  |> Gameloop.join 1 ~name:"lucy"
  |> Gameloop.join 2 ~name:"armen"

(** [snapshot_for viewer lp] is the snapshot [lp] sends to [viewer]. *)
let snapshot_for viewer lp =
  match List.assoc_opt viewer (Gameloop.snapshots lp) with
  | Some snap -> snap
  | None -> assert_failure "no snapshot for this viewer"

(** [cooldown_left key lp] is the cooldown the Professor's snapshot shows for
    the attack on number key [key]. *)
let cooldown_left key lp =
  match List.assoc_opt key (snapshot_for None lp).Snapshot.cooldowns with
  | Some n -> n
  | None -> assert_failure (Printf.sprintf "no cooldown for key %d" key)

(** [professor_presses name lp] is [lp] after the Professor's page handles key
    [name] and the server receives whatever it sends, as bin/server.ml decodes
    it. Keys that send nothing leave [lp] unchanged. *)
let professor_presses name lp =
  match Input.professor_command (Some Input.Professor) name with
  | None -> lp
  | Some c -> (
      match Input.command_message c with
      | None -> lp
      | Some m -> server_receives 0 (Input_message.to_string m) lp)

let professor_tests =
  let open Input in
  [
    ( "Enter starts the semester" >:: fun _ ->
      assert_equal ~printer:command_printer (Some Start)
        (command_of_key "Enter") );
    ( "keys 1 to 5 launch the attack with that number" >:: fun _ ->
      List.iter
        (fun a ->
          assert_equal ~printer:command_printer (Some (Launch a))
            (command_of_key (string_of_int (Pattern.key a))))
        Pattern.all;
      assert_equal ~printer:command_printer (Some (Launch Pattern.Recursion))
        (command_of_key "3") );
    ( "other keys are not commands" >:: fun _ ->
      List.iter
        (fun k ->
          assert_equal ~printer:command_printer ~msg:k None (command_of_key k))
        [ "0"; "6"; "9"; "12"; " "; "a"; "enter"; "ArrowUp"; "" ] );
    ( "only the Professor has these keys" >:: fun _ ->
      assert_equal ~printer:command_printer (Some (Launch Pattern.Prelim))
        (professor_command (Some Professor) "5");
      List.iter
        (fun r ->
          assert_equal ~printer:command_printer None (professor_command r "5");
          assert_equal ~printer:command_printer None
            (professor_command r "Enter"))
        [
          Some (Student State.Enrolled);
          Some (Student State.Dropped);
          Some Watching;
          None;
        ] );
    ( "what can be sent before START and LAUNCH:n exist" >:: fun _ ->
      assert_equal (Some Input_message.Launch_assignments)
        (command_message (Launch Pattern.Assignments));
      assert_equal None (command_message Start);
      assert_equal None (command_message (Launch Pattern.Recursion)) );
    ( "the Professor's snapshot has no viewer" >:: fun _ ->
      assert_equal ~printer:role_printer Professor
        (role_of_snapshot (snapshot_for None (lobby ()))) );
    ( "a student's snapshot gives their standing" >:: fun _ ->
      assert_equal ~printer:role_printer (Student State.Enrolled)
        (role_of_snapshot (snapshot_for (Some 1) (lobby ()))) );
    ( "a dropped student is still a student" >:: fun _ ->
      let snap = snapshot_for (Some 1) (lobby ()) in
      let dropped =
        {
          snap with
          Snapshot.students =
            List.map
              (fun (s : State.student) ->
                if s.id = 1 then { s with standing = State.Dropped } else s)
              snap.students;
        }
      in
      assert_equal ~printer:role_printer (Student State.Dropped)
        (role_of_snapshot dropped) );
    ( "a viewer who is not in the round is watching" >:: fun _ ->
      let snap =
        Snapshot.of_state ~viewer:(Some 99) (Gameloop.state (lobby ()))
      in
      assert_equal ~printer:role_printer Watching (role_of_snapshot snap) );
    ( "only an enrolled student's role gives arrow keys" >:: fun _ ->
      assert_bool "enrolled"
        (can_move (standing_of_role (Student State.Enrolled)));
      List.iter
        (fun r -> assert_bool "no arrows" (not (can_move (standing_of_role r))))
        [ Professor; Student State.Dropped; Watching ] );
    ( "pressing 1 in a running round launches Assignments" >:: fun _ ->
      let lp = lobby () |> Gameloop.start |> professor_presses "1" |> ticks 1 in
      assert_equal ~printer:string_of_int
        (Pattern.cooldown Pattern.Assignments - 1)
        (cooldown_left 1 lp) );
    ( "pressing 1 in the lobby launches nothing" >:: fun _ ->
      let lp = lobby () |> professor_presses "1" |> ticks 1 in
      assert_equal ~printer:string_of_int 0 (cooldown_left 1 lp) );
    ( "a student pressing 1 launches nothing" >:: fun _ ->
      let lp = lobby () |> Gameloop.start in
      let after =
        match Input.professor_command (Some (Student State.Enrolled)) "1" with
        | Some _ -> assert_failure "a student got a Professor command"
        | None -> ticks 1 lp
      in
      assert_equal ~printer:string_of_int 0 (cooldown_left 1 after) );
  ]

let () =
  run_test_tt_main
    ("client"
    >::: [
           "input" >::: input_tests;
           "message" >::: message_tests;
           "end_to_end" >::: end_to_end_tests;
           "professor" >::: professor_tests;
         ])
