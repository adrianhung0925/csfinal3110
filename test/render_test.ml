(* Render draws on the page's <canvas>, so it cannot run in a native dune test.
   These tests check the snapshot data the renderer draws from (positions,
   bullets, buttons, energy, timer, leaderboard). The drawing itself was checked
   by eye in the browser demo, on both the Professor's and the students'
   screens. *)

let failures = ref 0

let check name ok =
  if ok then Printf.printf "ok   %s\n" name
  else begin
    incr failures;
    Printf.printf "FAIL %s\n" name
  end

let lp =
  Gameloop.create State.default_config
  |> Gameloop.join 1 ~name:"lucy"
  |> Gameloop.start

let snap_for viewer lp = List.assoc viewer (Gameloop.snapshots lp)

let student_pos snap =
  match Snapshot.me snap with
  | Some s -> (s.State.pos.State.x, s.State.pos.State.y)
  | None -> (nan, nan)

let () =
  let snap = snap_for (Some 1) lp in
  check "a new student starts at the arena center (300, 200)"
    (student_pos snap = (300., 200.));
  check "the player's snapshot names its viewer" (snap.Snapshot.viewer = Some 1);
  check "the Professor's snapshot has no viewer"
    ((snap_for None lp).Snapshot.viewer = None);

  let held =
    lp
    |> Gameloop.handle (Gameloop.Key_down (1, Gameloop.Right))
    |> Gameloop.tick
  in
  check "holding right for one tick moves the student to (304, 200)"
    (student_pos (snap_for (Some 1) held) = (304., 200.));

  let launched =
    lp |> Gameloop.handle (Gameloop.Launch Pattern.Assignments) |> Gameloop.tick
  in
  (* Early in the semester an assignment is "A1" with cells of 8, so it is 11 *
     8 = 88 wide and enters just outside the left (x = -44) or right (x = 600 +
     44 = 644) wall, at a random height. *)
  (match (snap_for (Some 1) launched).Snapshot.bullets with
  | [ b ] ->
      check "the A1 attack is a text bullet"
        (b.State.shape = Shape.Text { text = "A1"; cell = 8. });
      check "the A1 bullet starts just outside the left or right wall"
        (b.State.center.State.x = -44. || b.State.center.State.x = 644.)
  | _ -> check "the A1 attack gives exactly one bullet" false);

  check "block text A1 is 11 cells wide and 7 tall"
    (Shape.text_size "A1" = (11, 7));

  (* The Professor's attack bar and energy bar *)
  let prof = snap_for None lp in
  check "the Professor's attack bar has 5 buttons, keys 1 to 5"
    (List.map (fun (b : Snapshot.button) -> b.key) prof.Snapshot.buttons
    = [ 1; 2; 3; 4; 5 ]);
  check "the Professor starts with a full energy bar"
    (prof.Snapshot.energy = prof.Snapshot.max_energy);
  let prof_launched = snap_for None launched in
  check "launching Assignments puts key 1 on cooldown and uses energy"
    (List.exists
       (fun (b : Snapshot.button) -> b.key = 1 && b.cooldown_left > 0)
       prof_launched.Snapshot.buttons
    && prof_launched.Snapshot.energy < prof_launched.Snapshot.max_energy);

  (* The timer, the viewer's own square and the leaderboard *)
  check "the timer starts full, at 5400 ticks (3:00)"
    (snap.Snapshot.ticks_left = 5400);
  check "the Professor has no square of their own (no GPA readout)"
    (Snapshot.me prof = None);
  check "there is no leaderboard while the round is running"
    (snap.Snapshot.leaderboard = []);
  let finished =
    Gameloop.create { State.default_config with semester_ticks = 2 }
    |> Gameloop.join 1 ~name:"lucy"
    |> Gameloop.start |> Gameloop.tick |> Gameloop.tick
  in
  let fin = snap_for (Some 1) finished in
  check "when the semester runs out, the leaderboard lists the student"
    (fin.Snapshot.phase = State.Finished
    && List.map (fun (s : State.student) -> s.id) fin.Snapshot.leaderboard
       = [ 1 ]);

  (* Snapshots reach the browser as JSON *)
  check "a snapshot is unchanged after the trip to the browser as JSON"
    (Snapshot.of_string (Snapshot.to_string prof_launched) = prof_launched);

  if !failures > 0 then exit 1
